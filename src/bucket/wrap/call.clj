(ns bucket.wrap.call
  "What step and trace put around the call of f. A step: f run in the
   Bucket monad, what it printed as :output entries, its marked arguments
   unwrapped when asked. A traced step: monad.instrument/traced's options,
   whose events bucket.wrap.recorder turns into entries. Used by
   bucket.wrap."
  (:require [bucket.types :refer [AnyFn Bucket RecordFn ThrowIf TracedOptions]]
            [bucket.monad :as bucket-monad]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.core.type :as type]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.returning :as returning]
            [bucket.wrap.recorder :as recorder]
            [monad]))

(defn named
  "`g` carrying `fname` and `f`'s :bucket/show-return, so whatever wraps g next sees them."
  {:malli/schema [:=> [:cat AnyFn :string AnyFn] AnyFn]}
  [g fname f]
  (with-meta g (cond-> {:name fname}
                 (returning/show-return-of f) (assoc :bucket/show-return (returning/show-return-of f)))))

(def step-monad
  "The monad a step's result is made in; exceptions left to `attempting`, so :throw-if applies."
  (bucket-monad/monad-with {:op "step" :catch? false}))

(defn with-output
  "`made`, f's result (a bucket in a bucket joined), its logs after the
   :output entries of the `printed` lines, as `record-fn` keeps them."
  {:malli/schema [:=> [:cat Bucket :string [:maybe RecordFn] [:sequential :string]] Bucket]}
  [made fname record-fn printed]
  (let [joined (if (type/bucket? (:value made))
                 (monad/join step-monad made)
                 made)
        output-logs (reduce (fn [logs line]
                              (if-let [kept (entries/recorded record-fn (entries/raw-entry :output entry/*depth* fname line))]
                                (entry/append logs kept)
                                logs))
                            []
                            printed)]
    (update joined :logs (fn [logs] (into output-logs logs)))))

(defn unwrapping-secrets
  "Call (run args) with marked arguments unwrapped (when `unwrap?`), the revealed strings hidden meanwhile."
  {:malli/schema [:=> [:cat :boolean AnyFn [:maybe [:sequential :any]]] :any]}
  [unwrap? run args]
  (let [[plain revealed] (if unwrap? (secret/reveal-all (vec args)) [args []])]
    (if (empty? revealed)
      (run args)
      (secret/with-revealed revealed (fn [] (run plain))))))

(def trace-monad
  "The monad a traced call runs in; exceptions left to traced's :attempt, so :throw-if applies."
  (bucket-monad/monad-with {:op "trace" :catch? false}))

(defn traced-options
  "monad.instrument/traced's options for a call of step `f` named `fname`."
  {:malli/schema [:=> [:cat AnyFn :string [:maybe RecordFn] [:maybe [:or :boolean ThrowIf]]] TracedOptions]}
  [f fname record-fn throw-if]
  (let [place (entries/layout [])]
    {:name fname
     :entry (recorder/entry place fname (returning/show-return-of f) record-fn)
     :around (recorder/around place fname)
     :result (partial recorder/result (partial monad/pure trace-monad))
     :capture-stdout? false
     :attempt (type/attempt-fn throw-if)}))
