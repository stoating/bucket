(ns bucket.wrap.collect
  "What `fill` collects while it runs: the trace its traced vars record
   into (`traced-call`, called by the function bucket.wrap.trace puts in a
   traced var), the lines printed meanwhile, and the bucket made of them
   at the end (`filled`). Each call is recorded with the entries wrap
   uses (bucket.wrap.entries).

   Read next: bucket.wrap.collect.record (recording into the trace) and
   bucket.wrap.collect.returned (a call that returned a bucket)."
  (:require [bucket.types :refer [AnyFn Bucket FillOptions FillTrace Thrown Thunk]]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as entry]
            [bucket.wrap.capture :as capture]
            [bucket.wrap.collect.record :as record]
            [bucket.wrap.collect.stream :as stream]
            [bucket.wrap.collect.returned :as returned]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.returning :as returning]))

(def ^:dynamic *trace*
  "While `fill` runs: {:logs (atom), :opts, :record-fn, :seen (atom of throwables recorded)}."
  nil)

(defn traced-call
  "Run (apply f args), recording the call in `trace` as wrap does (see
   bucket.wrap.entries). Exceptions are rethrown unchanged."
  {:malli/schema [:=> [:cat FillTrace :string [:maybe AnyFn] AnyFn [:maybe [:sequential :any]]] :any]}
  [trace fname view f args]
  (let [{:keys [body-depth caller-returns] :as place} (assoc (entries/layout [])
                                                             :entered-at (count @(:logs trace)))]
    (record/record! trace (entries/enter-entry place fname))
    (record/record-value! trace (entries/raw-entry :args body-depth fname (vec args)))
    (let [ret (try
                (entries/inside place fname (fn [] (apply f args)))
                (catch Throwable t
                  (record/record-throw! trace place fname t)
                  (returning/hand-up! caller-returns nil)
                  (throw t)))]
      (if (type/bucket? ret)
        (returned/bucket-returned trace place fname view args ret)
        (do (record/record! trace (record/return-entry trace place fname view ret))
            (returning/hand-up! caller-returns ret)
            (record/record! trace (entries/exit-entry place fname))
            ret)))))

(defn- printed-line!
  "Record `line`, just printed, as an :output entry of the traced call printing it."
  {:malli/schema [:=> [:cat FillTrace :string] :any]}
  [trace line]
  (record/record-value! trace (entries/raw-entry :output entry/*depth* entry/*caller* line)))

(defn- bucket-of
  "fill's bucket: `value` (a returned bucket poured in) or the `failure`, after the trace's entries."
  {:malli/schema [:=> [:cat FillOptions FillTrace :any [:maybe Thrown]] Bucket]}
  [opts trace value failure]
  (let [poured (when (and (nil? failure) (type/bucket? value)) value)
        bucket-name (or (:name opts) (:name poured))]
    (when poured
      (stream/stream! trace (:logs poured)))
    (type/make "fill"
               (cond-> {:value (if poured (:value poured) value)
                        :logs (into @(:logs trace) (:logs poured))
                        :meta (merge (:meta poured) (:meta opts))
                        :errors (cond
                                  failure [(error-entry/caught failure)]
                                  poured (vec (:errors poured))
                                  :else [])}
                 bucket-name (assoc :name bucket-name)))))

(defn filled
  "Call `call` (no arguments) while collecting a trace per fill's `opts`; the bucket made of it."
  {:malli/schema [:=> [:cat FillOptions Thunk] Bucket]}
  [opts call]
  (let [trace (cond-> {:logs (atom []) :opts opts :record-fn (:record-fn opts) :seen (atom #{})}
                ;; made here, outside the capture: the streamer keeps this *out* for the stream-fn
                (:stream-fn opts) (assoc :stream (stream/streamer (:stream-fn opts))))
        out (when (:capture-stdout? opts true)
              (capture/line-writer (partial printed-line! trace)))
        [value failure] (binding [*trace* trace
                                  entry/*depth* 0]
                          ((type/attempt-fn (:throw-if opts))
                           (fn [] (capture/call-capturing call out))))]
    (when out (.close ^java.io.Writer out))
    (bucket-of opts trace value failure)))
