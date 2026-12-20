(ns monad.instrument
  "Plain functions made monadic, for any monad.

   - `instrument`     a plain function returning monadic values; exceptions
                      become failures when the monad implements
                      monad.error/MonadError
   - `traced`         instrument, plus one monad.writer/tell per event of the
                      call (needs monad.writer/MonadWriter)
   - `instrument-ns`  either, for every function of a namespace

   bucket.wrap/wrap is `traced` on the Bucket monad."
  (:require [bucket.types :refer [AnyFn AttemptFn Attempted InstrumentOptions MonadInstance Thunk TraceEvent TracedOptions]]
            [monad]
            [monad.error :as error]
            [monad.writer :as writer]
            [bucket.util.format :as format]
            [bucket.opts :as opts]
            [bucket.util.output :as output]
            [bucket.util.vars :as vars]))

(def attempt
  "monad.error/attempt: every Exception is caught; Errors propagate."
  error/attempt)

(defn- run-plainly
  "Call `thunk` and return [value nil]; exceptions propagate."
  {:malli/schema [:=> [:cat Thunk] Attempted]}
  [thunk]
  [(thunk) nil])

(defn- attempt-for
  "How calls are run for `m`: with `attempt-fn` when m can fail, else plainly."
  {:malli/schema [:=> [:cat MonadInstance AttemptFn] AttemptFn]}
  [m attempt-fn]
  (if (error/can-fail? m) attempt-fn run-plainly))

(defn instrument
  "The plain function `f` made into one returning monadic values:
   ((instrument m f) x y) = (monad/pure m (f x y)).

   When `m` implements MonadError, an exception thrown by f becomes
   (error/throw-error m exception) instead of escaping; otherwise it propagates.

   Options (a map):
   - :attempt  (fn [thunk] [value nil] or [nil throwable]): runs the call and
               decides what is caught (default `attempt`, every Exception)"
  {:malli/schema [:function
                 [:=> [:cat MonadInstance AnyFn] AnyFn]
                 [:=> [:cat MonadInstance AnyFn InstrumentOptions] AnyFn]]}
  ([m f]
   (instrument m f {}))
  ([m f options]
   (opts/check! "instrument" #{:attempt} options)
   (if (error/can-fail? m)
     (error/attempting m f (:attempt options attempt))
     (monad/arr m f))))

(defn describe-event
  "The default log entry `traced` records for an event: a line of text.

   [:enter \"f\"]   \"--> f\"
   [:args (1 2)]    \"args: [1 2]\"
   [:output line]   the line
   [:return 3]      \"returning: 3\"
   [:exit \"f\" e]  \"<-- f\" (e: the failure, or nil)"
  {:malli/schema [:=> [:cat TraceEvent] :string]}
  [[kind detail]]
  (case kind
    :enter (str "--> " detail)
    :args (str "args: " (pr-str (vec detail)))
    :output detail
    :return (str "returning: " (pr-str detail))
    :exit (str "<-- " detail)))

(defn- then
  "Bind `mv`, ignore its value, and continue with (next-mv)."
  {:malli/schema [:=> [:cat MonadInstance :any Thunk] :any]}
  [m mv next-mv]
  (monad/bind m mv (fn [_] (next-mv))))

(defn- record
  "A monadic value logging `event` as :entry makes it; nothing when that is nil."
  {:malli/schema [:=> [:cat MonadInstance TracedOptions TraceEvent] :any]}
  [m {:keys [entry attempt]} event]
  (let [[made failure] (attempt (fn [] (entry event)))]
    (cond
      failure (error/throw-error m failure)
      (nil? made) (monad/pure m nil)
      :else (writer/tell m made))))

(defn- record-all
  "A monadic value logging `events` in order."
  {:malli/schema [:=> [:cat MonadInstance TracedOptions [:sequential TraceEvent]] :any]}
  [m options events]
  (reduce (fn [recorded event]
            (then m recorded (fn [] (record m options event))))
          (monad/pure m nil)
          events))

(defn- returning
  "`result` followed by the :return event for its value, unless it failed."
  {:malli/schema [:=> [:cat MonadInstance TracedOptions :any] :any]}
  [m options result]
  (monad/bind m result (fn [value]
                   (then m
                         (record m options [:return value])
                         (fn [] (monad/pure m value))))))

(defn- run-call
  "One call of `f` on `args`: what it printed, its result, then the :return event."
  {:malli/schema [:=> [:cat MonadInstance AnyFn TracedOptions [:maybe [:sequential :any]]] :any]}
  [m f options args]
  (let [{:keys [attempt capture-stdout?]} options
        [[value failure] printed] (output/capturing capture-stdout? (fn [] (attempt (fn [] (apply f args)))))
        output (->> printed
                    (map (fn [line] [:output line]))
                    (record-all m options))]
    (then m output (fn []
                     (if failure
                       (error/throw-error m failure)
                       (returning m options ((:result options) value)))))))

(defn- with-exit
  "`mv` followed by the [:exit name failure] event, also when mv failed."
  {:malli/schema [:=> [:cat MonadInstance TracedOptions :string :any] :any]}
  [m options name mv]
  (let [exit (fn [failure] (record m options [:exit name failure]))
        exited-on-failure (if (error/can-fail? m)
                            (error/catch-error m mv (fn [failure]
                                                      (then m (exit failure) (fn [] (error/throw-error m failure)))))
                            mv)]
    (monad/bind m exited-on-failure (fn [value]
                                      (then m (exit nil) (fn [] (monad/pure m value)))))))

(def ^:private traced-keys
  #{:name :entry :around :result :capture-stdout? :attempt})

(defn- traced-options
  "`options` with the defaults of `traced` filled in for `m` and `f`."
  {:malli/schema [:=> [:cat MonadInstance AnyFn [:maybe TracedOptions]] TracedOptions]}
  [m f options]
  (opts/check! "traced" traced-keys options)
  (merge {:name (format/fn-name f)
          :entry describe-event
          :around (fn [run args] (run args))
          :result (partial monad/pure m)
          :capture-stdout? true}
         options
         {:attempt (attempt-for m (:attempt options attempt))}))

(defn traced
  "`instrument`, with each call recorded in the monad's log through `tell`.
   Needs `m` to implement MonadWriter.

   A call records these events, each turned into a log entry by :entry:
     [:enter name]    before anything else
     [:args args]     the argument list
     [:output line]   each non-blank line f printed
                      (then the log of f's result, when :result gives one)
     [:return value]  the value, unless the call failed
     [:exit name e]   last, with e the failure or nil; also after a failure,
                      when m implements MonadError
   With MonadError, an exception thrown by f, or by :entry, becomes a failure;
   without it, exceptions propagate.

   Options (a map):
   - :name             the name in :enter and :exit (default: f's name, see
                       bucket.util.format/fn-name)
   - :entry            (fn [event] entry): the log entry for an event, or nil
                       to record nothing (default `describe-event`)
   - :around           (fn [run args] ...): calls (run args) and returns what
                       it returns; use it to bind vars around the call or pass
                       f other arguments (default: (run args))
   - :result           (fn [value] monadic-value): puts f's return value into
                       m (default (partial monad/pure m))
   - :capture-stdout?  record what f prints instead of printing it
                       (default true)
   - :attempt          as for `instrument`"
  {:malli/schema [:function
                 [:=> [:cat MonadInstance AnyFn] AnyFn]
                 [:=> [:cat MonadInstance AnyFn TracedOptions] AnyFn]]}
  ([m f]
   (traced m f {}))
  ([m f options]
   (let [{:keys [name around] :as options} (traced-options m f options)]
     (fn [& args]
       (let [started (record-all m options [[:enter name] [:args args]])
             body (then m started (fn [] (around (partial run-call m f options) args)))]
         (with-exit m options name body))))))

(defn instrument-ns
  "A map from the name (a keyword) of each public function of the namespace
   `ns-sym` to (make m f), by default (instrument m f). Pass `traced` as
   `make` to record the calls too. The namespace itself is not changed:
   its functions keep calling each other as before.

   (def shop (instrument-ns either 'legacy.shop))
   ((:parse-line shop) \"pear:2\")"
  {:malli/schema [:function
                 [:=> [:cat MonadInstance :symbol] [:map-of :keyword AnyFn]]
                 [:=> [:cat MonadInstance :symbol [:=> [:cat MonadInstance AnyFn] AnyFn]] [:map-of :keyword AnyFn]]]}
  ([m ns-sym]
   (instrument-ns m ns-sym instrument))
  ([m ns-sym make]
   (->> ns-sym
        vars/function-vars
        (map (fn [v] [(vars/name-key v) (make m @v)]))
        (into (sorted-map)))))
