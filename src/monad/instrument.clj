(ns monad.instrument
  "Plain functions made monadic, for any monad.

   - `instrument`     a plain function returning monadic values; exceptions
                      become failures when the monad implements
                      monad.error/MonadError
   - `traced`         instrument, plus one monad.writer/tell per event of the
                      call (needs monad.writer/MonadWriter)
   - `instrument-ns`  either, for every function of a namespace

   bucket.wrap/wrap is `traced` on the Bucket monad."
  (:require [clojure.string :as str]
            [monad]
            [monad.error :as error]
            [monad.writer :as writer]
            [util.format :as format]
            [util.opts :as opts]
            [util.vars :as vars]))

(defn attempt
  "Call `thunk` and return [value nil], or [nil exception] when it throws an
   Exception. Errors (StackOverflowError, OutOfMemoryError, ...) propagate.
   After an InterruptedException the thread's interrupt flag is set again,
   so code further up still sees the request to stop."
  [thunk]
  (try
    [(thunk) nil]
    (catch Exception e
      (when (instance? InterruptedException e)
        (.interrupt (Thread/currentThread)))
      [nil e])))

(defn- run-plainly
  "Call `thunk` and return [value nil]; exceptions propagate."
  [thunk]
  [(thunk) nil])

(defn- attempt-for
  "How calls are run for `m`: with `attempt-fn` when m can fail, else
   plainly, so exceptions propagate."
  [m attempt-fn]
  (if (error/can-fail? m) attempt-fn run-plainly))

(defn- outcome-in
  "The monadic value for the outcome [value failure] of a call: (pure m
   value), or (error/throw-error m failure)."
  [m [value failure]]
  (if failure
    (error/throw-error m failure)
    (monad/pure m value)))

(defn instrument
  "The plain function `f` made into one returning monadic values:
   ((instrument m f) x y) = (monad/pure m (f x y)).

   When `m` implements MonadError, an exception thrown by f becomes
   (error/throw-error m exception) instead of escaping; otherwise it propagates.

   Options (a map):
   - :attempt  (fn [thunk] [value nil] or [nil throwable]): runs the call and
               decides what is caught (default `attempt`, every Exception)"
  ([m f]
   (instrument m f {}))
  ([m f options]
   (opts/check! "instrument" #{:attempt} options)
   (let [run (attempt-for m (:attempt options attempt))]
     (fn [& args]
       (->> (run (fn [] (apply f args)))
            (outcome-in m))))))

;;; traced: instrument, recording each call

(defn describe-event
  "The default log entry `traced` records for an event: a line of text.

   [:enter \"f\"]   \"--> f\"
   [:args (1 2)]    \"args: [1 2]\"
   [:output line]   the line
   [:return 3]      \"returning: 3\"
   [:exit \"f\" e]  \"<-- f\" (e: the failure, or nil)"
  [[kind detail]]
  (case kind
    :enter (str "--> " detail)
    :args (str "args: " (pr-str (vec detail)))
    :output detail
    :return (str "returning: " (pr-str detail))
    :exit (str "<-- " detail)))

(defn- then
  "Bind `mv`, ignore its value, and continue with (next-mv)."
  [m mv next-mv]
  (monad/bind m mv (fn [_] (next-mv))))

(defn- record
  "A monadic value logging `event` as the entry (:entry options) makes of it;
   nothing when that is nil. If making the entry throws and m can fail, the
   failure."
  [m {:keys [entry attempt]} event]
  (let [[made failure] (attempt (fn [] (entry event)))]
    (cond
      failure (error/throw-error m failure)
      (nil? made) (monad/pure m nil)
      :else (writer/tell m made))))

(defn- record-all
  "A monadic value logging `events` in order."
  [m options events]
  (reduce (fn [recorded event]
            (then m recorded (fn [] (record m options event))))
          (monad/pure m nil)
          events))

(defn- printed-lines
  "The non-blank lines of what was printed into `writer`."
  [writer]
  (->> writer
       str
       str/split-lines
       (remove str/blank?)))

(defn- call-capturing
  "Run (apply f args) under :attempt. Returns [[value failure] printed], with
   `printed` the non-blank lines f printed when :capture-output?, else []
   (and the output goes where it always does)."
  [f args {:keys [attempt capture-output?]}]
  (let [call (fn [] (attempt (fn [] (apply f args))))]
    (if capture-output?
      (let [captured (java.io.StringWriter.)
            outcome (binding [*out* (java.io.PrintWriter. captured true)]
                      (call))]
        [outcome (printed-lines captured)])
      [(call) []])))

(defn- returning
  "`result` (a monadic value) followed by the :return event for its value;
   the value stays. Nothing is recorded when result failed."
  [m options result]
  (monad/bind m result (fn [value]
                   (then m
                         (record m options [:return value])
                         (fn [] (monad/pure m value))))))

(defn- run-call
  "One call of `f` on `args`: the lines it printed, then its result (or its
   failure), then the :return event."
  [m f options args]
  (let [[[value failure] printed] (call-capturing f args options)
        output (->> printed
                    (map (fn [line] [:output line]))
                    (record-all m options))]
    (then m output (fn []
                     (if failure
                       (error/throw-error m failure)
                       (returning m options ((:result options) value)))))))

(defn- with-exit
  "`mv` followed by the [:exit name failure] event (failure nil when mv
   succeeded), also when mv failed (if m can fail); the value or the failure
   stays."
  [m options name mv]
  (let [exit (fn [failure] (record m options [:exit name failure]))
        exited-on-failure (if (error/can-fail? m)
                            (error/catch-error m mv (fn [failure]
                                                      (then m (exit failure) (fn [] (error/throw-error m failure)))))
                            mv)]
    (monad/bind m exited-on-failure (fn [value]
                                      (then m (exit nil) (fn [] (monad/pure m value)))))))

(def ^:private traced-keys
  #{:name :entry :around :result :capture-output? :attempt})

(defn- traced-options
  "`options` with the defaults of `traced` filled in for `m` and `f`."
  [m f options]
  (opts/check! "traced" traced-keys options)
  (merge {:name (format/fn-name f)
          :entry describe-event
          :around (fn [run args] (run args))
          :result (partial monad/pure m)
          :capture-output? true}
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
                       util.format/fn-name)
   - :entry            (fn [event] entry): the log entry for an event, or nil
                       to record nothing (default `describe-event`)
   - :around           (fn [run args] ...): calls (run args) and returns what
                       it returns; use it to bind vars around the call or pass
                       f other arguments (default: (run args))
   - :result           (fn [value] monadic-value): puts f's return value into
                       m (default (partial monad/pure m))
   - :capture-output?  record what f prints instead of printing it
                       (default true)
   - :attempt          as for `instrument`"
  ([m f]
   (traced m f {}))
  ([m f options]
   (let [{:keys [name around] :as options} (traced-options m f options)]
     (fn [& args]
       (let [started (record-all m options [[:enter name] [:args args]])
             body (then m started (fn [] (around (partial run-call m f options) args)))]
         (with-exit m options name body))))))

;;; a whole namespace

(defn instrument-ns
  "A map from the name (a keyword) of each public function of the namespace
   `ns-sym` to (make m f), by default (instrument m f). Pass `traced` as
   `make` to record the calls too. The namespace itself is not changed:
   its functions keep calling each other as before.

   (def shop (instrument-ns either 'legacy.shop))
   ((:parse-line shop) \"pear:2\")"
  ([m ns-sym]
   (instrument-ns m ns-sym instrument))
  ([m ns-sym make]
   (->> ns-sym
        vars/function-vars
        (map (fn [v] [(vars/name-key v) (make m @v)]))
        (into (sorted-map)))))
