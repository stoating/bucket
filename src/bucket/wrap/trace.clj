(ns bucket.wrap.trace
  "Trace existing code without changing it.

   `wrap` changes a function's contract (it returns a bucket), so it can't be
   dropped into code that expects the original function. Instrumenting keeps
   the contract: an instrumented function takes and returns plain values and
   throws exactly what it threw before. Its calls are only recorded while a
   function runs under `traced`, which returns a Bucket holding that
   function's value and the trace of every instrumented call made while it
   ran:

   ```clojure
   (instrument! #'my.app/total #'my.app/report)   ; or (instrument! 'my.app)
   (report [1 2 3])                               ; => \"total=6\", untraced
   (traced (fn [] (report [1 2 3])))              ; => Bucket, value \"total=6\"
   ;;   --> my.app/report
   ;;       args: [[1 2 3]]
   ;;       --> my.app/total
   ;;           args: [[1 2 3]]
   ;;           returning: 6
   ;;       <-- my.app/total (my.app/report)
   ;;       returning: \"total=6\"
   ;;   <-- my.app/report
   (unstrument!)
   ```

   Inside `traced`, exceptions keep propagating through your code as before
   (so its own try/catch still works); the trace records where they were
   thrown. An exception that escapes the traced function becomes the bucket's
   error.
   Printed output is captured into the trace.

   The trace travels into `future`, `pmap` and other code that conveys
   bindings; calls on other threads, and calls outside `traced`, run the
   original function after one check.

   Limits of the approach (it works by replacing the var's function):
   - only calls through the var are seen: not inlined functions (`+`, `inc`,
     most of clojure.core), code compiled with direct linking, `letfn` or
     local functions
   - macros, multimethods and protocol methods are skipped
   - instrumenting is global (every thread sees the instrumented function)"
  (:require [util.defaults :as default]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

;;; the trace being collected

(def ^:dynamic *trace*
  "While a `traced` block runs: {:logs (atom [...]), :opts {...},
   :seen (atom #{throwables already recorded})}. nil otherwise."
  nil)

(defn- record!
  "Append a log entry to the trace. With `check?`, the line is hidden when it
   looks like it holds a password (only used for logged values, like wrap)."
  ([trace indent level message] (record! trace indent level message false))
  ([{:keys [logs opts]} indent level message check?]
   (swap! logs log/log message
          :indent indent
          :level level
          :check-secrets (and check? (:check-secrets opts true)))))

(defn- render-args [args {:keys [args-limits log-limits secret-keys]}]
  (limit/render (vec args)
                (limit/resolve-limits log-limits args-limits)
                (fn [value] (secret/redact value (set secret-keys)))
                pr-str))

(def ^:private return-label "returning: ")

(defn- render-return [value {:keys [return-limits log-limits secret-keys]}]
  (let [text (limit/render value
                           (limit/resolve-limits log-limits return-limits)
                           (fn [value] (secret/redact value (set secret-keys)))
                           (fn [value] (-> value pp/pprint with-out-str str/trimr)))
        pad (->> " " (repeat (count return-label)) (apply str))]
    (->> text
         str/split-lines
         (str/join (str "\n" pad))
         (str return-label))))

(defn- unloggable
  "Log text for a value whose rendering threw `t`."
  [label t]
  (str label "<could not be logged: " (-> t class .getSimpleName) ">"))

(defn- record-args!
  "Record the args: line from `rendered`, an `attempt` result."
  [trace indent [text failure]]
  (if failure
    (record! trace indent :warning (unloggable "args: " failure))
    (record! trace indent :info (str "args: " text) true)))

(defn- record-return! [trace indent ret]
  (when (:log-return? (:opts trace) true)
    (let [[text failure] (type/attempt (fn [] (render-return ret (:opts trace))))]
      (record! trace indent :info
               (if failure (unloggable return-label failure) text)
               true))))

(defn- first-sighting!
  "True the first time this trace sees `t`. An exception passing up through
   several traced calls is reported once, where it was thrown."
  [trace t]
  (let [[seen-before _] (swap-vals! (:seen trace) conj t)]
    (not (contains? seen-before t))))

(defn- describe-throw [t]
  (str "threw " (-> t class .getSimpleName)
       (when-let [message (ex-message t)] (str ": " message))))

(defn- record-throw!
  "Record what `t` is (in the body, where it was thrown) and the <-- line
   (at the call's own indent)."
  [trace call-indent body-indent fname caller t]
  (when (first-sighting! trace t)
    (record! trace body-indent :error (describe-throw t)))
  (record! trace call-indent :info (entry/exit-message fname caller true)))

(defn- traced-call
  "Run (apply f args) recording the call in `trace`: the --> line at the
   caller's indent; the args, anything printed, nested calls and the return
   value (or what was thrown) one step in; then the <-- line back at the
   caller's indent, naming the function returned to. Exceptions are rethrown unchanged."
  [trace fname f args]
  (let [call-indent entry/*indent*
        caller entry/*caller*
        body-indent (+ call-indent (:spacing (:opts trace) default/spacing))
        rendered-args (type/attempt (fn [] (render-args args (:opts trace))))]
    (record! trace call-indent :info (str "--> " fname))
    (record-args! trace body-indent rendered-args)
    (let [ret (try
                (binding [entry/*indent* body-indent
                          entry/*caller* fname]
                  (apply f args))
                (catch Throwable t
                  (record-throw! trace call-indent body-indent fname caller t)
                  (throw t)))]
      (record-return! trace body-indent ret)
      (record! trace call-indent :info (entry/exit-message fname caller false))
      ret)))

;;; instrumenting vars

(defonce ^:private instrumented (atom {}))

(def ^:private tracer-namespaces
  "bucket's own namespaces loaded by the time this one is: the code that runs
   while a call is being recorded. Instrumenting them would trace the tracer."
  (into #{'bucket 'monad}
        (comp (map ns-name)
              (filter (fn [ns-sym] (re-matches #"(bucket|monad|util|schemas)(\..*)?" (str ns-sym)))))
        (all-ns)))

(defn- own-namespace?
  "True for namespaces that must not be instrumented: the tracer's own code and
   anything under clojure.*."
  [ns-sym]
  (or (contains? tracer-namespaces ns-sym)
      (str/starts-with? (str ns-sym) "clojure.")))

(defn- var-name [v]
  (let [{:keys [ns name]} (meta v)]
    (str (ns-name ns) "/" name)))

(defn- instrumentable? [v]
  (let [m (meta v)]
    (and (var? v)
         (bound? v)
         (fn? @v)
         (not (:macro m))
         (not (:protocol m))
         (-> m :ns ns-name own-namespace? not))))

(defn- traced-fn
  "The function an instrumented var holds: records calls inside `traced`,
   else calls the original `f`. Named after the var (:name metadata), so
   wrap and the <-- lines still show the var's name."
  [v f]
  (let [fname (var-name v)]
    (with-meta
      (fn [& args]
        (if-let [trace *trace*]
          (traced-call trace fname f args)
          (apply f args)))
      {:name fname})))

(defn- namespace-target? [t]
  (or (symbol? t) (instance? clojure.lang.Namespace t)))

(defn- instrumentable-vars-of
  "The instrumentable vars of namespace `t`. Throws for bucket's own
   namespaces and clojure.*."
  [t]
  (let [ns-sym (ns-name (the-ns t))]
    (when (own-namespace? ns-sym)
      (throw (ex-info (str "instrument!: can't instrument " ns-sym
                           " (bucket's own namespaces and clojure.* are excluded)")
                      {:ns ns-sym})))
    (->> ns-sym the-ns ns-interns vals (filter instrumentable?))))

(defn- target->vars
  "The vars a target of `instrument!` names: a var, or the instrumentable
   vars of a namespace (symbol or object)."
  [t]
  (cond
    (var? t) [t]
    (namespace-target? t) (instrumentable-vars-of t)
    :else (throw (ex-info (str "instrument!: expected a var or a namespace, got " (pr-str t))
                          {:target t}))))

(defn- instrumented? [v]
  (contains? @instrumented v))

(defn- instrument-var!
  "Replace `v`'s function with a traced one, remembering the original."
  [v]
  (when-not (instrumentable? v)
    (throw (ex-info (str "instrument!: " v " can't be instrumented"
                         " (only plain functions outside bucket's own namespaces and clojure.*)")
                    {:var v})))
  (let [original @v]
    (alter-var-root v (fn [f] (traced-fn v f)))
    (swap! instrumented assoc v original)
    v))

(defn- unstrument-var!
  "Put back `v`'s original function."
  [v]
  (alter-var-root v (constantly (get @instrumented v)))
  (swap! instrumented dissoc v)
  v)

(defn instrument!
  "Instrument vars so their calls are recorded inside `traced`. Each target is
   a var (#'my.app/f) or a namespace (symbol or object) meaning all its
   functions. Functions keep their behaviour; outside `traced` they just call
   the original. Already-instrumented vars are left alone. Returns the vars
   newly instrumented.

   A var that can't be instrumented (a macro, a multimethod, a protocol method,
   not a function, or in bucket's own namespaces or clojure.*) throws when
   named directly and is skipped when part of a namespace."
  [& targets]
  (->> targets
       (mapcat target->vars)
       distinct
       (remove instrumented?)
       (mapv instrument-var!)))

(defn unstrument!
  "Restore the original functions of `targets` (vars or namespaces), or of
   every instrumented var when called without arguments. Returns the vars
   restored."
  [& targets]
  (let [candidates (if (seq targets)
                     (mapcat (fn [t] (if (var? t) [t] (-> t the-ns ns-interns vals))) targets)
                     (keys @instrumented))]
    (->> candidates
         distinct
         (filter instrumented?)
         (mapv unstrument-var!))))

(defn instrumented-vars
  "The vars currently instrumented."
  []
  (-> @instrumented keys set))

;;; collecting

(def ^:private traced-keys
  #{:log-limits :args-limits :return-limits :secret-keys :check-secrets
    :log-return? :spacing :capture-stdout? :name :meta})

(defn- written-text
  "The text of a Writer.write call: a char code, a string or a char array,
   optionally a slice of it."
  ([x]
   (cond
     (integer? x) (str (char x))
     (string? x) x
     :else (String. ^chars x)))
  ([x off len]
   (if (string? x)
     (subs x off (+ off len))
     (String. ^chars x (int off) (int len)))))

(defn- capture-writer
  "A Writer that records each printed line into `trace` at the current indent."
  [trace]
  (let [buf (StringBuilder.)
        flush-line! (fn []
                      (let [line (str buf)]
                        (.setLength buf 0)
                        (record! trace entry/*indent* :info line)))
        capture! (fn [text]
                   (locking buf
                     (doseq [c text]
                       (if (= c \newline)
                         (flush-line!)
                         (.append buf c)))))]
    (proxy [java.io.Writer] []
      (write
        ([x] (capture! (written-text x)))
        ([x off len] (capture! (written-text x off len))))
      (flush [] nil)
      (close []
        (locking buf
          (when (pos? (.length buf)) (flush-line!)))))))

(defn- check-thunk!
  "Throw unless `thunk` is a function, so passing code directly
   ((traced (report x)) instead of (traced (fn [] (report x)))) fails up
   front instead of running untraced."
  [op thunk]
  (when-not (fn? thunk)
    (throw (ex-info (str op ": expected a function of no arguments, e.g. (" op
                         " (fn [] ...)), got " (type/type-name thunk))
                    {:thunk thunk}))))

(defn- check-traced-opts! [opts]
  (step/check-step-opts! "traced" traced-keys opts)
  (doseq [k [:log-limits :args-limits :return-limits]
          :when (contains? opts k)]
    (limit/check! "traced" k (get opts k))))

(defn- call-capturing
  "Call `thunk` with *out* bound to writer `out`, when there is one."
  [thunk out]
  (if out
    (binding [*out* out] (thunk))
    (thunk)))

(defn traced
  "Call `thunk` (a function of no arguments), recording every call to an
   instrumented function (see `instrument!`), and return a Bucket: the thunk's
   value, or its error if an exception escapes it, with the trace as logs.

   `opts` (optional, first):
   - :log-limits / :args-limits / :return-limits  limits for logged values
                                    (see bucket.log.limit)
   - :secret-keys    map keys always logged as <redacted>
   - :check-secrets  redact log lines that look like passwords (default true)
   - :log-return?    log return values (default true)
   - :spacing        indent per nesting level (default 4)
   - :capture-stdout? record printed output in the trace (default true)
   - :name, :meta    for the resulting bucket"
  ([thunk] (traced {} thunk))
  ([opts thunk]
   (check-thunk! "traced" thunk)
   (let [opts (or opts {})
         _ (check-traced-opts! opts)
         trace {:logs (atom []) :opts opts :seen (atom #{})}
         out (when (:capture-stdout? opts true) (capture-writer trace))
         [value failure] (binding [*trace* trace
                                   entry/*indent* 0]
                           (type/attempt (fn [] (call-capturing thunk out))))]
     (when out (.close ^java.io.Writer out))
     (type/make "traced"
                (cond-> {:value value
                         :logs @(:logs trace)
                         :meta (:meta opts {})
                         :errors (if failure [failure] [])}
                  (:name opts) (assoc :name (:name opts)))))))

(defn with-instrumented
  "Instrument `targets` (vars or namespaces, see `instrument!`), call `thunk`
   (a function of no arguments), then restore those that weren't instrumented
   before. Returns what thunk returns. Usually combined with `traced`:

   (with-instrumented [#'total #'report]
     (fn [] (traced (fn [] (report [1 2 3])))))"
  [targets thunk]
  (check-thunk! "with-instrumented" thunk)
  (let [added (apply instrument! targets)]
    (try
      (thunk)
      (finally
        (apply unstrument! added)))))
