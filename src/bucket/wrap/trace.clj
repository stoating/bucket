(ns bucket.wrap.trace
  "Trace existing code without changing it.

   `wrap` changes a function's contract (it returns a bucket), so it can't be
   dropped into code that expects the original function. Instrumenting keeps
   the contract: an instrumented function takes and returns plain values and
   throws exactly what it threw before. Its calls are only recorded inside a
   `traced` block, which returns a Bucket holding the body's value and the
   trace of every instrumented call made while it ran:

   ```clojure
   (instrument! #'my.app/total #'my.app/report)   ; or (instrument! 'my.app)
   (report [1 2 3])                               ; => \"total=6\", untraced
   (traced (report [1 2 3]))                      ; => Bucket, value \"total=6\"
   ;;   --> my.app/report
   ;;   args: [[1 2 3]]
   ;;       --> my.app/total
   ;;       args: [[1 2 3]]
   ;;       returning: 6
   ;;       <-- my.app/total
   ;;   returning: \"total=6\"
   ;;   <-- my.app/report
   (unstrument!)
   ```

   Inside `traced`, exceptions keep propagating through your code as before
   (so its own try/catch still works); the trace records where they were
   thrown. An exception that escapes the whole body becomes the bucket's error.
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

(defn- traced-call
  "Run (apply f args) recording the call in `trace`."
  [trace fname f args]
  (let [opts (:opts trace)
        indent (+ entry/*indent* (:spacing opts default/spacing))
        args-text (type/try-catching (fn [t] {::failed t}) (render-args args opts))]
    (record! trace indent :info (str "--> " fname))
    (if (map? args-text)
      (record! trace indent :warning (str "args: <could not be logged: "
                                          (.getSimpleName (class (::failed args-text))) ">"))
      (record! trace indent :info (str "args: " args-text) true))
    (let [ret (try
                (binding [entry/*indent* indent]
                  (apply f args))
                (catch Throwable t
                  (when-not (contains? @(:seen trace) t)
                    (swap! (:seen trace) conj t)
                    (record! trace indent :error
                             (str "threw " (.getSimpleName (class t))
                                  (when-let [m (ex-message t)] (str ": " m)))))
                  (record! trace indent :info (str "<-- " fname " (threw)"))
                  (throw t)))]
      (when (:log-return? opts true)
        (let [text (type/try-catching (fn [t] {::failed t}) (render-return ret opts))]
          (record! trace indent :info
                   (if (map? text)
                     (str "returning: <could not be logged: "
                          (.getSimpleName (class (::failed text))) ">")
                     text)
                   true)))
      (record! trace indent :info (str "<-- " fname))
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

(defn- traced-fn [v f]
  (let [fname (var-name v)]
    (fn [& args]
      (if-let [trace *trace*]
        (traced-call trace fname f args)
        (apply f args)))))

(defn- targets->vars
  "Vars named by `targets`: vars, or namespace symbols/objects meaning all
   their instrumentable interned vars."
  [targets]
  (mapcat (fn [t]
            (cond
              (var? t) [t]
              (or (symbol? t) (instance? clojure.lang.Namespace t))
              (let [ns (the-ns t)]
                (when (own-namespace? (ns-name ns))
                  (throw (ex-info (str "instrument!: can't instrument " (ns-name ns)
                                       " (bucket's own namespaces and clojure.* are excluded)")
                                  {:ns (ns-name ns)})))
                (->> ns ns-interns vals (filter instrumentable?)))
              :else (throw (ex-info (str "instrument!: expected a var or a namespace, got " (pr-str t))
                                    {:target t}))))
          targets))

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
  (vec
   (for [v (targets->vars targets)
         :when (not (contains? @instrumented v))]
     (do
       (when-not (instrumentable? v)
         (throw (ex-info (str "instrument!: " v " can't be instrumented"
                              " (only plain functions outside bucket's own namespaces and clojure.*)")
                         {:var v})))
       (let [original @v]
         (alter-var-root v (fn [f] (traced-fn v f)))
         (swap! instrumented assoc v original)
         v)))))

(defn unstrument!
  "Restore the original functions of `targets` (vars or namespaces), or of
   every instrumented var when called without arguments. Returns the vars
   restored."
  [& targets]
  (let [vs (if (seq targets)
             (->> targets
                  (mapcat (fn [t] (if (var? t) [t] (-> t the-ns ns-interns vals))))
                  (filter (fn [v] (contains? @instrumented v))))
             (keys @instrumented))]
    (vec
     (for [v vs
           :let [original (get @instrumented v)]
           :when original]
       (do (alter-var-root v (constantly original))
           (swap! instrumented dissoc v)
           v)))))

(defn instrumented-vars
  "The vars currently instrumented."
  []
  (-> @instrumented keys set))

;;; collecting

(def ^:private traced-keys
  #{:log-limits :args-limits :return-limits :secret-keys :check-secrets
    :log-return? :spacing :capture-stdout? :name :meta})

(defn- capture-writer
  "A Writer that records each printed line into `trace` at the current indent."
  [trace]
  (let [buf (StringBuilder.)
        flush-line! (fn []
                      (let [line (str buf)]
                        (.setLength buf 0)
                        (record! trace entry/*indent* :info line)))]
    (proxy [java.io.Writer] []
      (write
        ([x]
         (locking buf
           (if (integer? x)
             (if (= (int x) (int \newline)) (flush-line!) (.append buf (char x)))
             (doseq [c (str x)]
               (if (= c \newline) (flush-line!) (.append buf c))))))
        ([x off len]
         (.write ^java.io.Writer this (if (string? x)
                                        (subs x off (+ off len))
                                        (String. ^chars x (int off) (int len))))))
      (flush [] nil)
      (close []
        (locking buf
          (when (pos? (.length buf)) (flush-line!)))))))

(defn traced*
  "Function behind `traced`: call `thunk` while recording instrumented calls,
   and return a Bucket with its value (or its error) and the trace."
  [opts thunk]
  (step/check-step-opts! "traced" traced-keys (or opts {}))
  (doseq [k [:log-limits :args-limits :return-limits]
          :when (contains? opts k)]
    (limit/check! "traced" k (get opts k)))
  (let [trace {:logs (atom []) :opts (or opts {}) :seen (atom #{})}
        capture? (:capture-stdout? opts true)
        out (when capture? (capture-writer trace))
        result (binding [*trace* trace
                         entry/*indent* 0]
                 (type/try-catching (fn [t] {::failed t})
                   (let [v (if capture?
                             (binding [*out* out] (thunk))
                             (thunk))]
                     {::value v})))]
    (when out (.close ^java.io.Writer out))
    (type/make "traced"
               (cond-> {:value (::value result)
                        :logs @(:logs trace)
                        :meta (:meta opts {})
                        :errors (if (contains? result ::failed) [(::failed result)] [])}
                 (:name opts) (assoc :name (:name opts))))))

(defmacro traced
  "Run `body`, recording every call to an instrumented function (see
   `instrument!`), and return a Bucket: the body's value, or its error if an
   exception escapes it, with the trace as logs.

   An options map may come first:
   - :log-limits / :args-limits / :return-limits  limits for logged values
                                    (see bucket.log.limit)
   - :secret-keys    map keys always logged as <redacted>
   - :check-secrets  redact log lines that look like passwords (default true)
   - :log-return?    log return values (default true)
   - :spacing        indent per nesting level (default 4)
   - :capture-stdout? record printed output in the trace (default true)
   - :name, :meta    for the resulting bucket"
  [& body]
  (let [[opts body] (if (map? (first body)) [(first body) (rest body)] [{} body])]
    `(traced* ~opts (fn [] ~@body))))

(defmacro with-instrumented
  "Instrument `targets` (vars or namespaces, see `instrument!`) while `body`
   runs, then restore those that weren't instrumented before. Usually combined
   with `traced`:

   (with-instrumented [#'total #'report]
     (traced (report [1 2 3])))"
  [targets & body]
  `(let [added# (instrument! ~@targets)]
     (try
       ~@body
       (finally
         (apply unstrument! added#)))))
