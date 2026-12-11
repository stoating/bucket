(ns bucket.wrap.trace
  "Trace existing code without changing it.

   `wrap` changes a function's contract (it returns a bucket), so it can't be
   dropped into code that expects the original function. Funneling keeps
   the contract: a funneled function takes and returns plain values and
   throws exactly what it threw before. Its calls are only recorded while a
   function runs under `fill`, which returns a Bucket holding that
   function's value and the trace of every funneled call made while it
   ran:

   ```clojure
   (funnel! #'my.app/total #'my.app/report)   ; or (funnel! 'my.app)
   (report [1 2 3])                           ; => \"total=6\", nothing recorded
   (fill (fn [] (report [1 2 3])))            ; => Bucket, value \"total=6\"
   ;;   --> my.app/report
   ;;       args: [[1 2 3]]
   ;;       --> my.app/total
   ;;           args: [[1 2 3]]
   ;;           returning: 6
   ;;       <-- my.app/total (my.app/report)
   ;;       returning: \"total=6\"
   ;;   <-- my.app/report
   (unfunnel!)
   ```

   Inside `fill`, exceptions keep propagating through your code as before
   (so its own try/catch still works); the trace records where they were
   thrown. An exception that escapes the function given to `fill` becomes the bucket's
   error.
   Printed output is captured into the trace.

   The trace travels into `future`, `pmap` and other code that conveys
   bindings; calls on other threads, and calls outside `fill`, run the
   original function after one check.

   Limits of the approach (it works by replacing the var's function):
   - only calls through the var are seen: not inlined functions (`+`, `inc`,
     most of clojure.core), code compiled with direct linking, `letfn` or
     local functions
   - macros, multimethods and protocol methods are skipped
   - funneling is global (every thread sees the funneled function)"
  (:require [util.defaults :as default]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [util.opts :as opts]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

;;; the trace being collected

(def ^:dynamic *trace*
  "While a `fill` block runs: {:logs (atom [...]), :opts {...},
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
          :check-secrets? (and check? (:check-secrets? opts true)))))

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
                           (fn [value] (-> value
                                           pp/pprint
                                           with-out-str
                                           str/trimr)))
        pad (->> " "
                 (repeat (count return-label))
                 (apply str))]
    (->> text
         str/split-lines
         (str/join (str "\n" pad))
         (str return-label))))

(defn- unloggable
  "Log text for a value whose rendering threw `t`."
  [label t]
  (str label
       "<could not be logged: "
       (-> t
           class
           .getSimpleName)
       ">"))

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

(defn- throw-text
  "What `t` is: \"ExceptionInfo: no price for kiwi\"."
  [t]
  (str (-> t
           class
           .getSimpleName)
       (when-let [message (ex-message t)] (str ": " message))))

(defn- describe-throw [t]
  (str "threw " (throw-text t)))

(defn- record-call!
  "Append the --> or <-- entry of a call to the trace, marked with `call`
   (see bucket.log.entry/call-marker)."
  [{:keys [logs]} indent message call]
  (swap! logs log/log message
         :indent indent
         :level :info
         :call call))

(defn- record-throw!
  "Record what `t` is (in the body, where it was thrown) and the <-- line
   (at the call's own indent)."
  [trace call-indent body-indent fname caller t]
  (when (first-sighting! trace t)
    (record! trace body-indent :error (describe-throw t)))
  (record-call! trace call-indent
                (entry/exit-message fname caller true)
                (entry/call-marker :exit fname (throw-text t))))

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
    (record-call! trace call-indent (str "--> " fname) (entry/call-marker :enter fname))
    (record-args! trace body-indent rendered-args)
    (let [ret (try
                (binding [entry/*indent* body-indent
                          entry/*caller* fname]
                  (apply f args))
                (catch Throwable t
                  (record-throw! trace call-indent body-indent fname caller t)
                  (throw t)))]
      (record-return! trace body-indent ret)
      (record-call! trace call-indent
                    (entry/exit-message fname caller false)
                    (entry/call-marker :exit fname))
      ret)))

;;; funneling vars

(defonce ^:private funneled (atom {}))

(def ^:private tracer-namespaces
  "bucket's own namespaces loaded by the time this one is: the code that runs
   while a call is being recorded. Funneling them would trace the tracer."
  (into #{'bucket 'monad 'monad.error 'monad.writer 'monad.instrument}
        (comp (map ns-name)
              (filter (fn [ns-sym] (re-matches #"(bucket|monad|util|schemas)(\..*)?" (str ns-sym)))))
        (all-ns)))

(defn- own-namespace?
  "True for namespaces that must not be funneled: the tracer's own code and
   anything under clojure.*."
  [ns-sym]
  (or (contains? tracer-namespaces ns-sym)
      (str/starts-with? (str ns-sym) "clojure.")))

(defn- var-name [v]
  (let [{:keys [ns name]} (meta v)]
    (str (ns-name ns) "/" name)))

(defn- funnelable? [v]
  (let [m (meta v)]
    (and (var? v)
         (bound? v)
         (fn? @v)
         (not (:macro m))
         (not (:protocol m))
         (-> m
             :ns
             ns-name
             own-namespace?
             not))))

(defn- traced-fn
  "The function a funneled var holds: records calls inside `fill`,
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

(defn- interned-vars-of
  "Every var interned in namespace `t` (a symbol or a namespace)."
  [t]
  (-> t
      the-ns
      ns-interns
      vals))

(defn- funnelable-vars-of
  "The funnelable vars of namespace `t`. Throws for bucket's own
   namespaces and clojure.*."
  [t]
  (let [ns-sym (ns-name (the-ns t))]
    (when (own-namespace? ns-sym)
      (throw (ex-info (str "funnel!: can't funnel " ns-sym
                           " (bucket's own namespaces and clojure.* are excluded)")
                      {:ns ns-sym})))
    (->> ns-sym
         interned-vars-of
         (filter funnelable?))))

(defn- target->vars
  "The vars a target of `funnel!` names: a var, or the funnelable
   vars of a namespace (symbol or object)."
  [t]
  (cond
    (var? t) [t]
    (namespace-target? t) (funnelable-vars-of t)
    :else (throw (ex-info (str "funnel!: expected a var or a namespace, got " (pr-str t))
                          {:target t}))))

(defn- funneled? [v]
  (contains? @funneled v))

(defn- funnel-var!
  "Replace `v`'s function with a traced one, remembering the original."
  [v]
  (when-not (funnelable? v)
    (throw (ex-info (str "funnel!: " v " can't be funneled"
                         " (only plain functions outside bucket's own namespaces and clojure.*)")
                    {:var v})))
  (let [original @v]
    (alter-var-root v (fn [f] (traced-fn v f)))
    (swap! funneled assoc v original)
    v))

(defn- unfunnel-var!
  "Put back `v`'s original function."
  [v]
  (alter-var-root v (constantly (get @funneled v)))
  (swap! funneled dissoc v)
  v)

(defn funnel!
  "Funnel vars so their calls are recorded inside `fill`. Each target is
   a var (#'my.app/f) or a namespace (symbol or object) meaning all its
   functions. Functions keep their behaviour; outside `fill` they just call
   the original. Already-funneled vars are left alone. Returns the vars
   newly funneled.

   A var that can't be funneled (a macro, a multimethod, a protocol method,
   not a function, or in bucket's own namespaces or clojure.*) throws when
   named directly and is skipped when part of a namespace."
  [& targets]
  (->> targets
       (mapcat target->vars)
       distinct
       (remove funneled?)
       (mapv funnel-var!)))

(defn- restorable-vars
  "The vars `unfunnel!` may restore for a target: the var itself, or every
   var of a namespace (only the funneled ones are restored)."
  [target]
  (if (var? target)
    [target]
    (interned-vars-of target)))

(defn unfunnel!
  "Restore the original functions of `targets` (vars or namespaces), or of
   every funneled var when called without arguments. Returns the vars
   restored."
  [& targets]
  (let [candidates (if (seq targets)
                     (mapcat restorable-vars targets)
                     (keys @funneled))]
    (->> candidates
         distinct
         (filter funneled?)
         (mapv unfunnel-var!))))

(defn funneled-vars
  "The vars currently funneled."
  []
  (-> @funneled
      keys
      set))

;;; collecting

(def ^:private traced-keys
  #{:log-limits :args-limits :return-limits :secret-keys :check-secrets?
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
   ((with-funnels vars (report x)) instead of
   (with-funnels vars (fn [] (report x)))) fails up front."
  [op thunk]
  (when-not (fn? thunk)
    (throw (ex-info (str op ": expected a function of no arguments, e.g. (" op
                         " (fn [] ...)), got " (type/type-name thunk))
                    {:thunk thunk}))))

(defn- callable?
  "A function or a var holding one: what fill can call. Not any IFn, so a
   value passed by mistake (a map, a keyword) isn't called."
  [f]
  (or (fn? f) (var? f)))

(defn- check-callable!
  "Throw unless `f` is callable, so passing a call's result
   ((fill (report x)) instead of (fill report x)) fails up front instead of
   having run unrecorded."
  [f]
  (when-not (callable? f)
    (throw (ex-info (str "fill: expected a function to call, e.g. (fill f x) or (fill (fn [] ...)), got "
                         (type/type-name f)
                         (when (map? f) " (a map comes first only as options)"))
                    {:f f}))))

(defn- options-first?
  "Whether fill's first argument is its options map (nil counts as no options)."
  [first-arg]
  (or (map? first-arg) (nil? first-arg)))

(defn- split-fill-args
  "fill's arguments as [opts f args]: an optional options map, the function,
   and the arguments to call it with."
  [[first-arg & more :as arguments]]
  (if (options-first? first-arg)
    [(or first-arg {}) (first more) (rest more)]
    [{} first-arg (rest arguments)]))

(defn- check-meta-map!
  "fill's :meta is the new bucket's meta, so it must be a map (unlike the
   :meta of pass or wrap, which is a combining strategy)."
  [options]
  (when (and (contains? options :meta) (not (map? (:meta options))))
    (throw (ex-info (str "fill: :meta must be a map, the meta of the new bucket, got "
                         (type/type-name (:meta options)))
                    {:option :meta}))))

(defn- check-traced-opts!
  "Validate fill's options: known keys, a :meta map, valid limits."
  [opts]
  (opts/check! "fill" traced-keys opts)
  (check-meta-map! opts)
  (doseq [k [:log-limits :args-limits :return-limits]
          :when (contains? opts k)]
    (limit/check! "fill" k (get opts k))))

(defn- call-capturing
  "Call `thunk` with *out* bound to writer `out`, when there is one."
  [thunk out]
  (if out
    (binding [*out* out] (thunk))
    (thunk)))

(defn fill
  "Fill a bucket by calling `f` with `args`: its value, or its error if an
   exception escapes it, with everything it printed and every call it made
   to a funneled function (see `funnel!`) as logs.

   ```clojure
   (fill legacy/checkout cart)                  ; => Bucket
   (fill {:name \"nightly\"} legacy/checkout cart)
   (fill (fn [] (load-cart) (legacy/checkout cart)))   ; a block of code
   (partial fill legacy/checkout)               ; a step: value -> Bucket
   ```

   Pass the function and its arguments, not the result of calling it: in
   (fill (legacy/checkout cart)) the call has already run, unrecorded, by
   the time fill sees it, so that throws.

   `opts` (optional, first, so `args` can come last):
   - :log-limits / :args-limits / :return-limits  limits for logged values
                                    (see bucket.log.limit)
   - :secret-keys    map keys always logged as <redacted>
   - :check-secrets?  redact log lines that look like passwords (default true)
   - :log-return?    log return values (default true)
   - :spacing        indent per nesting level (default 4)
   - :capture-stdout? record printed output in the trace (default true)
   - :name, :meta    for the resulting bucket"
  [& arguments]
  (let [[opts f args] (split-fill-args arguments)
        _ (check-callable! f)
        _ (check-traced-opts! opts)
        call (fn [] (apply f args))
        trace {:logs (atom []) :opts opts :seen (atom #{})}
        out (when (:capture-stdout? opts true) (capture-writer trace))
        [value failure] (binding [*trace* trace
                                  entry/*indent* 0]
                          (type/attempt (fn [] (call-capturing call out))))]
    (when out (.close ^java.io.Writer out))
    (type/make "fill"
               (cond-> {:value value
                        :logs @(:logs trace)
                        :meta (:meta opts {})
                        :errors (if failure [failure] [])}
                 (:name opts) (assoc :name (:name opts))))))

(defn with-funnels
  "Funnel `targets` (vars or namespaces, see `funnel!`), call `thunk`
   (a function of no arguments), then restore those that weren't funneled
   before. Returns what thunk returns. Usually combined with `fill`:

   (with-funnels [#'total #'report]
     (fn [] (fill (fn [] (report [1 2 3])))))"
  [targets thunk]
  (check-thunk! "with-funnels" thunk)
  (let [added (apply funnel! targets)]
    (try
      (thunk)
      (finally
        (apply unfunnel! added)))))
