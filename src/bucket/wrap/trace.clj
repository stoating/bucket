(ns bucket.wrap.trace
  "Trace existing code without changing it.

   `wrap` changes a function's contract (it returns a bucket), so it can't be
   dropped into code that expects the original function. Funneling keeps
   the contract: a traced function takes and returns plain values and
   throws exactly what it threw before. Its calls are only recorded while a
   function runs under `fill`, which returns a Bucket holding that
   function's value and the trace of every traced call made while it
   ran:

   ```clojure
   (trace! #'my.app/total #'my.app/report)   ; or (trace! 'my.app)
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
   (untrace!)
   ```

   Inside `fill`, exceptions keep propagating through your code as before
   (so its own try/catch still works); the trace records where they were
   thrown. An exception that escapes the function given to `fill` becomes the bucket's
   error.

   Code written for bucket is traced as `wrap` traces it: a traced
   function that returns a bucket gets the call's lines (-->, args:, its
   own log lines, returning: its value or <-- with its errors) in that
   bucket, so they stay in order as it is poured on. A bucket the function
   given to `fill` returns is poured in. Lines from calls returning plain
   values join the next bucket a top-level call returns, or come first.
   Printed output is captured into the trace.

   The trace travels into `future`, `pmap` and other code that conveys
   bindings; calls on other threads, and calls outside `fill`, run the
   original function after one check.

   Limits of the approach (it works by replacing the var's function):
   - only calls through the var are seen: not inlined functions (`+`, `inc`,
     most of clojure.core), code compiled with direct linking, `letfn` or
     local functions
   - macros, multimethods and protocol methods are skipped
   - tracing is global (every thread sees the traced function)"
  (:require [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.core.step :as step]
            [bucket.log.entry :as entry]
            [bucket.record.standard :as record]
            [bucket.wrap.recorder :as recorder]
            [util.opts :as opts]
            [clojure.string :as str]))

;;; the trace being collected

(def ^:dynamic *trace*
  "While a `fill` block runs: {:logs (atom [...]), :opts {...},
   :record-fn f or nil, :seen (atom #{throwables already recorded})}. nil
   otherwise."
  nil)

(defn- record!
  "Append a log entry, made from bucket.log.entry/append's `options`, to the
   trace."
  [{:keys [logs]} options]
  (when options
    (swap! logs entry/append options)))

(defn- recorded-or-unloggable
  "The entry (bucket.wrap.recorder/recorded) that `make` returns, or, when
   it throws (realizing a value), `raw` saying so: the call goes on."
  [raw make]
  (let [[made failure] (type/attempt make)]
    (if failure
      (assoc raw :value nil :unloggable (-> failure class .getSimpleName))
      made)))

(defn- record-args!
  "Record the args: entry of the call of `fname`, as the trace's recording
   function keeps it."
  [trace depth fname args]
  (let [raw {:kind :args :fn fname :depth depth :value (vec args)}]
    (record! trace (recorded-or-unloggable raw (fn [] (recorder/recorded (:record-fn trace) raw))))))

(defn- record-output!
  "Record a line printed at `depth`, by the traced call `fname` (nil
   outside one), as the trace's recording function keeps it."
  [trace depth fname line]
  (let [raw {:kind :output :fn fname :depth depth :value line}]
    (record! trace (recorded-or-unloggable raw (fn [] (recorder/recorded (:record-fn trace) raw))))))

(defn- record-return!
  "Record the returning: entry of the call of `fname`, as wrap does (see
   bucket.wrap.recorder/return-data)."
  [trace depth fname ret view passed?]
  (let [raw (cond-> {:kind :return :fn fname :depth depth}
              passed? (assoc :passed? true))]
    (record! trace (recorded-or-unloggable
                    raw
                    (fn [] (recorder/return-data (:record-fn trace) view raw ret))))))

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

(defn- record-enter!
  "Record the --> entry of a call of `fname`, marked with its :call marker
   (see bucket.log.entry/call-marker)."
  [trace depth fname]
  (record! trace {:kind :enter :fn fname :depth depth
                  :call (entry/call-marker :enter fname)}))

(defn- record-exit!
  "Record the <-- entry of a call of `fname`, returning to `caller`; `t` is
   what it threw, or nil."
  [trace depth fname caller t]
  (record! trace {:kind :exit :fn fname :caller caller :threw? (some? t) :depth depth
                  :call (if t
                          (entry/call-marker :exit fname (throw-text t))
                          (entry/call-marker :exit fname))}))

(defn- record-throw!
  "Record what `t` is (in the body, where it was thrown) and the <-- entry
   (at the call's own depth)."
  [trace call-depth body-depth fname caller t]
  (when (first-sighting! trace t)
    (record! trace {:level :error :depth body-depth :value (describe-throw t)}))
  (record-exit! trace call-depth fname caller t))

(defn- earlier-part
  "The longest start of `ret`'s logs or errors (`k`) that a bucket among
   `args` already held: what the call didn't add."
  [k args ret]
  (let [all (vec (k ret))]
    (->> args
         (filter type/bucket?)
         (map (fn [arg] (vec (k arg))))
         (filter (fn [held] (and (<= (count held) (count all))
                                 (= held (subvec all 0 (count held))))))
         (reduce (fn [longest held] (if (> (count held) (count longest)) held longest)) []))))

(defn- at-least-depth
  "`entries`, shifted deeper so none is shallower than `depth`."
  [depth entries]
  (let [lowest (when (seq entries) (apply min (map (fn [e] (:depth e 0)) entries)))]
    (if (and lowest (< lowest depth))
      (mapv (fn [e] (assoc e :depth (+ (:depth e 0) (- depth lowest)))) entries)
      (vec entries))))

(defn- take-trace!
  "Remove the trace's entries from index `from` on, and return them."
  [trace from]
  (let [[before _] (swap-vals! (:logs trace) (fn [logs] (subvec logs 0 (min from (count logs)))))]
    (subvec before (min from (count before)))))

(defn- bucket-returned
  "A traced call returned the bucket `ret`: the same bucket, with the call
   recorded in its logs as wrap records it. After what a bucket among the
   args already held: the --> and args: lines and anything printed or
   called inside (taken out of the trace), the log lines the call added,
   then returning: its value, or the <-- line naming its new errors. A call
   at the top also takes the trace recorded before it, so it all stays in
   order once the bucket is poured into the next."
  [trace {:keys [call-depth body-depth caller caller-returns returned-inside entered-at]} fname view args ret]
  (let [logs (vec (:logs ret))
        earlier (earlier-part :logs args ret)
        new-errors (drop (count (earlier-part :errors args ret)) (:errors ret))
        traced (take-trace! trace (if caller entered-at 0))
        closing (if (seq new-errors)
                  (do (recorder/hand-up! caller-returns nil)
                      [{:kind :exit :fn fname :caller caller :threw? false :depth call-depth
                        :call (entry/call-marker :exit fname (error-entry/describe-all new-errors))}])
                  (let [passed? (recorder/noted-passed? returned-inside (:value ret))]
                    (recorder/hand-up! caller-returns (:value ret))
                    [(recorded-or-unloggable
                      (cond-> {:kind :return :fn fname :depth body-depth} passed? (assoc :passed? true))
                      (fn [] (recorder/return-data (:record-fn trace) view
                                                   (cond-> {:fn fname :depth body-depth} passed? (assoc :passed? true))
                                                   (:value ret))))
                     {:kind :exit :fn fname :caller caller :threw? false :depth call-depth
                      :call (entry/call-marker :exit fname)}]))]
    (assoc ret :logs (reduce (fn [sink options] (if options (entry/append sink options) sink))
                             (-> earlier
                                 (into traced)
                                 (into (at-least-depth body-depth (subvec logs (count earlier)))))
                             closing))))

(defn- traced-call
  "Run (apply f args) recording the call in `trace`: the --> entry at the
   caller's depth; the args, anything printed, nested calls and the return
   value (or what was thrown) one level deeper; then the <-- entry back at
   the caller's depth, naming the function returned to. A call returning a
   bucket is recorded in that bucket, as wrap records it (see
   `bucket-returned`).
   Exceptions are rethrown unchanged. `view` is the function's view of its
   value (see bucket.wrap.recorder/show-return-of), or nil."
  [trace fname view f args]
  (let [call-depth entry/*depth*
        caller entry/*caller*
        caller-returns recorder/*nested-return*
        returned-inside (atom nil)
        body-depth (inc call-depth)
        entered-at (count @(:logs trace))]
    (record-enter! trace call-depth fname)
    (record-args! trace body-depth fname args)
    (let [ret (try
                (binding [entry/*depth* body-depth
                          entry/*caller* fname
                          recorder/*nested-return* returned-inside]
                  (apply f args))
                (catch Throwable t
                  (record-throw! trace call-depth body-depth fname caller t)
                  (recorder/hand-up! caller-returns nil)
                  (throw t)))]
      (if (type/bucket? ret)
        (bucket-returned trace {:call-depth call-depth :body-depth body-depth :caller caller
                                :caller-returns caller-returns :returned-inside returned-inside
                                :entered-at entered-at}
                         fname view args ret)
        (do (record-return! trace body-depth fname ret view (recorder/noted-passed? returned-inside ret))
            (recorder/hand-up! caller-returns ret)
            (record-exit! trace call-depth fname caller nil)
            ret)))))

;;; tracing vars

(defonce ^:private tracing (atom {}))

(def ^:private tracer-namespaces
  "bucket's own namespaces loaded by the time this one is: the code that runs
   while a call is being recorded. Funneling them would trace the tracer."
  (into #{'bucket 'monad 'monad.error 'monad.writer 'monad.instrument}
        (comp (map ns-name)
              (filter (fn [ns-sym] (re-matches #"(bucket|monad|util|schemas)(\..*)?" (str ns-sym)))))
        (all-ns)))

(defn- own-namespace?
  "True for namespaces that must not be traced: the tracer's own code and
   anything under clojure.*."
  [ns-sym]
  (or (contains? tracer-namespaces ns-sym)
      (str/starts-with? (str ns-sym) "clojure.")))

(defn- var-name [v]
  (let [{:keys [ns name]} (meta v)]
    (str (ns-name ns) "/" name)))

(defn- traceable? [v]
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
  "The function a traced var holds: records calls inside `fill`,
   else calls the original `f`. Named after the var (:name metadata), so
   wrap and the <-- lines still show the var's name."
  [v f]
  (let [fname (var-name v)]
    (with-meta
      (fn [& args]
        (if-let [trace *trace*]
          (traced-call trace fname (recorder/show-return-of v) f args)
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

(defn- traceable-vars-of
  "The traceable vars of namespace `t`. Throws for bucket's own
   namespaces and clojure.*."
  [t]
  (let [ns-sym (ns-name (the-ns t))]
    (when (own-namespace? ns-sym)
      (throw (ex-info (str "trace!: can't trace " ns-sym
                           " (bucket's own namespaces and clojure.* are excluded)")
                      {:ns ns-sym})))
    (->> ns-sym
         interned-vars-of
         (filter traceable?))))

(defn- target->vars
  "The vars a target of `trace!` names: a var, or the traceable
   vars of a namespace (symbol or object)."
  [t]
  (cond
    (var? t) [t]
    (namespace-target? t) (traceable-vars-of t)
    :else (throw (ex-info (str "trace!: expected a var or a namespace, got " (pr-str t))
                          {:target t}))))

(defn- traced? [v]
  (contains? @tracing v))

(defn- trace-var!
  "Replace `v`'s function with a traced one, remembering the original."
  [v]
  (when-not (traceable? v)
    (throw (ex-info (str "trace!: " v " can't be traced"
                         " (only plain functions outside bucket's own namespaces and clojure.*)")
                    {:var v})))
  (let [original @v]
    (alter-var-root v (fn [f] (traced-fn v f)))
    (swap! tracing assoc v original)
    v))

(defn- untrace-var!
  "Put back `v`'s original function."
  [v]
  (alter-var-root v (constantly (get @tracing v)))
  (swap! tracing dissoc v)
  v)

(defn trace!
  "Funnel vars so their calls are recorded inside `fill`. Each target is
   a var (#'my.app/f) or a namespace (symbol or object) meaning all its
   functions. Functions keep their behaviour; outside `fill` they just call
   the original. Already-traced vars are left alone. Returns the vars
   newly traced.

   A var that can't be traced (a macro, a multimethod, a protocol method,
   not a function, or in bucket's own namespaces or clojure.*) throws when
   named directly and is skipped when part of a namespace."
  [& targets]
  (->> targets
       (mapcat target->vars)
       distinct
       (remove traced?)
       (mapv trace-var!)))

(defn- restorable-vars
  "The vars `untrace!` may restore for a target: the var itself, or every
   var of a namespace (only the traced ones are restored)."
  [target]
  (if (var? target)
    [target]
    (interned-vars-of target)))

(defn untrace!
  "Restore the original functions of `targets` (vars or namespaces), or of
   every traced var when called without arguments. Returns the vars
   restored."
  [& targets]
  (let [candidates (if (seq targets)
                     (mapcat restorable-vars targets)
                     (keys @tracing))]
    (->> candidates
         distinct
         (filter traced?)
         (mapv untrace-var!))))

(defn traced-vars
  "The vars currently traced."
  []
  (-> @tracing
      keys
      set))

;;; collecting

(def ^:private traced-keys
  #{:capture-stdout? :name :meta :record-fn :throw-if})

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
  "A Writer that records each printed line into `trace` at the current depth,
   as an :output entry of the traced call that printed it (nil outside one)."
  [trace]
  (let [buf (StringBuilder.)
        flush-line! (fn []
                      (let [line (str buf)]
                        (.setLength buf 0)
                        (record-output! trace entry/*depth* entry/*caller* line)))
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
   ((with-tracing vars (report x)) instead of
   (with-tracing vars (fn [] (report x)))) fails up front."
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
  "Validate fill's options: known keys, a :meta map, a boolean
   :capture-stdout?."
  [opts]
  (opts/check! "fill" traced-keys opts)
  (check-meta-map! opts)
  (step/check-booleans! "fill" [:capture-stdout?] opts)
  (when (contains? opts :throw-if) (step/check-throw-if! "fill" (:throw-if opts)))
  (record/check-record-fn! "fill" (:record-fn opts)))

(defn- call-capturing
  "Call `thunk` with *out* bound to writer `out`, when there is one."
  [thunk out]
  (if out
    (binding [*out* out] (thunk))
    (thunk)))

(defn fill
  "Fill a bucket by calling `f` with `args`: its value, or its error if an
   exception escapes it, with everything it printed and every call it made
   to a traced function (see `trace!`) as logs.

   ```clojure
   (fill legacy/checkout cart)                  ; => Bucket
   (fill {:name \"nightly\"} legacy/checkout cart)
   (fill (fn [] (load-cart) (legacy/checkout cart)))   ; a block of code
   (partial fill legacy/checkout)               ; a step: value -> Bucket
   ```

   Pass the function and its arguments, not the result of calling it: in
   (fill (legacy/checkout cart)) the call has already run, unrecorded, by
   the time fill sees it, so that throws.

   Each traced call is recorded as wrap records its calls (see
   bucket.wrap.recorder): --> / <-- entries, args:, printed lines and
   returning:, as data with secrets redacted, kept as the recording function
   keeps them (bucket.record). What is printed of them is up
   to the log function of spill and bucket.log/print (bucket.log/standard
   by default).

   `opts` (optional, first, so `args` can come last):
   - :capture-stdout? record printed output as log lines; false lets it through
                      (default true)
   - :throw-if        a predicate on an exception escaping f: truthy lets
                      it propagate, else it becomes the error (default:
                      none, every exception becomes the error); any? lets
                      all through
   - :record-fn       what is recorded of each argument list, printed line
                      and returned value (default (bucket.record/standard))
   - :name, :meta    for the resulting bucket"
  [& arguments]
  (let [[opts f args] (split-fill-args arguments)
        _ (check-callable! f)
        _ (check-traced-opts! opts)
        call (fn [] (apply f args))
        trace {:logs (atom []) :opts opts :record-fn (:record-fn opts) :seen (atom #{})}
        out (when (:capture-stdout? opts true) (capture-writer trace))
        [value failure] (binding [*trace* trace
                                  entry/*depth* 0]
                          ((step/attempt-fn (:throw-if opts))
                           (fn [] (call-capturing call out))))]
    (when out (.close ^java.io.Writer out))
    (let [poured (when (and (nil? failure) (type/bucket? value)) value)
          bucket-name (or (:name opts) (:name poured))]
      (type/make "fill"
                 (cond-> {:value (if poured (:value poured) value)
                          :logs (into @(:logs trace) (:logs poured))
                          :meta (merge (:meta poured) (:meta opts))
                          :errors (cond
                                    failure [(error-entry/caught failure)]
                                    poured (vec (:errors poured))
                                    :else [])}
                   bucket-name (assoc :name bucket-name))))))

(defn with-tracing
  "Funnel `targets` (vars or namespaces, see `trace!`), call `thunk`
   (a function of no arguments), then restore those that weren't traced
   before. Returns what thunk returns. Usually combined with `fill`:

   (with-tracing [#'total #'report]
     (fn [] (fill (fn [] (report [1 2 3])))))"
  [targets thunk]
  (check-thunk! "with-tracing" thunk)
  (let [added (apply trace! targets)]
    (try
      (thunk)
      (finally
        (apply untrace! added)))))
