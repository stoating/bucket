(ns bucket.wrap.trace
  "Tracing existing code without changing it: trace! replaces a var's
   function with one that records its calls, but only while `fill` runs;
   elsewhere it calls the original. The public docs are bucket/trace!,
   bucket/fill and docs/trace.md. It works by replacing the var's function,
   so only calls through the var are seen, and tracing is global."
  (:require [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.core.step :as step]
            [bucket.log.entry :as entry]
            [bucket.wrap.recorder :as recorder]
            [clojure.string :as str]))

;;; the trace being collected

(def ^:dynamic *trace*
  "While `fill` runs: {:logs (atom), :opts, :record-fn, :seen (atom of throwables recorded)}."
  nil)

(defn- record!
  "Append a log entry (bucket.log.entry/append `options`) to the trace."
  [{:keys [logs]} options]
  (when options
    (swap! logs entry/append options)))

(defn- record-value!
  "Record the raw args: or printed entry `raw` through the trace's recording function."
  [trace raw]
  (record! trace (recorder/or-unloggable raw (fn [] (recorder/recorded (:record-fn trace) raw)))))

(defn- return-entry
  "The returning: entry of the call laid out in `place`, as wrap makes it."
  [trace place fname view value]
  (let [raw (recorder/return-raw place fname value)]
    (recorder/or-unloggable raw (fn [] (recorder/return-data (:record-fn trace) view raw value)))))

(defn- first-sighting!
  "True the first time the trace sees `t`, so an exception is reported once, where it was thrown."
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

(defn- record-throw!
  "Record what `t` is (in the body, where it was thrown) and the <-- entry."
  [trace place fname t]
  (when (first-sighting! trace t)
    (record! trace {:level :error :depth (:body-depth place) :value (str "threw " (throw-text t))}))
  (record! trace (assoc (recorder/exit-entry place fname (throw-text t)) :threw? true)))

(defn- earlier-part
  "The start of `ret`'s `k` (:logs or :errors) a bucket among `args` already held."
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
  "A traced call returned bucket `ret`: the call's lines recorded in its logs,
   after what the args already held, so they stay in order once it is poured on."
  [trace {:keys [body-depth caller caller-returns entered-at] :as place} fname view args ret]
  (let [logs (vec (:logs ret))
        earlier (earlier-part :logs args ret)
        new-errors (drop (count (earlier-part :errors args ret)) (:errors ret))
        traced (take-trace! trace (if caller entered-at 0))
        closing (if (seq new-errors)
                  (do (recorder/hand-up! caller-returns nil)
                      [(recorder/exit-entry place fname (error-entry/describe-all new-errors))])
                  (let [returning (return-entry trace place fname view (:value ret))]
                    (recorder/hand-up! caller-returns (:value ret))
                    [returning (recorder/exit-entry place fname)]))]
    (assoc ret :logs (reduce (fn [sink options] (if options (entry/append sink options) sink))
                             (-> earlier
                                 (into traced)
                                 (into (at-least-depth body-depth (subvec logs (count earlier)))))
                             closing))))

(defn- traced-call
  "Run (apply f args), recording the call in `trace` as wrap does (see
   bucket.wrap.recorder). Exceptions are rethrown unchanged."
  [trace fname view f args]
  (let [{:keys [body-depth caller-returns] :as place} (assoc (recorder/layout [])
                                                             :entered-at (count @(:logs trace)))]
    (record! trace (recorder/enter-entry place fname))
    (record-value! trace (recorder/raw-entry :args body-depth fname (vec args)))
    (let [ret (try
                (recorder/inside place fname (fn [] (apply f args)))
                (catch Throwable t
                  (record-throw! trace place fname t)
                  (recorder/hand-up! caller-returns nil)
                  (throw t)))]
      (if (type/bucket? ret)
        (bucket-returned trace place fname view args ret)
        (do (record! trace (return-entry trace place fname view ret))
            (recorder/hand-up! caller-returns ret)
            (record! trace (recorder/exit-entry place fname))
            ret)))))

;;; tracing vars

(defonce ^:private tracing (atom {}))

(def ^:private tracer-namespaces
  "bucket's and monad's namespaces: the code that runs while recording, which must not be traced."
  (into #{'bucket 'monad}
        (comp (map ns-name)
              (filter (fn [ns-sym] (re-matches #"(bucket|monad)\..*" (str ns-sym)))))
        (all-ns)))

(defn- own-namespace?
  "Namespaces that must not be traced: the tracer's own and clojure.*."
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
  "The function a traced var holds, named after the var so <-- lines show its name."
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
  "The traceable vars of namespace `t`; throws for the tracer's own namespaces."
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
  "The vars a target of `trace!` names: a var, or a namespace's traceable vars."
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
  "bucket/trace!: funnel `targets` (vars or namespaces) so `fill` records their calls."
  [& targets]
  (->> targets
       (mapcat target->vars)
       distinct
       (remove traced?)
       (mapv trace-var!)))

(defn- restorable-vars
  "The vars `untrace!` may restore for a target: the var, or every var of a namespace."
  [target]
  (if (var? target)
    [target]
    (interned-vars-of target)))

(defn untrace!
  "Undo `trace!` for `targets`, or for every traced var: bucket/untrace!."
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
  "The text of a Writer.write call: a char code, a string or a char array, maybe a slice."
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
  "A Writer recording each printed line as an :output entry of the traced call printing it."
  [trace]
  (let [buf (StringBuilder.)
        flush-line! (fn []
                      (let [line (str buf)]
                        (.setLength buf 0)
                        (record-value! trace (recorder/raw-entry :output entry/*depth* entry/*caller* line))))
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
  "Throw unless `thunk` is a function: (with-tracing vars (report x)) fails up front."
  [op thunk]
  (when-not (fn? thunk)
    (throw (ex-info (str op ": expected a function of no arguments, e.g. (" op
                         " (fn [] ...)), got " (type/type-name thunk))
                    {:thunk thunk}))))

(defn- callable?
  "A function, or a var holding one; not any IFn, so a map passed by mistake isn't called."
  [f]
  (or (fn? f) (var? f)))

(defn- check-callable!
  "Throw unless `f` is callable: (fill (report x)) fails up front rather than run unrecorded."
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
  "fill's arguments as [opts f args]."
  [[first-arg & more :as arguments]]
  (if (options-first? first-arg)
    [(or first-arg {}) (first more) (rest more)]
    [{} first-arg (rest arguments)]))

(defn- check-meta-map!
  "Throw unless fill's :meta is a map (it is the new bucket's meta, not a strategy)."
  [op meta]
  (when-not (map? meta)
    (throw (ex-info (str op ": :meta must be a map, the meta of the new bucket, got "
                         (type/type-name meta))
                    {:option :meta}))))

(defn- check-traced-opts!
  "Throw unless fill's options are valid."
  [opts]
  (step/check-options! "fill" traced-keys opts {:meta check-meta-map!}))

(defn- call-capturing
  "Call `thunk` with *out* bound to writer `out`, when there is one."
  [thunk out]
  (if out
    (binding [*out* out] (thunk))
    (thunk)))

(defn fill
  "bucket/fill: call `f` with `args`, recording its traced calls."
  [& arguments]
  (let [[opts f args] (split-fill-args arguments)
        _ (check-callable! f)
        _ (check-traced-opts! opts)
        call (fn [] (apply f args))
        trace {:logs (atom []) :opts opts :record-fn (:record-fn opts) :seen (atom #{})}
        out (when (:capture-stdout? opts true) (capture-writer trace))
        [value failure] (binding [*trace* trace
                                  entry/*depth* 0]
                          ((type/attempt-fn (:throw-if opts))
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
  "`trace!` `targets` while calling `thunk`, then undo it: bucket/with-tracing."
  [targets thunk]
  (check-thunk! "with-tracing" thunk)
  (let [added (apply trace! targets)]
    (try
      (thunk)
      (finally
        (apply untrace! added)))))
