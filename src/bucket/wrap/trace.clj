(ns bucket.wrap.trace
  "Tracing vars without changing what they do: the vars a target of trace!
   names, and swapping a var's function for one that records its calls
   while `fill` runs (bucket.wrap.collect/traced-call) and calls the
   original elsewhere. Only calls through the var are seen, and tracing is
   global. The public docs are bucket/trace! and docs/trace-vars.md."
  (:require [bucket.types :refer [AnyFn Namespace TraceTarget Var]]
            [bucket.opts :as opts]
            [bucket.wrap.collect :as collect]
            [bucket.wrap.returning :as returning]
            [clojure.string :as str]))

(def ^:private tracer-namespaces
  "bucket's and monad's namespaces: the code that runs while recording, which must not be traced."
  (into #{'bucket 'monad}
        (comp (map ns-name)
              (filter (fn [ns-sym] (re-matches #"(bucket|monad)\..*" (str ns-sym)))))
        (all-ns)))

(defn- own-namespace?
  "Namespaces that must not be traced: the tracer's own and clojure.*."
  {:malli/schema [:=> [:cat :symbol] :boolean]}
  [ns-sym]
  (or (contains? tracer-namespaces ns-sym)
      (str/starts-with? (str ns-sym) "clojure.")))

(defn- traceable?
  {:malli/schema [:=> [:cat :any] :boolean]}
  [v]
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

(defn- namespace-target?
  {:malli/schema [:=> [:cat :any] :boolean]}
  [t]
  (or (symbol? t) (instance? clojure.lang.Namespace t)))

(defn- interned-vars-of
  "Every var interned in namespace `t` (a symbol or a namespace)."
  {:malli/schema [:=> [:cat [:or :symbol Namespace]] [:sequential Var]]}
  [t]
  (-> t
      the-ns
      ns-interns
      vals))

(defn- traceable-vars-of
  "The traceable vars of namespace `t`; throws for the tracer's own namespaces."
  {:malli/schema [:=> [:cat [:or :symbol Namespace]] [:sequential Var]]}
  [t]
  (let [ns-sym (ns-name (the-ns t))]
    (when (own-namespace? ns-sym)
      (throw (ex-info (str "trace!: can't trace " ns-sym
                           " (bucket's own namespaces and clojure.* are excluded)")
                      {:ns ns-sym})))
    (->> ns-sym
         interned-vars-of
         (filter traceable?))))

(defn target->vars
  "The vars a target of `trace!` names: a var, or a namespace's traceable vars."
  {:malli/schema [:=> [:cat TraceTarget] [:sequential Var]]}
  [t]
  (cond
    (var? t) [t]
    (namespace-target? t) (traceable-vars-of t)
    :else (throw (ex-info (str "trace!: expected a var or a namespace, got " (opts/shown-value t))
                          {:target (opts/shown-value t)}))))

(defn restorable-vars
  "The vars `untrace!` may restore for a target: the var, or every var of a namespace."
  {:malli/schema [:=> [:cat TraceTarget] [:sequential Var]]}
  [target]
  (if (var? target)
    [target]
    (interned-vars-of target)))

(defonce ^:private tracing (atom {}))

(defn- var-name
  {:malli/schema [:=> [:cat Var] :string]}
  [v]
  (let [{:keys [ns name]} (meta v)]
    (str (ns-name ns) "/" name)))

(defn- traced-fn
  "The function a traced var holds, named after the var so <-- lines show its name."
  {:malli/schema [:=> [:cat Var AnyFn] AnyFn]}
  [v f]
  (let [fname (var-name v)]
    (with-meta
      (fn [& args]
        (if-let [trace collect/*trace*]
          (collect/traced-call trace fname (returning/show-return-of v) f args)
          (apply f args)))
      {:name fname})))

(defn traced?
  "Is var `v` traced?"
  {:malli/schema [:=> [:cat Var] :boolean]}
  [v]
  (contains? @tracing v))

(defn trace-var!
  "Replace `v`'s function with a traced one, remembering the original."
  {:malli/schema [:=> [:cat Var] Var]}
  [v]
  (when-not (traceable? v)
    (throw (ex-info (str "trace!: " v " can't be traced"
                         " (only plain functions outside bucket's own namespaces and clojure.*)")
                    {:var v})))
  (let [original @v]
    (alter-var-root v (fn [f] (traced-fn v f)))
    (swap! tracing assoc v original)
    v))

(defn untrace-var!
  "Put back `v`'s original function."
  {:malli/schema [:=> [:cat Var] Var]}
  [v]
  (alter-var-root v (constantly (get @tracing v)))
  (swap! tracing dissoc v)
  v)

(defn traced-vars
  "The vars currently traced."
  {:malli/schema [:=> [:cat] [:set Var]]}
  []
  (-> @tracing
      keys
      set))
