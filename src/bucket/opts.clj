(ns bucket.opts
  "Validation of keyword options for public functions."
  (:require [bucket.types :refer [Predicate]]
            [clojure.string :as str]))

(defn- next-row
  "The next row of the Levenshtein table for `a` and `b`, from row `prev`."
  {:malli/schema [:=> [:cat [:vector :any] [:vector :any] [:vector :int] :int] [:vector :int]]}
  [a b prev i]
  (reduce (fn [row j]
            (let [insertion (inc (peek row))
                  deletion (inc (nth prev (inc j)))
                  substitution (+ (nth prev j) (if (= (nth a i) (nth b j)) 0 1))]
              (conj row (min insertion deletion substitution))))
          [(inc i)]
          (range (count b))))

(defn- distance
  "Levenshtein distance between two strings."
  {:malli/schema [:=> [:cat :string :string] :int]}
  [a b]
  (let [a (vec a)
        b (vec b)
        first-row (-> b
                      count
                      inc
                      range
                      vec)]
    (->> (range (count a))
         (reduce (fn [prev i] (next-row a b prev i)) first-row)
         peek)))

(defn- likely-typo?
  "Is distance `d` small enough for a typo of `kname`: at most 2, or a third of a long name?"
  {:malli/schema [:=> [:cat :string :int] :boolean]}
  [kname d]
  (<= d (max 2 (quot (count kname) 3))))

(defn- suggestion
  "The allowed key closest to unknown key `k`, when close enough."
  {:malli/schema [:=> [:cat :any [:set :keyword]] [:maybe :keyword]]}
  [k allowed]
  (let [kname (if (keyword? k) (name k) (str k))
        [best d] (->> allowed
                      (map (fn [a] [a (distance kname (name a))]))
                      (sort-by second)
                      first)]
    (when (and best (likely-typo? kname d))
      best)))

(defn- hint
  "\":nmae -> did you mean :name?\" when an allowed key is close to `k`."
  {:malli/schema [:=> [:cat [:set :keyword] :any] [:maybe :string]]}
  [allowed k]
  (when-let [s (suggestion k allowed)]
    (str (pr-str k) " -> did you mean " (pr-str s) "?")))

(defn- join-keys
  {:malli/schema [:=> [:cat seqable?] :string]}
  [ks]
  (->> ks
       (map pr-str)
       (str/join ", ")))

(defn- unknown-options-message
  {:malli/schema [:=> [:cat :string [:sequential :any] [:set :keyword]] :string]}
  [fn-name unknown allowed]
  (let [hints (keep (fn [k] (hint allowed k)) unknown)]
    (str fn-name ": unknown option" (when (next unknown) "s") " " (join-keys unknown)
         (when (seq hints) (str " (" (str/join "; " hints) ")"))
         ". Allowed: " (join-keys (sort allowed)))))

(defn check!
  "Throw ex-info when `opts` contains keys outside `allowed`.

   The message names the function, the unknown keys, a likely intended key
   (\"did you mean :name?\") and the allowed keys. Returns `opts`."
  {:malli/schema [:=> [:cat :string coll? [:maybe :map]] [:maybe :map]]}
  [fn-name allowed opts]
  (let [allowed (set allowed)
        unknown (remove allowed (keys opts))]
    (when (seq unknown)
      (throw (ex-info (unknown-options-message fn-name unknown allowed)
                      {:fn fn-name
                       :unknown (vec unknown)
                       :allowed allowed})))
    opts))

(defn type-name
  "Class name of `x` for error messages (\"nil\" for nil)."
  {:malli/schema [:=> [:cat :any] :string]}
  [x]
  (if (nil? x)
    "nil"
    (-> x
        class
        .getName)))

(defn shown-value
  "`x` as an error message shows it: nil, a keyword, symbol, number or
   boolean as written; anything else by its class, so no secret is printed."
  {:malli/schema [:=> [:cat :any] :string]}
  [x]
  (if (or (nil? x) (keyword? x) (symbol? x) (number? x) (boolean? x))
    (pr-str x)
    (type-name x)))

(defn shown-values
  "A vector of values as an error message shows it: each by `shown-value`."
  {:malli/schema [:=> [:cat :any] :string]}
  [x]
  (if (vector? x)
    (str "[" (str/join " " (map shown-value x)) "]")
    (shown-value x)))

(defn check-fn!
  "Throw ex-info unless `f`, given as `option`, is a function or a var (not
   a keyword: one called on the wrong thing gives nil). `what` is what it
   is called with, for the message. Returns `f`."
  {:malli/schema [:=> [:cat :string [:or :keyword :string] :string :any] :any]}
  [fn-name option what f]
  (when-not (or (fn? f) (var? f))
    (throw (ex-info (str fn-name ": " option " must be a function of " what ", got " (shown-value f))
                    {:fn fn-name :option option :value f})))
  f)

(defn check-booleans!
  "Throw ex-info unless each of the options `ks` that `opts` holds is true or false."
  {:malli/schema [:=> [:cat :string [:sequential :keyword] [:maybe :map]] :nil]}
  [fn-name ks opts]
  (doseq [k ks
          :when (and (contains? opts k) (not (boolean? (get opts k))))]
    (throw (ex-info (str fn-name ": " k " must be true or false, got " (shown-value (get opts k)))
                    {:fn fn-name :option k :value (shown-value (get opts k))}))))

(defn check-choice!
  "Throw ex-info unless `v` is one of `choices` or satisfies `also-ok?`, whose
   accepted forms are described by `also-desc` (e.g. \"a function\")."
  {:malli/schema [:function
                 [:=> [:cat :string :keyword coll? :any] :any]
                 [:=> [:cat :string :keyword coll? :any Predicate [:maybe :string]] :any]]}
  ([fn-name opt choices v]
   (check-choice! fn-name opt choices v (constantly false) nil))
  ([fn-name opt choices v also-ok? also-desc]
   (when-not (or (contains? (set choices) v) (also-ok? v))
     (throw (ex-info (str fn-name ": invalid " (pr-str opt) " " (shown-value v)
                          ". Expected one of " (join-keys choices)
                          (when also-desc (str ", or " also-desc)))
                     {:fn fn-name :option opt :value (shown-value v) :choices (vec choices)})))
    v))

(defn lone-map?
  "Are `args` a single options map: (f x {:a 1})?"
  {:malli/schema [:=> [:cat [:maybe [:sequential :any]]] :boolean]}
  [args]
  (and (= 1 (count args))
       (map? (first args))))

(defn- shown-arg
  "An argument in the unpaired-options message: keywords as they are, else <value>, so no secret is printed."
  {:malli/schema [:=> [:cat :any] :string]}
  [arg]
  (if (keyword? arg)
    (pr-str arg)
    "<value>"))

(defn- unpaired-options-message
  "The error message for keyword arguments that don't come in pairs."
  {:malli/schema [:=> [:cat :string [:sequential :any] [:maybe :string]] :string]}
  [fn-name args hint]
  (str fn-name ": options must come in key/value pairs, got "
       (count args) " argument" (when (not= 1 (count args)) "s") ": "
       (->> args
            (map shown-arg)
            (str/join " "))
       ". Is a key or a value missing?"
       (when hint (str " " hint))))

(defn keyword-args
  "The keyword arguments `args` of public function `fn-name` as a map: key/value
   pairs, or a single options map. Throws a clear ex-info when they don't
   pair up, instead of Clojure's \"Don't know how to create ISeq\". `hint`,
   when given, is appended to that message. Pairs followed by a map (which
   Clojure 1.11 allows) are rejected: in (grab :value :meta {:a 1}) that would
   read {:a 1} as options.

   (defn spill [bucket & args]
     (let [{:keys [out]} (opts/keyword-args \"spill\" args)] ...))"
  {:malli/schema [:function
                 [:=> [:cat :string [:maybe [:sequential :any]]] :map]
                 [:=> [:cat :string [:maybe [:sequential :any]] [:maybe :string]] :map]]}
  ([fn-name args]
   (keyword-args fn-name args nil))
  ([fn-name args hint]
   (cond
     (even? (count args)) (apply hash-map args)
     (lone-map? args) (first args)
     :else (throw (ex-info (unpaired-options-message fn-name args hint)
                           {:fn fn-name :arg-count (count args)})))))
