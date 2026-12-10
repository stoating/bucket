(ns util.opts
  "Validation of keyword options for public functions."
  (:require [clojure.string :as str]))

(defn- next-row
  "The next row of the Levenshtein table: from row `prev` (distances from the
   first i characters of `a` to each prefix of `b`) to the distances from the
   first i+1 characters."
  [a b prev i]
  (reduce (fn [row j]
            (let [insertion (inc (peek row))
                  deletion (inc (nth prev (inc j)))
                  substitution (+ (nth prev j) (if (= (nth a i) (nth b j)) 0 1))]
              (conj row (min insertion deletion substitution))))
          [(inc i)]
          (range (count b))))

(defn- distance
  "Levenshtein distance between two strings: the fewest single-character
   insertions, deletions and substitutions turning one into the other."
  [a b]
  (let [a (vec a)
        b (vec b)
        first-row (-> b count inc range vec)]
    (->> (range (count a))
         (reduce (fn [prev i] (next-row a b prev i)) first-row)
         peek)))

(defn- likely-typo?
  "Is a name `kname` within edit distance `d` of another plausibly a typo of
   it? At most 2 edits, or a third of the name's length for long names."
  [kname d]
  (<= d (max 2 (quot (count kname) 3))))

(defn- suggestion
  "The allowed key closest to unknown key `k`, when it is close enough to be
   what was meant."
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
  [allowed k]
  (when-let [s (suggestion k allowed)]
    (str (pr-str k) " -> did you mean " (pr-str s) "?")))

(defn- join-keys [ks]
  (->> ks (map pr-str) (str/join ", ")))

(defn- unknown-options-message [fn-name unknown allowed]
  (let [hints (keep (fn [k] (hint allowed k)) unknown)]
    (str fn-name ": unknown option" (when (next unknown) "s") " " (join-keys unknown)
         (when (seq hints) (str " (" (str/join "; " hints) ")"))
         ". Allowed: " (join-keys (sort allowed)))))

(defn check!
  "Throw ex-info when `opts` contains keys outside `allowed`.

   The message names the function, the unknown keys, a likely intended key
   (\"did you mean :name?\") and the allowed keys. Returns `opts`."
  [fn-name allowed opts]
  (let [allowed (set allowed)
        unknown (remove allowed (keys opts))]
    (when (seq unknown)
      (throw (ex-info (unknown-options-message fn-name unknown allowed)
                      {:fn fn-name
                       :unknown (vec unknown)
                       :allowed allowed})))
    opts))

(defn check-choice!
  "Throw ex-info unless `v` is one of `choices` or satisfies `also-ok?`, whose
   accepted forms are described by `also-desc` (e.g. \"a function\")."
  ([fn-name opt choices v]
   (check-choice! fn-name opt choices v (constantly false) nil))
  ([fn-name opt choices v also-ok? also-desc]
   (when-not (or (contains? (set choices) v) (also-ok? v))
     (throw (ex-info (str fn-name ": invalid " (pr-str opt) " " (pr-str v)
                          ". Expected one of " (join-keys choices)
                          (when also-desc (str ", or " also-desc)))
                     {:fn fn-name :option opt :value v :choices (vec choices)})))
    v))
