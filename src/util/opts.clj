(ns util.opts
  "Validation of keyword options for public functions."
  (:require [clojure.string :as str]))

(defn- distance
  "Levenshtein distance between two strings."
  [a b]
  (let [a (vec a) b (vec b)]
    (peek
     (reduce (fn [prev i]
               (reduce (fn [row j]
                         (conj row (min (inc (peek row))
                                        (inc (nth prev (inc j)))
                                        (+ (nth prev j) (if (= (nth a i) (nth b j)) 0 1)))))
                       [(inc i)]
                       (range (count b))))
             (-> b count inc range vec)
             (range (count a))))))

(defn- suggestion
  [k allowed]
  (let [kname (if (keyword? k) (name k) (str k))
        [best d] (->> allowed
                      (map (fn [a] [a (distance kname (name a))]))
                      (sort-by second)
                      first)]
    (when (and best (<= d (max 2 (quot (count kname) 3))))
      best)))

(defn check!
  "Throw ex-info when `opts` contains keys outside `allowed`.

   The message names the function, the unknown keys, a likely intended key
   (\"did you mean :name?\") and the allowed keys. Returns `opts`."
  [fn-name allowed opts]
  (let [allowed (set allowed)
        unknown (remove allowed (keys opts))]
    (when (seq unknown)
      (let [hints (keep (fn [k] (when-let [s (suggestion k allowed)]
                                  (str (pr-str k) " -> did you mean " (pr-str s) "?")))
                        unknown)]
        (throw (ex-info (str fn-name ": unknown option" (when (next unknown) "s") " "
                             (->> unknown (map pr-str) (str/join ", "))
                             (when (seq hints) (str " (" (str/join "; " hints) ")"))
                             ". Allowed: " (->> allowed sort (map pr-str) (str/join ", ")))
                        {:fn fn-name
                         :unknown (vec unknown)
                         :allowed allowed}))))
    opts))

(defn check-choice!
  "Throw ex-info unless `v` is one of `choices` or satisfies `also-ok?`, whose
   accepted forms are described by `also-desc` (e.g. \"a function\")."
  ([fn-name opt choices v]
   (check-choice! fn-name opt choices v (constantly false) nil))
  ([fn-name opt choices v also-ok? also-desc]
   (when-not (or (contains? (set choices) v) (also-ok? v))
     (throw (ex-info (str fn-name ": invalid " (pr-str opt) " " (pr-str v)
                          ". Expected one of " (->> choices (map pr-str) (str/join ", "))
                          (when also-desc (str ", or " also-desc)))
                     {:fn fn-name :option opt :value v :choices (vec choices)})))
    v))
