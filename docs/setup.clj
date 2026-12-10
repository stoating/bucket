;; The code the docs build on, loaded by docs/check.clj before any page runs.
;; Two small shops selling the same fruit:
;; - legacy.shop is existing code: plain functions that print as they go and
;;   throw when something is wrong. It knows nothing about buckets.
;; - shop is code written for bucket: every step takes a plain value and
;;   returns a bucket, logging what it did.

(ns legacy.shop
  "An existing codebase: plain functions that print and throw."
  (:require [clojure.string :as str]))

(def catalog {"apple" 0.50 "pear" 0.75 "plum" 1.25})

(defn parse-line
  "\"apple:4\" -> {:sku \"apple\" :qty 4}. Throws on a bad quantity."
  [line]
  (let [[sku qty] (str/split line #":")]
    (when-not (and qty (re-matches #"\d+" qty))
      (throw (ex-info (str "bad quantity in " (pr-str line)) {:line line})))
    {:sku sku :qty (parse-long qty)}))

(defn unit-price
  "The price of one `sku`. Throws for an unknown sku."
  [sku]
  (or (catalog sku)
      (throw (ex-info (str "no price for " sku) {:sku sku}))))

(defn line-total
  "The total of one parsed line, printing what it prices."
  [{:keys [sku qty]}]
  (println "pricing" qty "x" sku)
  (* qty (unit-price sku)))

(defn order-total
  "The total of order `lines` like [\"apple:4\" \"pear:2\"]."
  [lines]
  (->> lines
       (mapv parse-line)
       (mapv line-total)
       (reduce +)))

(ns shop
  "Code written for bucket: each step takes a plain value and returns a bucket."
  (:require [bucket :as b]
            [bucket.log :as log]
            [clojure.string :as str]))

(def catalog {"apple" 0.50 "pear" 0.75 "plum" 1.25})

(defn parse-line
  "Step: \"apple:4\" -> a bucket holding {:sku \"apple\" :qty 4}."
  [line]
  (let [[sku qty] (str/split line #":")]
    (if (and qty (re-matches #"\d+" qty))
      (-> (b/grab {:sku sku :qty (parse-long qty)})
          (log/info (str "parsed " line)))
      (b/grab nil :errors [(str "bad quantity in " (pr-str line))]))))

(defn price
  "Step: add the :total of a parsed line."
  [{:keys [sku qty] :as item}]
  (if-let [unit (catalog sku)]
    (-> (b/grab (assoc item :total (* unit qty)))
        (log/info (str "priced " qty " x " sku)))
    (b/grab nil :errors [(str "no price for " sku)])))

(def checkout
  "Step: parse a line, then price it."
  (b/brigade parse-line price))

(defn add-shipping
  "A plain function (no bucket): add shipping to a priced line."
  [item]
  (update item :total + 4.99))
