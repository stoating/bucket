(ns bucket.log.limit.kept-test
  "Tests of bucket.log.limit.kept, the copy of a value a log entry keeps,
   one deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.log.limit.kept :as kept]
            [clojure.test :refer [deftest is testing]]))

(defrecord Pair [a b])

(deftest keep-meta
  (testing "standard: the copy gets the original's metadata"
    (is (= {:a 1} (meta (@#'kept/keep-meta (with-meta [1] {:a 1}) [2])))))
  (testing "edge: a value that takes no metadata is returned as it is"
    (is (= 3 (@#'kept/keep-meta [1] 3)))
    (is (= 'x (@#'kept/keep-meta (with-meta [1] {:a 1}) 'x)))))

(deftest kept-seq
  (let [sub identity]
    (testing "standard: :never keeps the realized part, then <unrealized>"
      (let [xs (map inc (range 100))]
        (is (= 1 (first xs)) "realizes one chunk of 32")
        (is (= 33 (count (@#'kept/kept-seq xs sub {:realize :never}))))))
    (testing "standard: :shown realizes up to :max-items, :all everything"
      (is (= 3 (count (@#'kept/kept-seq (map inc (range 100)) sub {:realize :shown :max-items 2}))))
      (is (= 100 (count (@#'kept/kept-seq (map inc (range 100)) sub {:realize :all})))))
    (testing "edge: no :realize is :never"
      (is (= "<lazy, unrealized>" (pr-str (@#'kept/kept-seq (map inc [1]) sub {})))))))

(deftest kept-copy
  (let [copy (fn [x] (kept/kept-copy x {:realize :never}))]
    (testing "standard: collections copied whole"
      (is (= {:a [1 2] :b #{3}} (copy {:a [1 2] :b #{3}}))))
    (testing "edge: a map entry stays one, a record keeps its type"
      (is (map-entry? (copy (first {:a 1}))))
      (is (instance? Pair (copy (->Pair 1 2)))))
    (testing "edge: collections keep their kind and their metadata"
      (is (sorted? (copy (sorted-map :b 1 :a 2))))
      (is (= {:x 1} (meta (copy (with-meta [1] {:x 1}))))))
    (testing "edge: a lazy seq inside a collection is kept unrealized"
      (is (= "[<lazy, unrealized>]" (pr-str (copy [(map inc [1])])))))))
