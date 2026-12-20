(ns bucket.log.limit.kept-test
  "Helpers in bucket.log.limit.kept."
  (:require [bucket.log.limit.kept :as kept]
            [clojure.test :refer [deftest is]]))

(defrecord Pair [a b])

(deftest keep-meta
  (is (= {:a 1} (meta (@#'kept/keep-meta (with-meta [1] {:a 1}) [2]))))
  (is (= 'x (@#'kept/keep-meta (with-meta [1] {:a 1}) 'x)) "a symbol keeps none it didn't have")
  (is (= 3 (@#'kept/keep-meta [1] 3)) "a value that takes no metadata as it is"))

(deftest kept-seq
  (let [sub identity
        xs (map inc (range 100))]
    (is (= 1 (first xs)) "realizes one chunk of 32")
    (is (= 33 (count (@#'kept/kept-seq xs sub {:realize :never}))) "the realized part, then <unrealized>")
    (is (= 3 (count (@#'kept/kept-seq (map inc (range 100)) sub {:realize :shown :max-items 2}))))
    (is (= 100 (count (@#'kept/kept-seq (doall (map inc (range 100))) sub {:realize :all}))))))

(deftest kept-copy
  (let [copy (fn [x] (@#'kept/kept-copy x {:realize :never}))]
    (is (= {:a [1 2] :b #{3}} (copy {:a [1 2] :b #{3}})))
    (is (= (first {:a 1}) (copy (first {:a 1}))) "a map entry stays one")
    (is (instance? Pair (copy (->Pair 1 2))))
    (is (sorted? (copy (sorted-map :b 1 :a 2))) "collections keep their kind")
    (is (= {:x 1} (meta (copy (with-meta [1] {:x 1})))) "and their metadata")))
