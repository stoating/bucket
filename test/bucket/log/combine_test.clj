(ns bucket.log.combine-test
  "Tests of bucket.log.combine, the :logs-fn strategies, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket.log.combine :as combine]
            [clojure.test :refer [deftest is testing]]))

(def ^:private a {:depth 0 :level :info :value "a" :time 3})
(def ^:private b {:depth 0 :level :info :value "b" :time 1})
(def ^:private c {:depth 0 :level :info :value "c" :time 2})

(deftest shared-length
  (let [shared-length @#'combine/shared-length]
    (testing "standard: how many entries two vectors share at the start"
      (is (= 1 (shared-length [a b] [a c])))
      (is (= 2 (shared-length [a b] [a b c]))))
    (testing "edge: none, or an empty vector"
      (is (= 0 (shared-length [b a] [a b])))
      (is (= 0 (shared-length [] [a]))))))

(deftest append
  (let [append @#'combine/append
        start {:combined [] :earlier []}]
    (testing "standard: new entries appended, the vector remembered"
      (is (= {:combined [a b] :earlier [[a] [b]]} (-> start (append [a]) (append [b])))))
    (testing "standard: the longest prefix shared with an earlier vector is skipped"
      (is (= [a b c] (:combined (-> start (append [a b]) (append [a b c])))))
      (is (= [a b c] (:combined (-> start (append [a b c]) (append [a b])))))
      (is (= [a b c] (:combined (-> start (append [a b]) (append [a c]))))))
    (testing "edge: the same entries in another order are not shared history"
      (is (= [a b b a] (:combined (-> start (append [a b]) (append [b a]))))))))

(deftest combine
  (testing "standard: every vector's entries, in order"
    (is (= [a b c] (combine/combine [a] [b c]))))
  (testing "standard: shared history once, whichever vector holds more of it"
    (is (= [a b c] (combine/combine [a b] [a b c])))
    (is (= [a b c] (combine/combine [a b c] [a b]))))
  (testing "standard: buckets from one parent: its history once, then each branch"
    (is (= [a b c] (combine/combine [a b] [a c]))))
  (testing "edge: no vectors, no entries"
    (is (= [] (combine/combine))))
  (testing "edge: a vector that is a prefix of what came before adds nothing"
    (is (= [a b] (combine/combine [a b] [a]))))
  (testing "edge: an equal entry that isn't part of a shared prefix is kept twice"
    (is (= [a b b] (combine/combine [a b] [b]))))
  (testing "edge: the history shared with any earlier vector, not only the one before"
    (is (= [c a b] (combine/combine [c] [a b] [a] [a b])))))

(deftest chronological
  (testing "standard: combined, then sorted by :time"
    (is (= [b c a] (combine/chronological [a] [b c]))))
  (testing "edge: the sort is stable: entries at the same time keep their order"
    (let [x (assoc a :time 1 :value "x")
          y (assoc a :time 1 :value "y")]
      (is (= [x y] (combine/chronological [x] [y])))
      (is (= [y x] (combine/chronological [y] [x]))))))
