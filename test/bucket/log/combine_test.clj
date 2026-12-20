(ns bucket.log.combine-test
  (:require [bucket.log.combine :as combine]
            [clojure.test :refer [deftest is testing]]))

(def ^:private a {:depth 0 :level :info :value "a" :time 3})
(def ^:private b {:depth 0 :level :info :value "b" :time 1})
(def ^:private c {:depth 0 :level :info :value "c" :time 2})

(deftest combine
  (testing "every vector's entries, in order"
    (is (= [a b c] (combine/combine [a] [b c]))))
  (testing "shared history once, whichever vector holds more of it"
    (is (= [a b c] (combine/combine [a b] [a b c])))
    (is (= [a b c] (combine/combine [a b c] [a b]))))
  (testing "no vectors, no entries"
    (is (= [] (combine/combine)))))

(deftest chronological
  (is (= [b c a] (combine/chronological [a] [b c]))))
