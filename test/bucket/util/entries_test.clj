(ns bucket.util.entries-test
  "Tests of bucket.util.entries, functions of a vector of log or error
   entries, one deftest per function: the standard calls first, then the
   edge cases."
  (:require [bucket.util.entries :as entries]
            [clojure.test :refer [deftest is testing]]))

(deftest of
  (testing "standard: a bucket's entries of either kind"
    (is (= [1] (entries/of :logs {:logs [1] :errors [2]})))
    (is (= [2] (entries/of :errors {:logs [1] :errors [2]}))))
  (testing "standard: a vector is the entries"
    (is (= [1] (entries/of :logs [1]))))
  (testing "edge: nil, and a map without the key"
    (is (nil? (entries/of :errors nil)))
    (is (nil? (entries/of :logs {})))))

(deftest with
  (testing "standard: a bucket's entries replaced"
    (is (= {:logs [{:a 1}] :errors []} (entries/with :logs {:logs [] :errors []} [{:a 1}]))))
  (testing "standard: else the entries themselves"
    (is (= [{:a 1}] (entries/with :errors [] [{:a 1}]))))
  (testing "edge: a nil sink gives the entries"
    (is (= [{:a 1}] (entries/with :logs nil [{:a 1}])))))

(deftest pipeline
  (testing "standard: the parts run left to right"
    (is (= [3] ((entries/pipeline (fn [xs] (map inc xs)) (fn [xs] (filter odd? xs))) [1 2]))))
  (testing "edge: no parts gives the entries as a vector"
    (is (= [1 2] ((entries/pipeline) '(1 2))))
    (is (vector? ((entries/pipeline) '(1 2))))))

(deftest each
  (testing "standard: f changes each entry"
    (is (= [{:v 2}] ((entries/each (fn [entry] (update entry :v inc))) [{:v 1}]))))
  (testing "standard: nil drops the entry"
    (is (= [2 4] ((entries/each (fn [x] (when (even? x) x))) [1 2 3 4]))))
  (testing "edge: no entries"
    (is (= [] ((entries/each identity) [])))))

(deftest without
  (testing "standard: drops the entries of the kinds left out"
    (is (= [{:kind :b}] ((entries/without "t/without" [:a :b] [:a]) [{:kind :a} {:kind :b}]))))
  (testing "standard: an unknown kind throws when the function is made, naming the op"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"t/without: invalid :kind :c"
                          (entries/without "t/without" [:a :b] [:c]))))
  (testing "edge: nothing left out keeps every entry, those without a :kind too"
    (is (= [{:kind :a} {}] ((entries/without "t" [:a] []) [{:kind :a} {}])))))
