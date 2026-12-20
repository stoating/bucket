(ns bucket.util.entries-test
  (:require [clojure.test :refer [deftest is]]
            [bucket.util.entries :as entries]))

(deftest pipeline
  (is (= [3] ((entries/pipeline (fn [xs] (map inc xs)) (fn [xs] (filter odd? xs))) [1 2])))
  (is (= [1 2] ((entries/pipeline) '(1 2))) "no parts: the entries as a vector"))

(deftest each
  (is (= [2 4] ((entries/each (fn [x] (when (even? x) x))) [1 2 3 4]))))

(deftest without
  (is (= [{:kind :b}] ((entries/without "t/without" [:a :b] [:a]) [{:kind :a} {:kind :b}])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"t/without: invalid :kind :c"
                        (entries/without "t/without" [:a :b] [:c]))))

(deftest of
  (is (= [1] (entries/of :logs {:logs [1] :errors [2]})) "a bucket's")
  (is (= [2] (entries/of :errors {:logs [1] :errors [2]})))
  (is (= [1] (entries/of :logs [1])) "a vector is the entries")
  (is (nil? (entries/of :errors nil))))

(deftest with
  (is (= {:logs [{:a 1}] :errors []} (entries/with :logs {:logs [] :errors []} [{:a 1}])) "a bucket's replaced")
  (is (= [{:a 1}] (entries/with :errors [] [{:a 1}])) "else the entries"))
