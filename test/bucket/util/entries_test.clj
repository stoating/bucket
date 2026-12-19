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
