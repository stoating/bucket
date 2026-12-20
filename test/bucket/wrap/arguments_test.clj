(ns bucket.wrap.arguments-test
  "Helpers in bucket.wrap.arguments."
  (:require [bucket :as bucket]
            [bucket.wrap.arguments :as arguments]
            [clojure.test :refer [deftest is]]))

(defn add [x y] (+ x y))

(deftest callable?
  (is (true? (@#'arguments/callable? inc)))
  (is (true? (@#'arguments/callable? #'clojure.core/inc)))
  (is (false? (@#'arguments/callable? {:a 1})))
  (is (false? (@#'arguments/callable? :k)))
  (is (false? (@#'arguments/callable? nil))))

(deftest options-first?
  (is (true? (@#'arguments/options-first? {:name "x"})))
  (is (true? (@#'arguments/options-first? nil)))
  (is (false? (@#'arguments/options-first? inc))))

(deftest split-fill-args
  (is (= [{} inc [1 2]] (@#'arguments/split-fill-args [inc 1 2])))
  (is (= [{:name "x"} inc [1]] (@#'arguments/split-fill-args [{:name "x"} inc 1])))
  (is (= [{} inc []] (@#'arguments/split-fill-args [nil inc])))
  (is (= [{} inc []] (@#'arguments/split-fill-args [inc]))))

(deftest split-options
  (let [split-options @#'arguments/split-options]
    (is (= [{:a 1} inc 2] (split-options [{:a 1} inc 2])))
    (is (= [{} inc 2] (split-options [inc 2])) "no options map: {} is added")
    (let [b (bucket/grab 1)]
      (is (= [{} inc b] (split-options [inc b])))
      (is (= {} (first (split-options [b]))) "a leading bucket is not an options map"))))

(deftest var-fn-name
  (is (= "bucket.wrap.arguments-test/add" (@#'arguments/var-fn-name #'add))))

(deftest check-ns-target!
  (is (nil? (@#'arguments/check-ns-target! 'clojure.string)))
  (is (thrown? clojure.lang.ExceptionInfo (@#'arguments/check-ns-target! :clojure.string))))
