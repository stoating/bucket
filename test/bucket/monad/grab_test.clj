(ns bucket.monad.grab-test
  "Tests of bucket.monad.grab, reading grab's options, one deftest per
   var: the standard calls first, then the edge cases."
  (:require [bucket.monad.grab :as grab]
            [clojure.test :refer [deftest is testing]]))

(deftest pure-options
  (testing "standard: the options after the value"
    (is (= #{:logs :errors :meta :name} @#'grab/pure-options))))

(deftest value-option-message
  (testing "standard: says the value comes first"
    (is (= "grab: the value is the first argument, not a :value option. Write (grab x :meta ...), not (grab 1 :value x ...)"
           (@#'grab/value-option-message 1)))))

(deftest value-first-hint
  (testing "standard: how to grab nil with options"
    (is (re-find #"\(grab nil :errors \[\.\.\.\]\)" @#'grab/value-first-hint))))

(deftest lone-map-message
  (let [lone-map-message @#'grab/lone-map-message]
    (testing "standard: a keyword value is named"
      (is (= (str "grab: options after the value come in key/value pairs, got one map after :meta. "
                  "Write (grab x :meta {...}); to grab nil with options, write (grab nil :meta {...})")
             (lone-map-message :meta))))
    (testing "edge: other values aren't printed (they may be secrets)"
      (is (re-find #"got one map after the value\." (lone-map-message "secret"))))))

(deftest options-map
  (testing "standard: pairs after the value become a map"
    (is (= {:meta {:a 1} :name "n"} (grab/options-map 1 [:meta {:a 1} :name "n"])))
    (is (= {} (grab/options-map 1 []))))
  (testing "edge: no lone options map: (grab :meta {...}) would be ambiguous"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got one map after the value"
                          (grab/options-map 1 [{:meta {:a 1}}]))))
  (testing "edge: unpaired options, :value and unknown options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must come in key/value pairs" (grab/options-map 1 [:meta])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a :value option" (grab/options-map 1 [:value 2])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :nmae" (grab/options-map 1 [:nmae "n"])))))
