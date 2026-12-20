(ns bucket.monad.grab-test
  "Helpers in bucket.monad.grab."
  (:require [bucket.monad.grab :as grab]
            [clojure.test :refer [deftest is testing]]))

(deftest options-map
  (let [options-map @#'grab/options-map]
    (testing "pairs after the value become a map"
      (is (= {:meta {:a 1} :name "n"} (options-map 1 [:meta {:a 1} :name "n"])))
      (is (= {} (options-map 1 [])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got one map after the value"
                            (options-map 1 [{:meta {:a 1}}]))
          "grab takes no lone options map: (grab :meta {...}) would be ambiguous"))
    (testing "unpaired options, :value and unknown options throw"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must come in key/value pairs" (options-map 1 [:meta])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not a :value option" (options-map 1 [:value 2])))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :nmae" (options-map 1 [:nmae "n"]))))))

(deftest value-option-message
  (is (= "grab: the value is the first argument, not a :value option. Write (grab x :meta ...), not (grab 1 :value x ...)"
         (@#'grab/value-option-message 1))))

(deftest lone-map-message
  (let [lone-map-message @#'grab/lone-map-message]
    (is (= (str "grab: options after the value come in key/value pairs, got one map after :meta. "
                "Write (grab x :meta {...}); to grab nil with options, write (grab nil :meta {...})")
           (lone-map-message :meta)))
    (is (re-find #"got one map after the value\." (lone-map-message "secret")) "values aren't printed")))
