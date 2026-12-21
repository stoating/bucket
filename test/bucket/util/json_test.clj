(ns bucket.util.json-test
  "Tests of bucket.util.json, writing JSON text, one deftest per function:
   the standard calls first, then the edge cases."
  (:require [bucket.util.json :as json]
            [cheshire.core :as cheshire]
            [clojure.test :refer [deftest is testing]]))

(def ^:private instant
  (java.time.Instant/parse "2024-01-01T00:00:00Z"))

(deftest json-native?
  (testing "standard: values cheshire writes as they are"
    (is (every? (partial @#'json/json-native?)
                [nil "s" 1 1.5 1/3 true :k 'sym \c [1] {:a 1} #{1} (random-uuid) (java.util.Date. 0)])))
  (testing "edge: values it has no encoding for"
    (is (not-any? (partial @#'json/json-native?)
                  [instant (ex-info "boom" {}) (Object.)]))))

(deftest encodable-values
  (testing "standard: each value made encodable"
    (is (= {:at "2024-01-01T00:00:00Z"} (@#'json/encodable-values {:at instant}))))
  (testing "edge: keeps the key order of a map with more than eight keys"
    (let [ordered (apply array-map (interleave (map (fn [i] (keyword (str "k" i))) (range 12)) (range 12)))]
      (is (= (keys ordered) (keys (@#'json/encodable-values ordered)))))))

(deftest encodable
  (testing "standard: values JSON has no type for become their string, at any depth"
    (is (= {:at "2024-01-01T00:00:00Z" :n 1 :xs ["2024-01-01T00:00:00Z"]}
           (@#'json/encodable {:at instant :n 1 :xs [instant]}))))
  (testing "edge: lists keep their order"
    (is (= [1 2 3] (@#'json/encodable '(1 2 3)))))
  (testing "edge: sets stay sets"
    (is (= #{"2024-01-01T00:00:00Z"} (@#'json/encodable #{instant}))))
  (testing "edge: an exception becomes its class and message"
    (is (= "clojure.lang.ExceptionInfo: boom {:x 1}"
           (@#'json/encodable (ex-info "boom" {:x 1}))))))

(deftest write-string
  (testing "standard: JSON text that reads back"
    (is (= {"a" 1 "b" ["x" "y"]}
           (cheshire/parse-string (json/write-string {:a 1 :b [:x "y"]})))))
  (testing "standard: an Instant is written as ISO-8601 text instead of failing"
    (is (= "{\"at\":\"2024-01-01T00:00:00Z\"}"
           (json/write-string {:at instant}))))
  (testing "edge: nil, a ratio, a lazy seq"
    (is (= "null" (json/write-string nil)))
    (is (= "0.3333333333333333" (json/write-string 1/3)))
    (is (= "[0,1,2]" (json/write-string (range 3)))))
  (testing "edge: non-string keys are written as their text, a namespace kept"
    (is (= "{\"1\":2,\"a/b\":3}" (json/write-string (array-map 1 2 :a/b 3)))))
  (testing "edge: NaN, which JSON has no number for, is written as a string"
    (is (= "\"NaN\"" (json/write-string ##NaN)))))
