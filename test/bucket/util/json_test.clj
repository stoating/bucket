(ns bucket.util.json-test
  (:require [cheshire.core :as cheshire]
            [clojure.test :refer [deftest is testing]]
            [bucket.util.json :as json]))

(deftest json-native?
  (testing "values cheshire writes as they are"
    (is (every? (partial @#'bucket.util.json/json-native?)
                [nil "s" 1 1.5 1/3 true :k 'sym \c [1] {:a 1} #{1} (random-uuid) (java.util.Date. 0)])))
  (testing "values it has no encoding for"
    (is (not-any? (partial @#'bucket.util.json/json-native?)
                  [(java.time.Instant/parse "2024-01-01T00:00:00Z") (ex-info "boom" {}) (Object.)]))))

(deftest encodable-values
  (testing "keeps the key order of a map with more than eight keys"
    (let [ordered (apply array-map (interleave (map (fn [i] (keyword (str "k" i))) (range 12)) (range 12)))]
      (is (= (keys ordered) (keys (@#'bucket.util.json/encodable-values ordered)))))))

(deftest encodable
  (testing "lists keep their order"
    (is (= [1 2 3] (@#'bucket.util.json/encodable '(1 2 3)))))
  (testing "values JSON has no type for become their string, at any depth"
    (is (= {:at "2024-01-01T00:00:00Z" :n 1 :xs ["2024-01-01T00:00:00Z"]}
           (@#'bucket.util.json/encodable {:at (java.time.Instant/parse "2024-01-01T00:00:00Z")
                                    :n 1
                                    :xs [(java.time.Instant/parse "2024-01-01T00:00:00Z")]}))))
  (testing "an exception becomes its class and message"
    (is (= "clojure.lang.ExceptionInfo: boom {:x 1}"
           (@#'bucket.util.json/encodable (ex-info "boom" {:x 1}))))))

(deftest write-string
  (testing "JSON text that reads back"
    (is (= {"a" 1 "b" ["x" "y"]}
           (cheshire/parse-string (json/write-string {:a 1 :b [:x "y"]})))))
  (testing "an Instant is written as ISO-8601 text instead of failing"
    (is (= "{\"at\":\"2024-01-01T00:00:00Z\"}"
           (json/write-string {:at (java.time.Instant/parse "2024-01-01T00:00:00Z")})))))
