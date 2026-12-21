(ns bucket.export.json-lines-test
  "Tests of bucket.export.json-lines, records as plain structured logs, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.export.json-lines :as json-lines]
            [clojure.test :refer [deftest is testing]]))

(deftest iso-time
  (testing "standard: epoch millis as ISO-8601 in UTC"
    (is (= "1970-01-01T00:00:00.123Z" (json-lines/iso-time 123))))
  (testing "edge: before 1970"
    (is (= "1969-12-31T23:59:59.999Z" (json-lines/iso-time -1)))))

(deftest object
  (testing "standard: nil values left out, order kept"
    (is (= [["b" 2] ["a" 1]] (seq (json-lines/object "b" 2 "c" nil "a" 1)))))
  (testing "edge: also past 8 keys (where array-map would turn into a hash map)"
    (is (= (range 12) (keys (apply json-lines/object (interleave (range 12) (repeat 0)))))))
  (testing "edge: false is kept"
    (is (= {"a" false} (json-lines/object "a" false)))))

(deftest call-object
  (testing "standard: event, function, error"
    (is (= {"event" "exit" "function" "f" "error" "bad"}
           (@#'json-lines/call-object {:event :exit :fn "f" :error "bad"})))))

(deftest error-object
  (testing "standard: the error's fields, snake_case"
    (is (= {"type" "T" "message" "m" "stack_trace" "s"}
           (@#'json-lines/error-object {:type "T" :message "m" :stack-trace "s"}))))
  (testing "edge: the kind's name"
    (is (= {"kind" "thrown" "message" "m"} (@#'json-lines/error-object {:kind :thrown :message "m"})))))

(deftest ->object
  (testing "standard: one record as a JSON-ready map"
    (is (= {"time" "1970-01-01T00:00:00.100Z" "level" "info" "message" "--> f" "depth" 0
            "bucket_id" "b" "bucket_name" "job" "trace_id" "t" "span_id" "s"
            "call" {"event" "enter" "function" "f"}}
           (json-lines/->object {:time 100 :level :info :message "--> f" :depth 0
                                 :bucket {:id "b" :name "job"} :trace-id "t" :span-id "s"
                                 :call {:event :enter :fn "f"}}))))
  (testing "edge: time, level and message come first"
    (is (= ["time" "level" "message"] (take 3 (keys (json-lines/->object {:time 1 :level :info :message "x"})))))))
