(ns bucket.export.json-lines-test
  (:require [bucket.export.json-lines :as json-lines]
            [clojure.test :refer [deftest is]]))

(deftest iso-time
  (is (= "1970-01-01T00:00:00.123Z" (json-lines/iso-time 123))))

(deftest object
  (is (= [["b" 2] ["a" 1]] (seq (json-lines/object "b" 2 "c" nil "a" 1))) "nil values out, order kept")
  (is (= (range 12) (keys (apply json-lines/object (interleave (range 12) (repeat 0))))) "also past 8 keys"))

(deftest call-object
  (is (= {"event" "exit" "function" "f" "error" "bad"}
         (@#'json-lines/call-object {:event :exit :fn "f" :error "bad"}))))

(deftest error-object
  (is (= {"type" "T" "message" "m" "stack_trace" "s"}
         (@#'json-lines/error-object {:type "T" :message "m" :stack-trace "s"})))
  (is (= {"kind" "thrown" "message" "m"}
         (@#'json-lines/error-object {:kind :thrown :message "m"}))))

(deftest ->object
  (is (= {"time" "1970-01-01T00:00:00.100Z" "level" "info" "message" "--> f" "depth" 0
          "bucket_id" "b" "bucket_name" "job" "trace_id" "t" "span_id" "s"
          "call" {"event" "enter" "function" "f"}}
         (json-lines/->object {:time 100 :level :info :message "--> f" :depth 0
                               :bucket {:id "b" :name "job"} :trace-id "t" :span-id "s"
                               :call {:event :enter :fn "f"}})))
  (is (= ["time" "level" "message"] (take 3 (keys (json-lines/->object {:time 1 :level :info :message "x"}))))))
