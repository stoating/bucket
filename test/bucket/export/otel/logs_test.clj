(ns bucket.export.otel.logs-test
  (:require [bucket.export.otel.logs :as logs]
            [clojure.test :refer [deftest is testing]]))

(defn- record
  "An exported record: `m` over an :info record with no message."
  [m]
  (merge {:time 0 :level :info :message nil} m))

(deftest record-attributes
  (is (= ["bucket.id" "bucket.depth" "code.function" "bucket.call.event"]
         (map :key (@#'logs/record-attributes (record {:depth 0 :bucket {:id "b"} :call {:event :enter :fn "f"}})))))
  (is (= ["exception.type" "exception.message"]
         (map :key (@#'logs/record-attributes (record {:error {:type "T" :message "m"}})))))
  (is (= ["exception.message" "bucket.error.kind"]
         (map :key (@#'logs/record-attributes (record {:error {:kind :misuse :message "m"}}))))))

(deftest log-record
  (is (= {:timeUnixNano "100000000" :observedTimeUnixNano "100000000"
          :severityNumber 13 :severityText "WARNING" :body {:stringValue "careful"}
          :attributes [] :traceId "t" :spanId "s"}
         (logs/log-record {:time 100 :level :warning :message "careful" :trace-id "t" :span-id "s"})))
  (testing "the severity numbers"
    (is (= [5 9 13 17 21]
           (map (fn [level] (:severityNumber (logs/log-record {:time 1 :level level :message ""})))
                [:debug :info :warning :error :critical])))))

(deftest logs-document
  (let [document (logs/logs-document [{:time 1 :level :info :message "x"}])]
    (is (= "unknown_service" (get-in document [:resourceLogs 0 :resource :attributes 0 :value :stringValue])))
    (is (= "bucket" (get-in document [:resourceLogs 0 :scopeLogs 0 :scope :name])))
    (is (= 1 (count (get-in document [:resourceLogs 0 :scopeLogs 0 :logRecords]))))))
