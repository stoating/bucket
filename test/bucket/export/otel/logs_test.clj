(ns bucket.export.otel.logs-test
  "Tests of bucket.export.otel.logs, records as an OTLP logs document, one
   deftest per var: the standard calls first, then the edge cases."
  (:require [bucket.export.otel.logs :as logs]
            [clojure.test :refer [deftest is testing]]))

(defn- record
  "An exported record: `m` over an :info record with no message."
  [m]
  (merge {:time 0 :level :info :message nil} m))

(deftest severity-numbers
  (testing "standard: OpenTelemetry's number for each level"
    (is (= {:debug 5 :info 9 :warning 13 :error 17 :critical 21} @#'logs/severity-numbers))))

(deftest record-attributes
  (let [record-attributes @#'logs/record-attributes]
    (testing "standard: bucket's fields and the call"
      (is (= ["bucket.id" "bucket.depth" "code.function" "bucket.call.event"]
             (map :key (record-attributes (record {:depth 0 :bucket {:id "b"} :call {:event :enter :fn "f"}}))))))
    (testing "standard: an error's exception.* fields"
      (is (= ["exception.type" "exception.message"]
             (map :key (record-attributes (record {:error {:type "T" :message "m"}})))))
      (is (= ["exception.message" "bucket.error.kind"]
             (map :key (record-attributes (record {:error {:kind :misuse :message "m"}}))))))
    (testing "edge: a bare record has none"
      (is (= [] (record-attributes (record {})))))))

(deftest log-record
  (testing "standard: one record as an OTLP log record"
    (is (= {:timeUnixNano "100000000" :observedTimeUnixNano "100000000"
            :severityNumber 13 :severityText "WARNING" :body {:stringValue "careful"}
            :attributes [] :traceId "t" :spanId "s"}
           (logs/log-record {:time 100 :level :warning :message "careful" :trace-id "t" :span-id "s"}))))
  (testing "standard: the severity numbers"
    (is (= [5 9 13 17 21]
           (map (fn [level] (:severityNumber (logs/log-record {:time 1 :level level :message ""})))
                [:debug :info :warning :error :critical]))))
  (testing "edge: no trace: no trace or span id"
    (is (not (contains? (logs/log-record {:time 1 :level :info :message "x"}) :traceId)))))

(deftest logs-document
  (testing "standard: the resource, the scope, a record per record"
    (let [document (logs/logs-document [{:time 1 :level :info :message "x"}])]
      (is (= "unknown_service" (get-in document [:resourceLogs 0 :resource :attributes 0 :value :stringValue])))
      (is (= "bucket" (get-in document [:resourceLogs 0 :scopeLogs 0 :scope :name])))
      (is (= 1 (count (get-in document [:resourceLogs 0 :scopeLogs 0 :logRecords]))))))
  (testing "edge: no records still makes a document"
    (is (= [] (get-in (logs/logs-document []) [:resourceLogs 0 :scopeLogs 0 :logRecords])))))
