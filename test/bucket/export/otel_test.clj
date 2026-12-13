(ns bucket.export.otel-test
  (:require [bucket.export.otel :as otel]
            [clojure.test :refer [deftest is testing]]))

(deftest nanos
  (is (= "123000000" (otel/nanos 123))))

(deftest attribute
  (is (= {:key "k" :value {:stringValue "v"}} (otel/attribute "k" "v")))
  (is (= {:key "k" :value {:intValue "4"}} (otel/attribute "k" 4)))
  (is (nil? (otel/attribute "k" nil))))

(deftest attributes
  (is (= [{:key "a" :value {:stringValue "1"}}] (@#'otel/attributes [["a" "1"] ["b" nil]]))))

(deftest record-attributes
  (is (= ["bucket.id" "bucket.depth" "code.function" "bucket.call.event"]
         (map :key (@#'otel/record-attributes {:depth 0 :bucket {:id "b"} :call {:event :enter :fn "f"}}))))
  (is (= ["exception.type" "exception.message"]
         (map :key (@#'otel/record-attributes {:error {:type "T" :message "m"}}))))
  (is (= ["exception.message" "bucket.error.kind"]
         (map :key (@#'otel/record-attributes {:error {:kind :misuse :message "m"}})))))

(deftest log-record
  (is (= {:timeUnixNano "100000000" :observedTimeUnixNano "100000000"
          :severityNumber 13 :severityText "WARNING" :body {:stringValue "careful"}
          :attributes [] :traceId "t" :spanId "s"}
         (otel/log-record {:time 100 :level :warning :message "careful" :trace-id "t" :span-id "s"})))
  (testing "the severity numbers"
    (is (= [5 9 13 17 21]
           (map (fn [level] (:severityNumber (otel/log-record {:time 1 :level level :message ""})))
                [:debug :info :warning :error :critical])))))

(deftest logs-document
  (let [document (otel/logs-document [{:time 1 :level :info :message "x"}])]
    (is (= "unknown_service" (get-in document [:resourceLogs 0 :resource :attributes 0 :value :stringValue])))
    (is (= "bucket" (get-in document [:resourceLogs 0 :scopeLogs 0 :scope :name])))
    (is (= 1 (count (get-in document [:resourceLogs 0 :scopeLogs 0 :logRecords]))))))

(deftest span-event
  (is (= {:timeUnixNano "1000000" :name "args: [1]" :attributes [{:key "log.level" :value {:stringValue "info"}}]}
         (@#'otel/span-event {:time 1 :level :info :message "args: [1]"}))))

(deftest exception-event
  (is (= ["exception" ["exception.type" "exception.message"]]
         ((juxt :name (comp (partial map :key) :attributes))
          (@#'otel/exception-event 1 {:type "T" :message "m"})))))

(deftest status
  (is (= {:code 0} (@#'otel/status nil)))
  (is (= {:code 2 :message "bad"} (@#'otel/status "bad"))))

(def ^:private walked
  {:trace-id "t"
   :root {:span-id "r" :name "job" :start 1 :end 9 :events [{:time 1 :level :info :message "before"}]}
   :calls [{:span-id "c" :parent-id "r" :name "f" :start 2 :end 8 :events [] :error "ExceptionInfo: boom"}]})

(deftest call-span
  (is (= {:traceId "t" :spanId "c" :parentSpanId "r" :name "f" :kind 1
          :startTimeUnixNano "2000000" :endTimeUnixNano "8000000"
          :attributes [{:key "code.function" :value {:stringValue "f"}}]
          :events [] :status {:code 2 :message "ExceptionInfo: boom"}}
         (@#'otel/call-span "t" (first (:calls walked))))))

(deftest root-span
  (let [root (@#'otel/root-span "t" {:id "b" :name "job"} (:root walked) [{:message "bad"}] "bad")]
    (is (not (contains? root :parentSpanId)))
    (is (= ["before" "exception"] (map :name (:events root))) "its own entries, then an exception per error")
    (is (= {:code 2 :message "bad"} (:status root)))))

(deftest traces-document
  (let [spans (get-in (otel/traces-document {:id "b"} walked [] nil) [:resourceSpans 0 :scopeSpans 0 :spans])]
    (is (= ["job" "f"] (map :name spans)) "the root first, then the calls")
    (is (= {:code 0} (:status (first spans))))))
