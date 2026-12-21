(ns bucket.export.otel.traces-test
  "Tests of bucket.export.otel.traces, a bucket's spans as an OTLP traces
   document, one deftest per var: the standard calls first, then the edge
   cases."
  (:require [bucket.export.otel.traces :as traces]
            [clojure.test :refer [deftest is testing]]))

(def ^:private walked
  {:trace-id "t"
   :root {:span-id "r" :name "job" :start 1 :end 9 :events [{:time 1 :level :info :message "before"}]}
   :calls [{:span-id "c" :parent-id "r" :name "f" :start 2 :end 8 :events [] :error "ExceptionInfo: boom"}]
   :owners ["r" "c"]})

(deftest span-kind-internal
  (testing "standard: OTLP's number for an internal span"
    (is (= 1 @#'traces/span-kind-internal))))

(deftest status-unset
  (testing "standard: OTLP's UNSET status"
    (is (= {:code 0} @#'traces/status-unset))))

(deftest status-error-code
  (testing "standard: OTLP's ERROR status code"
    (is (= 2 @#'traces/status-error-code))))

(deftest span-event
  (testing "standard: an entry as an event, its level an attribute"
    (is (= {:timeUnixNano "1000000" :name "args: [1]" :attributes [{:key "log.level" :value {:stringValue "info"}}]}
           (@#'traces/span-event {:time 1 :level :info :message "args: [1]"})))))

(deftest exception-event
  (testing "standard: named exception, with the error's fields"
    (is (= ["exception" ["exception.type" "exception.message"]]
           ((juxt :name (comp (partial map :key) :attributes))
            (@#'traces/exception-event 1 {:type "T" :message "m"}))))))

(deftest status
  (testing "standard: ERROR with the message"
    (is (= {:code 2 :message "bad"} (@#'traces/status "bad"))))
  (testing "edge: no error is UNSET"
    (is (= {:code 0} (@#'traces/status nil)))))

(deftest call-span
  (testing "standard: a traced call as a span, its parent the call it was made in"
    (is (= {:traceId "t" :spanId "c" :parentSpanId "r" :name "f" :kind 1
            :startTimeUnixNano "2000000" :endTimeUnixNano "8000000"
            :attributes [{:key "code.function" :value {:stringValue "f"}}]
            :events [] :status {:code 2 :message "ExceptionInfo: boom"}}
           (@#'traces/call-span "t" (first (:calls walked)))))))

(deftest root-span
  (let [root (@#'traces/root-span "t" {:id "b" :name "job"} (:root walked) [{:message "bad"}] "bad")]
    (testing "standard: its own entries, then an exception per error; ERROR when the bucket failed"
      (is (= ["before" "exception"] (map :name (:events root))))
      (is (= {:code 2 :message "bad"} (:status root))))
    (testing "edge: no parent"
      (is (not (contains? root :parentSpanId))))))

(deftest traces-document
  (testing "standard: the root first, then the calls"
    (let [spans (get-in (traces/traces-document {:id "b"} walked [] nil) [:resourceSpans 0 :scopeSpans 0 :spans])]
      (is (= ["job" "f"] (map :name spans)))
      (is (= {:code 0} (:status (first spans))))))
  (testing "edge: no bucket identity: no bucket attributes on the root"
    (is (= [] (get-in (traces/traces-document nil walked [] nil) [:resourceSpans 0 :scopeSpans 0 :spans 0 :attributes])))))
