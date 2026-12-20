(ns bucket.export.otel.traces-test
  (:require [bucket.export.otel.traces :as traces]
            [clojure.test :refer [deftest is]]))

(deftest span-event
  (is (= {:timeUnixNano "1000000" :name "args: [1]" :attributes [{:key "log.level" :value {:stringValue "info"}}]}
         (@#'traces/span-event {:time 1 :level :info :message "args: [1]"}))))

(deftest exception-event
  (is (= ["exception" ["exception.type" "exception.message"]]
         ((juxt :name (comp (partial map :key) :attributes))
          (@#'traces/exception-event 1 {:type "T" :message "m"})))))

(deftest status
  (is (= {:code 0} (@#'traces/status nil)))
  (is (= {:code 2 :message "bad"} (@#'traces/status "bad"))))

(def ^:private walked
  {:trace-id "t"
   :root {:span-id "r" :name "job" :start 1 :end 9 :events [{:time 1 :level :info :message "before"}]}
   :calls [{:span-id "c" :parent-id "r" :name "f" :start 2 :end 8 :events [] :error "ExceptionInfo: boom"}]
   :owners ["r" "c"]})

(deftest call-span
  (is (= {:traceId "t" :spanId "c" :parentSpanId "r" :name "f" :kind 1
          :startTimeUnixNano "2000000" :endTimeUnixNano "8000000"
          :attributes [{:key "code.function" :value {:stringValue "f"}}]
          :events [] :status {:code 2 :message "ExceptionInfo: boom"}}
         (@#'traces/call-span "t" (first (:calls walked))))))

(deftest root-span
  (let [root (@#'traces/root-span "t" {:id "b" :name "job"} (:root walked) [{:message "bad"}] "bad")]
    (is (not (contains? root :parentSpanId)))
    (is (= ["before" "exception"] (map :name (:events root))) "its own entries, then an exception per error")
    (is (= {:code 2 :message "bad"} (:status root)))))

(deftest traces-document
  (let [spans (get-in (traces/traces-document {:id "b"} walked [] nil) [:resourceSpans 0 :scopeSpans 0 :spans])]
    (is (= ["job" "f"] (map :name spans)) "the root first, then the calls")
    (is (= {:code 0} (:status (first spans))))))
