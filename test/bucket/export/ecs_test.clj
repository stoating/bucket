(ns bucket.export.ecs-test
  "Tests of bucket.export.ecs, records in the Elastic Common Schema: the
   standard calls first, then the edge cases."
  (:require [bucket.export.ecs :as ecs]
            [clojure.test :refer [deftest is testing]]))

(deftest ecs-version
  (testing "standard: the version followed"
    (is (= "8.11.0" ecs/ecs-version))))

(deftest ->object
  (testing "standard: ECS's dotted field names, bucket's own under bucket.*"
    (is (= {"@timestamp" "1970-01-01T00:00:00.100Z" "log.level" "error" "message" "ExceptionInfo: boom"
            "ecs.version" ecs/ecs-version "log.logger" "bucket" "trace.id" "t" "span.id" "s"
            "error.type" "clojure.lang.ExceptionInfo" "error.message" "boom" "error.stack_trace" "trace"
            "bucket.id" "b" "bucket.name" "job" "bucket.error.ex_data" "{:sku \"kiwi\"}"}
           (ecs/->object {:time 100 :level :error :message "ExceptionInfo: boom"
                          :bucket {:id "b" :name "job"} :trace-id "t" :span-id "s"
                          :error {:type "clojure.lang.ExceptionInfo" :message "boom"
                                  :stack-trace "trace" :ex-data "{:sku \"kiwi\"}"}}))))
  (testing "standard: an error's kind, a call's event and function"
    (is (= {"bucket.error.kind" "reported"}
           (select-keys (ecs/->object {:time 1 :level :error :message "m" :error {:kind :reported :message "m"}})
                        ["bucket.error.kind"])))
    (is (= {"bucket.call.event" "enter" "bucket.call.function" "f"}
           (select-keys (ecs/->object {:time 1 :level :info :message "--> f" :call {:event :enter :fn "f"}})
                        ["bucket.call.event" "bucket.call.function"]))))
  (testing "edge: a bare record has only the fields every record has"
    (is (= {"@timestamp" "1970-01-01T00:00:00.001Z" "log.level" "info" "message" "x"
            "ecs.version" ecs/ecs-version "log.logger" "bucket"}
           (ecs/->object {:time 1 :level :info :message "x"})))))
