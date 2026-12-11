(ns bucket.export.ecs-test
  (:require [bucket.export.ecs :as ecs]
            [clojure.test :refer [deftest is]]))

(deftest ->object
  (is (= {"@timestamp" "1970-01-01T00:00:00.100Z" "log.level" "error" "message" "ExceptionInfo: boom"
          "ecs.version" ecs/ecs-version "log.logger" "bucket" "trace.id" "t" "span.id" "s"
          "error.type" "clojure.lang.ExceptionInfo" "error.message" "boom" "error.stack_trace" "trace"
          "bucket.id" "b" "bucket.name" "job" "bucket.error.ex_data" "{:sku \"kiwi\"}"}
         (ecs/->object {:time 100 :level :error :message "ExceptionInfo: boom"
                        :bucket {:id "b" :name "job"} :trace-id "t" :span-id "s"
                        :error {:type "clojure.lang.ExceptionInfo" :message "boom"
                                :stack-trace "trace" :ex-data "{:sku \"kiwi\"}"}})))
  (is (= {"bucket.call.event" "enter" "bucket.call.function" "f"}
         (select-keys (ecs/->object {:time 1 :level :info :message "--> f" :call {:event :enter :fn "f"}})
                      ["bucket.call.event" "bucket.call.function"]))))
