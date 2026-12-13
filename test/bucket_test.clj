(ns bucket-test
  (:require [bucket :as bucket]
            [bucket.spouts :as spouts]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [bucket.core.monad :as monad]
            [test-helpers :as th])
  (:import [java.time Instant]))

(use-fixtures :each th/clean-test-temp-fixture)

(defn- sample-logs []
  (let [ts (Instant/now)]
    [{:depth 0 :time ts :level :info :value "first"}
     {:depth 2 :time ts :level :warning :value "second"}]))

(deftest spill-prints-and-returns
  (testing "spill prints logs to stdout and returns value"
    (let [resp (monad/pure :ok :logs (sample-logs))
          out-str (with-out-str
                    (let [ret (spouts/spill resp :out :none :log-out :stdout :dir th/test-temp-root)]
                      (is (= :ok ret))))]
      (is (re-find #"INFO" out-str))
      (is (re-find #"WARNING" out-str)
          "spill prints all log levels and returns the bucket value"))))

(deftest spill-handles-error-without-exit-when-nil
  (testing "spill handles errors gracefully when :require-value is false"
    (let [e (ex-info "boom" {})
          resp (bucket/grab nil :errors [{:exception e :message (ex-message e)}])
          out-str (with-out-str
                    (let [ret (spouts/spill resp :out :stdout :meta-out :none :dir th/test-temp-root :exit :continue :require-value false)]
                      (is (nil? ret))))]
      (is (re-find #"error 1/1 \(reported\): ExceptionInfo: boom" out-str)
          "spill prints error information and returns nil without exiting"))))

(deftest pour-in-combines-logs-purely
  (testing "pour-in combines values and logs from two buckets"
    (let [ts (Instant/now)
          old-bucket (monad/pure :res :logs [{:depth 0 :time ts :level :info :value "child"}])
          new-bucket (monad/pure :new-value)
          combined (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= [:res :new-value] (:value combined)))
      (is (= (:id new-bucket) (:id combined)))
      (is (= [{:depth 0 :time ts :level :info :value "child" :bucket (:id old-bucket)}]
             (:logs combined))
          "pour-in gathers values, uses new bucket id, and tags poured-in logs with their origin"))))

(deftest pour-in-respects-base-depth
  (testing "pour-in preserves log order by timestamp with base depth"
    (let [ts1 (Instant/now)
          ts2 (.plusSeconds ts1 1)
          old-bucket (monad/pure :ok :logs [{:depth 0 :time ts2 :level :info :value "child"}])
          new-bucket (monad/pure :new-value :logs [{:depth 2 :time ts1 :level :info :value "base"}])
          combined (spouts/pour-in new-bucket old-bucket {:type :gather :logs :chronological})]
      (is (= [:ok :new-value] (:value combined)))
      (is (= 2 (count (:logs combined))))
      (is (= "base" (:value (first (:logs combined)))))
      (is (= "child" (:value (second (:logs combined))))
          ":chronological sorts combined logs by timestamp, base log first"))))

(deftest pour-in-metadata-behavior
  (testing "metadata from new bucket with merge (default)"
    (let [ts (Instant/now)
          old-bucket (monad/pure :res :logs [{:depth 0 :time ts :level :info :value "child"}] :meta {:old :data})
          new-bucket (monad/pure :new-value :meta {:new :data})
          combined (spouts/pour-in new-bucket old-bucket {:type :gather})]
      (is (= {:old :data :new :data}
             (:meta combined))
          "pour-in merges metadata by default")))

  (testing "metadata snapshot mode creates :previous-buckets vector"
    (let [ts1 (Instant/now)
          ts2 (.plusSeconds ts1 1)
          old-bucket (monad/pure :ok :logs [{:depth 0 :time ts2 :level :info :value "child"}] :meta {:source :db :version 1})
          new-bucket (monad/pure :new-value :logs [{:depth 2 :time ts1 :level :info :value "base"}] :meta {:destination :api})
          old-id (:id old-bucket)
          combined (spouts/pour-in new-bucket old-bucket :meta :snapshot)]
      (is (= {:destination :api
              :previous-buckets [{old-id {:source :db :version 1}}]}
             (:meta combined))
          "pour-in in snapshot mode creates :previous-buckets vector with old bucket metadata"))))
