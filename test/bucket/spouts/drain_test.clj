(ns bucket.spouts.drain-test
  "Tests for the drain-* functions of bucket.spouts."
  (:require [bucket :as bucket]
            [bucket.spouts :as spouts]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

;;; drain-id

(deftest drain-id-extracts-id-test
  (testing "extracts id from bucket"
    (let [bucket (bucket/grab "data")
          id (:id bucket)]
      (is (= id (spouts/drain-id bucket))
          "drain-id extracts id from bucket"))))

(deftest drain-id-different-buckets-test
  (testing "different buckets have different ids"
    (let [bucket1 (bucket/grab "data1")
          bucket2 (bucket/grab "data2")
          id1 (spouts/drain-id bucket1)
          id2 (spouts/drain-id bucket2)]
      (is (not= id1 id2)
          "drain-id returns different ids for different buckets"))))

(deftest drain-id-nil-id-test
  (testing "handles bucket with nil id"
    (let [bucket {:value "data" :errors [] :id nil :name "test" :meta {}}]
      (is (nil? (spouts/drain-id bucket))
          "drain-id returns nil when bucket id is nil"))))

(deftest drain-id-custom-id-test
  (testing "extracts custom id from bucket"
    (let [custom-id "custom-bucket-id-123"
          bucket {:value "data" :errors [] :id custom-id :name "test" :meta {}}]
      (is (= custom-id (spouts/drain-id bucket))
          "drain-id extracts custom id from bucket"))))

;;; drain-name

(deftest drain-name-extracts-name-test
  (testing "extracts name from bucket"
    (let [bucket (bucket/grab "data")
          name (:name bucket)]
      (is (= name (spouts/drain-name bucket))
          "drain-name extracts name from bucket"))))

(deftest drain-name-unnamed-test
  (testing "a bucket grabbed without a name has none"
    (let [bucket (bucket/grab "data")]
      (is (not (contains? bucket :name)))
      (is (nil? (spouts/drain-name bucket))))))

(deftest drain-name-nil-name-test
  (testing "handles bucket with nil name"
    (let [bucket {:value "data" :errors [] :id "test-id" :name nil :meta {}}]
      (is (nil? (spouts/drain-name bucket))
          "drain-name returns nil when bucket name is nil"))))

(deftest drain-name-custom-name-test
  (testing "extracts custom name from bucket"
    (let [custom-name "my-special-bucket"
          bucket {:value "data" :errors [] :id "test-id" :name custom-name :meta {}}]
      (is (= custom-name (spouts/drain-name bucket))
          "drain-name extracts custom name from bucket"))))

;;; drain-value

(deftest drain-result-extracts-result-test
  (testing "extracts complex result from bucket"
    (let [result {:user-id 123 :name "Alice" :roles [:admin :user]}
          bucket (bucket/grab result)]
      (is (= result (spouts/drain-value bucket))
          "drain-result extracts complex result from bucket"))))

(deftest drain-result-nil-result-test
  (testing "handles nil result"
    (let [bucket (bucket/grab nil)]
      (is (nil? (spouts/drain-value bucket))
          "drain-result returns nil when bucket result is nil"))))

(deftest drain-result-string-result-test
  (testing "extracts string result"
    (let [bucket (bucket/grab "hello world")]
      (is (= "hello world" (spouts/drain-value bucket))
          "drain-result extracts string result from bucket"))))

(deftest drain-result-from-error-bucket-test
  (testing "extracts result from error bucket"
    (let [ex (ex-info "Error occurred" {})
          bucket (bucket/grab "partial-result" :errors [{:exception ex :message (ex-message ex)} {:message "context"}])]
      (is (= "partial-result" (spouts/drain-value bucket))
          "drain-result extracts partial result from error bucket"))))

;;; drain-meta

(deftest drain-meta-extracts-meta-test
  (testing "extracts metadata from bucket"
    (let [meta-data {:user "alice" :timestamp 1234567890}
          bucket {:value "data" :errors [] :id "test-id" :name "test-bucket" :meta meta-data}]
      (is (= meta-data (spouts/drain-meta bucket))
          "drain-meta extracts metadata from bucket"))))

(deftest drain-meta-empty-meta-test
  (testing "handles empty metadata"
    (let [bucket (bucket/grab "data")]
      (is (= {} (spouts/drain-meta bucket))
          "drain-meta returns empty map for bucket with no metadata"))))

(deftest drain-meta-nil-meta-test
  (testing "handles bucket with nil metadata"
    (let [bucket {:value "data" :errors [] :id "test-id" :name "test-bucket" :meta nil}]
      (is (nil? (spouts/drain-meta bucket))
          "drain-meta returns nil when bucket metadata is nil"))))

(deftest drain-meta-complex-meta-test
  (testing "extracts complex metadata structures"
    (let [meta-data {:user {:name "bob" :id 42}
                     :context {:environment "production" :region "us-east"}
                     :tags ["important" "critical"]
                     :version "1.2.3"}
          bucket {:value "data" :errors [] :id "test-id" :name "test-bucket" :meta meta-data}]
      (is (= meta-data (spouts/drain-meta bucket)))
      (is (= "bob" (get-in (spouts/drain-meta bucket) [:user :name])))
      (is (= "production" (get-in (spouts/drain-meta bucket) [:context :environment])))
      (is (= 2 (count (:tags (spouts/drain-meta bucket))))
          "drain-meta extracts complex nested metadata structures"))))

;;; drain-logs

(deftest drain-logs-extracts-logs-test
  (testing "extracts logs from bucket"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Test log"}
                {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Debug info"}]
          bucket {:value "data" :errors [] :logs logs}]
      (is (= logs (spouts/drain-logs bucket))
          "drain-logs extracts logs from bucket"))))

(deftest drain-logs-empty-logs-test
  (testing "handles empty logs"
    (let [bucket (bucket/grab "data")]
      (is (= [] (spouts/drain-logs bucket))
          "drain-logs returns empty vector for bucket with no logs"))))

(deftest drain-logs-nil-logs-test
  (testing "handles nil bucket logs"
    (let [bucket {:value "data" :errors [] :logs nil}]
      (is (nil? (spouts/drain-logs bucket))
          "drain-logs returns nil when bucket logs is nil"))))

(deftest drain-logs-complex-logs-test
  (testing "extracts complex log structures"
    (let [logs [{:depth 0 :time 1000 :level :info :value "Start"}
                {:depth 1 :time 1500 :level :debug :value "Processing user 123"}
                {:depth 2 :time 1600 :level :warn :value "Cache miss"}
                {:depth 1 :time 1700 :level :info :value "Completed"}]
          bucket (bucket/grab {:status "success"} :logs logs)]
      (is (= 4 (count (spouts/drain-logs bucket))))
      (is (= :warn (:level (nth (spouts/drain-logs bucket) 2))))
      (is (= "Cache miss" (:value (nth (spouts/drain-logs bucket) 2)))
          "drain-logs extracts complex log structures with all fields"))))

;;; drain-errors

(deftest drain-errors-extracts-entries-test
  (testing "extracts normalized error entries"
    (let [ex (ex-info "Test error" {:code 500})
          bucket (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "context"}])]
      (is (= [{:kind :reported :exception ex :message "Test error"} {:kind :reported :message "context"}]
             (spouts/drain-errors bucket))))))

(deftest drain-errors-no-error-test
  (testing "a bucket with no errors has an empty vector"
    (is (= [] (spouts/drain-errors (bucket/grab "data"))))))

(deftest drain-errors-map-and-nil-entries-test
  (testing "maps are kept, nil becomes an empty entry"
    (is (= [{:kind :reported :message "m" :code 1} {:kind :reported}]
           (spouts/drain-errors (bucket/grab nil :errors [{:message "m" :code 1} nil]))))))

;;; drain-timestamp

(deftest drain-timestamp-extracts-timestamp-test
  (testing "extracts timestamp from bucket ULID"
    (let [before (.toEpochMilli (java.time.Instant/now))
          bucket (bucket/grab "data")
          timestamp (spouts/drain-timestamp bucket)
          after (.toEpochMilli (java.time.Instant/now))]
      (is (int? timestamp))
      (is (>= timestamp before))
      (is (<= timestamp after)
          "drain-timestamp extracts timestamp from bucket ULID within expected time range"))))

(deftest drain-timestamp-different-buckets-test
  (testing "different buckets created at different times have different timestamps"
    (let [bucket1 (bucket/grab "data1")
          ts1 (spouts/drain-timestamp bucket1)]
      (Thread/sleep 10)
      (let [bucket2 (bucket/grab "data2")
            ts2 (spouts/drain-timestamp bucket2)]
        (is (not= ts1 ts2))
        (is (< ts1 ts2)
            "timestamps from buckets created at different times are different and ordered")))))

(deftest drain-timestamp-ulid-format-test
  (testing "timestamp can be extracted from ULID format"
    (let [bucket (bucket/grab "test-data")
          ulid-id (:id bucket)
          timestamp (spouts/drain-timestamp bucket)]
      (is (string? ulid-id))
      (is (= 26 (count ulid-id)))
      (is (int? timestamp))
      (let [now (.toEpochMilli (java.time.Instant/now))
            diff-ms (- now timestamp)]
        (is (< diff-ms 1000)
            "drain-timestamp extracts valid timestamp from 26-character ULID format")))))
