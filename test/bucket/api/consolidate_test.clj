(ns bucket.api.consolidate-test
  "Bucket/consolidate - flatten nested Buckets."
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(deftest consolidate-flattens-nested-bucket
  (testing "consolidate extracts inner bucket value"
    (let [bucket-one (bucket/grab 42)
          bucket-two (bucket/grab bucket-one)
          consolidated (bucket/consolidate bucket-two)]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 42
              :errors []
              :logs []}
             bucket-one))
      (is (= {:id (:id bucket-two)
              :meta {}
              :value bucket-one
              :errors []
              :logs []}
             bucket-two))
      (is (= {:id (:id bucket-two)
              :meta {}
              :value 42
              :errors []
              :logs []}
             consolidated)
          "consolidate flattens nested bucket to extract inner value"))))

(deftest consolidate-merges-logs
  (testing "consolidate merges outer and inner logs"
    (let [outer {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Outer"}
          inner {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Inner"}
          bucket-one (bucket/grab :ok :logs [inner])
          bucket-two (bucket/grab bucket-one :logs [outer])
          consolidated (bucket/consolidate bucket-two)]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value :ok
              :errors []
              :logs [inner]}
             bucket-one))
      (is (= {:id (:id bucket-two)
              :meta {}
              :value bucket-one
              :errors []
              :logs [outer]}
             bucket-two))
      (is (= {:id (:id bucket-two)
              :meta {}
              :value :ok
              :errors []
              :logs [outer inner]}
             consolidated)
          "consolidate merges logs from outer and inner buckets"))))

(deftest consolidate-propagates-errors
  (testing "consolidate propagates inner bucket errors"
    (let [ex (RuntimeException. "err")
          bucket-one (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "ctx"}])
          bucket-two (bucket/grab bucket-one)
          consolidated (bucket/consolidate bucket-two)]
      (is (= {:id (:id bucket-two)
              :meta {}
              :value nil
              :errors [{:kind :reported :exception ex :message (ex-message ex)} {:kind :reported :message "ctx"}]
              :logs []}
             consolidated)
          "consolidate extracts and propagates error from inner bucket"))))

(deftest consolidate-metadata-behavior
  (testing "consolidate preserves outer bucket metadata when only outer has metadata"
    (let [bucket-one (bucket/grab 42)
          bucket-two (bucket/grab bucket-one :meta {:outer :data :level :shallow})
          consolidated (bucket/consolidate bucket-two)]
      (is (= {}
             (:meta bucket-one))
          "inner bucket has no metadata")
      (is (= {:outer :data :level :shallow}
             (:meta bucket-two))
          "outer bucket has metadata")
      (is (= {:outer :data :level :shallow}
             (:meta consolidated))
          "consolidate preserves outer bucket metadata")))

  (testing "consolidate uses outer metadata when both buckets have metadata"
    (let [bucket-one (bucket/grab 42 :meta {:inner :data :source :db})
          bucket-two (bucket/grab bucket-one :meta {:outer :data :source :api})
          consolidated (bucket/consolidate bucket-two)]
      (is (= {:inner :data :source :db}
             (:meta bucket-one))
          "inner bucket has its own metadata")
      (is (= {:outer :data :source :api}
             (:meta bucket-two))
          "outer bucket has different metadata")
      (is (= {:outer :data :inner :data :source :db}
             (:meta consolidated))
          "by default meta is merged, the inner bucket winning on conflicts")
      (is (= {:outer :data :source :api}
             (:meta (bucket/consolidate bucket-two :meta-fn (fn [outer _] outer))))
          ":meta-fn is called with the outer meta, then the inner"))))

(deftest consolidate-non-bucket-value
  (testing "a value that is not a bucket fails the result instead of producing a malformed bucket"
    (let [b (bucket/grab {:a 1} :name "n")
          res (bucket/consolidate b)]
      (is (bucket/failed? res))
      (is (re-find #"consolidate: the value is clojure.lang.PersistentArrayMap, not a bucket, so there is nothing to flatten" (:message (first (:errors res)))))
      (is (= (:id b) (:id res)))
      (is (= "n" (:name res)))
      (is (nil? (:value res))))))
