(ns bucket.spouts.collect-errors-test
  "Tests for bucket spouts collect-errors function."
  (:require [bucket :as bucket]
            [bucket.spouts.reserve :as spouts]
            [clojure.test :refer [deftest is testing]]))

(deftest collect-errors-from-multiple-buckets-test
  (testing "collects every error entry, tagged with the bucket it came from"
    (let [ex1 (ex-info "Error 1" {})
          ex2 (ex-info "Error 2" {})
          b1 (bucket/grab nil :errors [{:exception ex1 :message (ex-message ex1)} {:message "context1"}])
          b2 (bucket/grab nil :errors [{:message "message-only"}])
          b3 (bucket/grab nil :errors [ex2])
          errors (spouts/collect-errors [(bucket/grab "success") b1 b2 (bucket/grab "ok") b3])]
      (is (= [{:kind :reported :exception ex1 :message "Error 1" :bucket (:id b1)}
              {:kind :reported :message "context1" :bucket (:id b1)}
              {:kind :reported :message "message-only" :bucket (:id b2)}
              {:kind :reported :exception ex2 :message "Error 2" :bucket (:id b3)}]
             errors)))))

(deftest collect-errors-keeps-existing-origin-test
  (testing "entries that already record a :bucket keep it"
    (let [inner (bucket/grab nil :errors [{:message "inner"}])
          g (bucket/gather [inner])
          errors (spouts/collect-errors [g])]
      (is (= [(:id inner)] (map :bucket errors))))))

(deftest collect-errors-no-errors-test
  (testing "handles buckets with no errors"
    (is (= [] (spouts/collect-errors [(bucket/grab "success1") (bucket/grab {:status "ok"})])))))

(deftest collect-errors-empty-sequence-test
  (testing "handles empty bucket sequence"
    (is (= [] (spouts/collect-errors [])))))

(deftest collect-errors-nil-entry-test
  (testing "an error with no details still counts"
    (let [b (bucket/grab nil :errors [nil])]
      (is (= [{:kind :reported :bucket (:id b)}] (spouts/collect-errors [b]))))))
