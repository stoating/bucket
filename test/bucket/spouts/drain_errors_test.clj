(ns bucket.spouts.drain-errors-test
  "Tests for bucket spouts drain-errors function."
  (:require [clojure.test :refer [deftest is testing]]
            [bucket :as bucket]
            [bucket.spouts :as spouts]))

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
