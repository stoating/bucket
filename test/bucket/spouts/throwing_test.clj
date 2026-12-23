(ns bucket.spouts.throwing-test
  "Tests of bucket.spouts.throwing, the throw functions, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.spouts.throwing :as throwing]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(def ^:private failed
  (bucket/fail (bucket/grab 1) "the tag already exists"))

(deftest throw-when
  (testing "standard: (throw-when) never throws"
    (is (nil? ((throwing/throw-when) failed)))
    (is (nil? ((throwing/throw-when) (bucket/grab nil)))))
  (testing "standard: :error throws for a bucket with errors, not for a nil value"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: the bucket failed: the tag already exists"
                          ((throwing/throw-when :error) failed)))
    (is (nil? ((throwing/throw-when :error) (bucket/grab nil)))))
  (testing "standard: :nil throws for a nil value, not for errors beside a value"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: the bucket's value is nil"
                          ((throwing/throw-when :nil) (bucket/grab nil))))
    (is (nil? ((throwing/throw-when :nil) (assoc failed :value 1)))))
  (testing "standard: :error-or-nil throws for either, the errors first"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: the bucket's value is nil"
                          ((throwing/throw-when :error-or-nil) (bucket/grab nil))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: the bucket failed"
                          ((throwing/throw-when :error-or-nil) (bucket/fail (bucket/grab nil) "boom"))))
    (is (nil? ((throwing/throw-when :error-or-nil) (bucket/grab 1)))))
  (testing "edge: anything else is misuse"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spouts/throw-when: invalid :when :always"
                          (misusing (fn [] (throwing/throw-when :always)))))))

(deftest failed-error
  (testing "standard: describes the errors, and carries the bucket's id"
    (let [job (bucket/fail (bucket/grab nil) "boom")
          e (throwing/failed-error job)]
      (is (= "spill: the bucket failed: boom" (ex-message e)))
      (is (= (:id job) (:id (ex-data e))))))
  (testing "edge: what looks like a secret in a message is redacted"
    (let [e (throwing/failed-error (bucket/fail (bucket/grab nil) "push to https://me:hunter2@example.com failed"))]
      (is (not (.contains (ex-message e) "hunter2"))))))

(deftest nil-value-error
  (testing "standard: says the value is nil, and carries the bucket's id"
    (let [job (bucket/grab nil)
          e (throwing/nil-value-error job)]
      (is (= "spill: the bucket's value is nil" (ex-message e)))
      (is (= (:id job) (:id (ex-data e)))))))
