(ns bucket.api.grab-test
  "Bucket/grab - unit constructor for Bucket values."
  (:require [bucket :as bucket]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]
            [test-helpers :as th])
  (:import [java.time Instant]))

(deftest grab-wraps-values-test
  (testing "simple value wrapping"
    (let [grabbed-bucket (bucket/grab 42)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value 42
              :errors []
              :logs []}
             grabbed-bucket))))

  (testing "string value wrapping"
    (let [grabbed-bucket (bucket/grab "hello world")]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value "hello world"
              :errors []
              :logs []}
             grabbed-bucket))))

  (testing "complex data structure wrapping"
    (let [input {:user-id 123 :name "Alice" :roles [:admin :user]}
          grabbed-bucket (bucket/grab input)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value {:user-id 123
                       :name "Alice"
                       :roles [:admin :user]}
              :errors []
              :logs []}
             grabbed-bucket))))

  (testing "function value wrapping (by reference)"
    (let [add-one (fn [x] (inc x))
          grabbed-bucket (bucket/grab add-one)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value add-one
              :errors []
              :logs []}
             grabbed-bucket))
      (is (fn? (:value grabbed-bucket))))))

(deftest grab-with-logs-test
  (testing "single log entry"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "User authenticated"}
          grabbed-bucket (bucket/grab "user-token-xyz" :logs [log])]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value "user-token-xyz"
              :errors []
              :logs [log]}
             grabbed-bucket))))

  (testing "multiple logs"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Starting process"}
                {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Validating input"}]
          grabbed-bucket (bucket/grab {:status "ok"} :logs logs)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value {:status "ok"}
              :errors []
              :logs logs}
             grabbed-bucket))))

  (testing "empty logs"
    (let [grabbed-bucket (bucket/grab "data")]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value "data"
              :errors []
              :logs []}
             grabbed-bucket)))))

(deftest grab-preserves-nil-values-test
  (testing "nil as value"
    (let [grabbed-bucket (bucket/grab nil)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors []
              :logs []}
             grabbed-bucket))))

  (testing "nil with logs"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "No data found"}
          grabbed-bucket (bucket/grab nil :logs [log])]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors []
              :logs [log]}
             grabbed-bucket)))))

(deftest grab-no-args-test
  (testing "no arguments at all"
    (let [grabbed-bucket (bucket/grab)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors []
              :logs []}
             grabbed-bucket)))))

(deftest grab-with-explicit-error-test
  (testing "value + logs + error creates a fail bucket"
    (let [ts (Instant/parse "2024-01-15T10:30:00Z")
          log [{:depth 0 :time ts :level :info :value "prep"}]
          ex (ex-info "boom" {:k :v})
          grabbed-bucket (bucket/grab nil :logs log :errors [{:exception ex :message (ex-message ex)} {:message "ctx"}])]
      (th/assert-error grabbed-bucket)
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors [{:kind :reported :exception ex :message (ex-message ex)} {:kind :reported :message "ctx"}]
              :logs log}
             grabbed-bucket)))))

(deftest grab-with-metadata-test
  (testing "simple metadata"
    (let [grabbed-bucket (bucket/grab 42 :meta {:source :api :version 1})]
      (th/assert-no-error grabbed-bucket)
      (is (= {:source :api :version 1}
             (:meta grabbed-bucket))
          "bucket should contain specified metadata")))

  (testing "metadata with logs"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Processing"}
          grabbed-bucket (bucket/grab "data" :logs [log] :meta {:user "alice" :request-id "xyz-123"})]
      (th/assert-no-error grabbed-bucket)
      (is (= {:user "alice" :request-id "xyz-123"}
             (:meta grabbed-bucket))
          "metadata should be preserved alongside logs"))))

(deftest grab-rejects-unknown-options-test
  (testing "a misspelled option throws and suggests the intended key"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :nmae \(:nmae -> did you mean :name\?\)"
                          (misusing (fn [] (bucket/grab "data" :nmae "my-bucket")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :errors\?"
                          (misusing (fn [] (bucket/grab nil :error ["x"]))))))
  (testing "options after the value must come in pairs"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab: options must come in key/value pairs, got 1 argument: :done\. Is a key or a value missing\? The first argument is always the value"
                          (misusing (fn [] (bucket/grab :status :done)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"write \(grab nil :errors"
                          (misusing (fn [] (bucket/grab :errors ["x"]))))))
  (testing "the value is positional, not a :value option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab: the value is the first argument, not a :value option"
                          (misusing (fn [] (bucket/grab 1 :value 2))))))
  (testing "malformed option values throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":meta must be a map"
                          (misusing (fn [] (bucket/grab 1 :meta [:a])))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":errors must be a vector"
                          (misusing (fn [] (bucket/grab 1 :errors (Exception. "bare"))))))))

(deftest grab-name-only-when-given-test
  (testing "no :name key unless a name is given"
    (is (not (contains? (bucket/grab 1) :name)))
    (is (not (contains? (bucket/grab 1 :name nil) :name)))
    (is (= "job" (:name (bucket/grab 1 :name "job"))))))

(deftest grab-errors-normalized-test
  (testing "errors are normalized into entry maps and any entry means failed"
    (let [ex (ex-info "boom" {})]
      (is (= [{:kind :reported :exception ex :message "boom"} {:kind :reported :message "msg"} {:kind :reported :code 1} {:kind :reported}]
             (:errors (bucket/grab nil :errors [ex "msg" {:code 1} nil]))))
      (is (bucket/failed? (bucket/grab nil :errors [nil])))
      (is (not (bucket/failed? (bucket/grab nil :errors [])))))))

(deftest grab-first-argument-is-always-the-value-test
  (testing "a keyword that is also an option name is still the value"
    (is (= :meta (:value (bucket/grab :meta))))
    (is (= :errors (:value (bucket/grab :errors :meta {:a 1}))))
    (is (= {:a 1} (:meta (bucket/grab :errors :meta {:a 1}))))))

(deftest grab-keyword-value-with-options-test
  (testing "(grab :meta :meta {...}) holds :meta with that meta; no :value needed"
    (let [grabbed (bucket/grab :meta :meta {:a :b})]
      (is (= :meta (:value grabbed)))
      (is (= {:a :b} (:meta grabbed)))))
  (testing "a :value keyword in front shifts everything and is reported clearly"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab: options must come in key/value pairs, got 3 arguments: :meta :meta <value>"
                          (misusing (fn [] (bucket/grab :value :meta :meta {:a :b})))))))

(deftest grab-rejects-a-lone-map-after-the-value-test
  (testing "(grab :meta {...}) explains how to write the meta"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"grab: options after the value come in key/value pairs, got one map after :meta\. .*\(grab nil :meta \{\.\.\.\}\)"
                          (misusing (fn [] (bucket/grab :meta {:a :b}))))))
  (testing "a map as the only argument is still the value"
    (is (= {:a :b} (:value (bucket/grab {:a :b}))))))
