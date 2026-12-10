(ns bucket.api.stir-in-test
  "Bucket/stir-in - apply pure function to value."
  (:require [bucket :as bucket]
            [bucket.core.step]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(deftest stir-in-value-transformation-test
  (testing "numeric transformation"
    (let [bucket-one (bucket/grab 10)
          times-2 (fn [x] (* x 2))
          stirred-bucket (bucket/stir-in bucket-one times-2)]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 10
              :errors []
              :logs []}
             bucket-one))
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 20
              :errors []
              :logs []}
             stirred-bucket))))

  (testing "string length"
    (let [bucket-one (bucket/grab "hello world")
          stirred-bucket (bucket/stir-in bucket-one count)]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value "hello world"
              :errors []
              :logs []}
             bucket-one))
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 11
              :errors []
              :logs []}
             stirred-bucket))))

  (testing "logs preserved"
    (let [logs [{:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Data loaded"}]
          bucket-one (bucket/grab "hi" :logs logs)
          stirred-bucket (bucket/stir-in bucket-one count)]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value "hi"
              :errors []
              :logs logs}
             bucket-one))
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 2
              :errors []
              :logs logs}
             stirred-bucket))))

  (testing "error short-circuit"
    (let [ioe (java.io.IOException. "fail")
          err (bucket/grab nil :errors [{:exception ioe :message (ex-message ioe)} {:message "Failed"}])
          result (bucket/stir-in err inc)]
      (is (= err (assoc result :logs [])))
      (is (= ["skipped stir-in clojure.core/inc: the bucket has 2 errors"] (map :value (:logs result))))
      (is (= err (binding [bucket.core.step/*log-skips?* false] (bucket/stir-in err inc)))))))

(deftest stir-in-metadata-behavior
  (testing "metadata preserved from input bucket"
    (let [bucket-one (bucket/grab 10 :meta {:source :api :version 1})
          times-2 (fn [x] (* x 2))
          stirred-bucket (bucket/stir-in bucket-one times-2)]
      (is (= {:source :api :version 1}
             (:meta bucket-one))
          "original bucket should have metadata")
      (is (= {:source :api :version 1}
             (:meta stirred-bucket))
          "stir-in preserves input bucket metadata")))

  (testing "metadata preserved when input has metadata but pure function doesn't affect it"
    (let [logs [{:indent 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Data loaded"}]
          bucket-one (bucket/grab "hello" :logs logs  :meta {:user "alice" :session-id "xyz"})
          stirred-bucket (bucket/stir-in bucket-one count)]
      (is (= {:user "alice" :session-id "xyz"}
             (:meta stirred-bucket))
          "metadata persists through stir-in with logs"))))

(deftest stir-in-catches-exceptions-test
  (testing "an exception becomes an error instead of escaping"
    (let [b (bucket/grab "abc" :name "parse" :meta {:k 1})
          res (-> b
                  (bucket/stir-in parse-long)
                  (bucket/stir-in inc))]
      (is (bucket/failed? res))
      (is (= 1 (count (:errors res))) "later steps are skipped, not run on nil")
      (is (instance? Exception (:exception (first (:errors res)))))
      (is (nil? (:value res)))
      (is (= [(:id b) "parse" {:k 1}] [(:id res) (:name res) (:meta res)])))))
