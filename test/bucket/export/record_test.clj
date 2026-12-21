(ns bucket.export.record-test
  "Tests of bucket.export.record, a bucket's entries and errors as export
   records, one deftest per function: the standard calls first, then the edge
   cases."
  (:require [bucket :as bucket]
            [bucket.export.record :as record]
            [bucket.export.span :as span]
            [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]))

(def ^:private job
  (bucket/grab 1 :name "job"
               :logs [{:depth 0 :time 100 :level :info :value "--> f" :call {:event :enter :fn "f"}}
                      {:depth 4 :time 110 :level :info :value "args: [1]" :bucket "other"}
                      {:depth 0 :time 120 :level :info :value "<-- f" :call {:event :exit :fn "f"}}]
               :errors [{:message "bad" :data {:card (secret/mark "4242")}}]))

(deftest bucket-sink?
  (testing "standard: a bucket"
    (is (true? (@#'record/bucket-sink? job))))
  (testing "edge: a vector, or nil"
    (is (false? (@#'record/bucket-sink? [])))
    (is (false? (@#'record/bucket-sink? nil)))))

(deftest identity-of
  (testing "standard: id and name"
    (is (= {:id (:id job) :name "job"} (record/identity-of job))))
  (testing "edge: no :name without one"
    (let [unnamed (bucket/grab 1)]
      (is (= {:id (:id unnamed)} (record/identity-of unnamed)) "no :name without one")))
  (testing "edge: a bare vector has none"
    (is (nil? (record/identity-of [])))))

(deftest walk-of
  (testing "standard: the bucket's spans"
    (is (= (span/trace-id (:id job)) (:trace-id (record/walk-of job 0)))))
  (testing "edge: a bare vector has no trace"
    (is (nil? (record/walk-of [] 0)) "a bare vector has no trace")))

(deftest redacted-text
  (testing "standard: EDN text, secrets redacted"
    (is (= "{:card <redacted>}" (@#'record/redacted-text {:card (secret/mark "4242")})))))

(deftest error-fields
  (testing "standard: a message"
    (is (= {:message "bad" :kind :reported} (record/error-fields {:kind :reported :message "bad"}))))
  (testing "standard: data is redacted EDN text"
    (is (= {:message "bad" :data "{:card <redacted>}" :kind :reported}
           (record/error-fields {:kind :reported :message "bad" :data {:card (secret/mark "4242")}}))))
  (testing "standard: an exception: its class, message, stack trace and ex-data"
    (let [fields (record/error-fields {:kind :thrown :exception (ex-info "boom" {:sku "kiwi"}) :message "boom"})]
      (is (= ["clojure.lang.ExceptionInfo" "boom" "{:sku \"kiwi\"}"]
             ((juxt :type :message :ex-data) fields)))
      (is (re-find #"ExceptionInfo: boom" (:stack-trace fields)))))
  (testing "standard: the entry's kind"
    (is (= {:message "bad" :kind :misuse} (record/error-fields {:kind :misuse :message "bad"})))))

(deftest with-place
  (testing "standard: the bucket, trace and span added"
    (is (= {:x 1 :bucket {:id "b"} :trace-id "t" :span-id "s"}
           (@#'record/with-place {:x 1} {:id "b"} "t" "s"))))
  (testing "edge: none: nothing added"
    (is (= {:x 1} (@#'record/with-place {:x 1} nil nil nil)))))

(deftest log-records
  (let [walked (record/walk-of job 0)
        [enter args] (record/log-records job 0)]
    (testing "standard: one record per entry, in its span, with the bucket's identity"
      (is (= {:time 100 :level :info :message "--> f" :depth 0
              :call {:event :enter :fn "f"}
              :bucket {:id (:id job) :name "job"}
              :trace-id (:trace-id walked)
              :span-id (:span-id (first (:calls walked)))}
             enter))
      (is (= "other" (:source args)) "an entry from another bucket says so")))
  (testing "edge: a bare vector: no bucket, no trace"
    (is (= [{:time 5 :level :info :message "x" :depth 0}]
           (record/log-records [{:depth 0 :time 5 :level :info :value "x"}] 0)))))

(deftest error-records
  (testing "standard: errors get the export's time, belong to the root span, data redacted"
    (let [[failure] (record/error-records job 999)]
      (is (= [999 :error "bad"] ((juxt :time :level :message) failure)) "errors get the export's time")
      (is (= "{:card <redacted>}" (get-in failure [:error :data])))
      (is (= (get-in (record/walk-of job 0) [:root :span-id]) (:span-id failure)) "they belong to the root span"))))
