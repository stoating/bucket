(ns bucket.api.bucketize-test
  "Bucket/bucketize - convert a plain function to operate on Buckets."
  (:require [bucket :as bucket]
            [clojure.string :as s]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(deftest bucketize-creates-bucketized-fns
  (let [bucketized-inc (bucket/bucketize inc)
        bucket-one (bucket/grab 10)
        result (bucketized-inc bucket-one)]
    (is (= {:id (:id bucket-one)
            :meta {}
            :value 10
            :errors []
            :logs []}
           bucket-one))
    (is (= {:id (:id bucket-one)
            :meta {}
            :value 11
            :errors []
            :logs []}
           result))))

(deftest bucketize-preserves-logs
  (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Processing"}]
        bucketized-upper-case (bucket/bucketize s/upper-case)
        bucket-one (bucket/grab "hello" :logs logs)
        result (bucketized-upper-case bucket-one)]
    (is (= {:id (:id bucket-one)
            :meta {}
            :value "hello"
            :errors []
            :logs logs}
           bucket-one))
    (is (= {:id (:id bucket-one)
            :meta {}
            :value "HELLO"
            :errors []
            :logs logs}
           result))))

(defn- times-2 [x] (* x 2))

(deftest bucketize-propagates-errors
  (let [bucketized (bucket/bucketize times-2)
        err (bucket/grab nil :errors [(RuntimeException. "boom") "ctx"])
        result (bucketized err)]
    (is (= err (assoc result :logs [])))
    (is (= [[:warning "skipped bucketize bucket.api.bucketize-test/times-2: the bucket has 2 errors"]]
           (map (juxt :level :value) (:logs result))))
    (is (= [:skip] (map :kind (:logs result))))))

(deftest bucketize-metadata-behavior
  (testing "metadata preserved when input bucket has metadata"
    (let [bucketized-inc (bucket/bucketize inc)
          bucket-one (bucket/grab 10 :meta {:source :api :request-id "abc"})
          result (bucketized-inc bucket-one)]
      (is (= {:source :api :request-id "abc"}
             (:meta bucket-one))
          "original bucket should have metadata")
      (is (= {:source :api :request-id "abc"}
             (:meta result))
          "bucketize preserves input bucket metadata")))

  (testing "metadata preserved with logs and complex data"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Processing"}]
          bucketized-upper-case (bucket/bucketize s/upper-case)
          bucket-one (bucket/grab "data" :logs logs  :meta {:user "charlie" :timestamp 1234567890})
          result (bucketized-upper-case bucket-one)]
      (is (= {:user "charlie" :timestamp 1234567890}
             (:meta result))
          "metadata persists through bucketized operations with logs"))))

(deftest bucketize-multiple-arguments
  (testing "a function of several arguments takes several buckets"
    (let [b1 (bucket/grab 1 :name "first" :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          res ((bucket/bucketize +) b1 b2)]
      (is (= 3 (:value res)))
      (is (= (:id b1) (:id res)) "the result continues the first bucket")
      (is (= "first" (:name res)))
      (is (= {:a 1 :b 2} (:meta res)))
      (is (= {:a 1} (:meta ((bucket/bucketize + :meta-fn (fn [m & _] m)) b1 b2)))))))

(deftest bucketize-failures
  (testing "exceptions become errors"
    (let [res ((bucket/bucketize /) (bucket/grab 1) (bucket/grab 0))]
      (is (bucket/failed? res))
      (is (= "Divide by zero" (:message (first (:errors res)))))))
  (testing "a failed argument short-circuits with all argument errors"
    (let [called (atom false)
          res ((bucket/bucketize (fn [& _] (reset! called true)))
               (bucket/grab nil :errors ["a"]) (bucket/grab nil :errors ["b"]))]
      (is (false? @called))
      (is (= ["a" "b"] (map :message (:errors res))))
      (is (nil? (:value res)))))
  (testing "no tracing logs are added (that is what wrap is for)"
    (is (= [] (:logs ((bucket/bucketize inc) (bucket/grab 1))))))
  (testing "non-bucket arguments throw when :grab-if refuses them"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bucketize: argument 1 is not a bucket .*or pass a :grab-if that accepts them"
                          ((bucket/bucketize inc :grab-if (constantly false)) 1)))))

(deftest bucketize-grab-if
  (is (= 3 (:value ((bucket/bucketize +) 1 (bucket/grab 2)))) "plain values are grabbed by default")
  (is (= [] (:logs ((bucket/bucketize +) 1 2))) "still no tracing")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"argument 1 is not a bucket"
                        ((bucket/bucketize + :grab-if (constantly false)) 1)))
  (is (= [true] (:value ((bucket/bucketize (comp vector bucket/bucket?) :grab-if (constantly true)) (bucket/grab 1))))))

(deftest bucketize-fail-fast
  (testing "only the first failed argument's errors, and no skip warning"
    (let [add (bucket/bucketize + :fail-fast? true)
          result (add (bucket/grab nil :errors ["a failed"]) (bucket/grab nil :errors ["b failed"]))]
      (is (= ["a failed"] (map :message (:errors result))))
      (is (empty? (:logs result)))))
  (testing "plain values are still grabbed"
    (is (= 3 (:value ((bucket/bucketize + :fail-fast? true) 1 2)))))
  (testing "can't be combined with :meta-fn"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be combined with :meta-fn"
                          (bucket/bucketize + :fail-fast? true :meta-fn merge)))))

(deftest bucketize-throw-if
  (let [boom (fn [kind] (throw (ex-info "boom" {:kind kind})))]
    (testing "by default the exception is the error"
      (is (bucket/failed? ((bucket/bucketize boom) :minor))))
    (testing "any? lets it through, as the generic lift does"
      (is (thrown? clojure.lang.ExceptionInfo ((bucket/bucketize boom :throw-if any?) :minor))))
    (testing ":throw-if lets through what pred accepts"
      (let [lifted (bucket/bucketize boom :throw-if (fn [e] (= :fatal (:kind (ex-data e)))))]
        (is (thrown? clojure.lang.ExceptionInfo (lifted :fatal)))
        (is (bucket/failed? (lifted :minor)))))
    (testing "the same with :fail-fast?"
      (is (thrown? clojure.lang.ExceptionInfo ((bucket/bucketize boom :throw-if any? :fail-fast? true) :minor))))))
