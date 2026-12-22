(ns bucket-test
  "Tests of bucket, the front door, one deftest per function: the standard
   calls first, then the edge cases. The parts behind each are tested in
   bucket/."
  (:refer-clojure :exclude [print])
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.monad :as bucket-monad]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [monad]
            [schema-check :refer [misusing]]
            [test-helpers :as th :refer [printed]])
  (:import [java.time Instant]))

(defn- never-called [_] (bucket/grab :never))

(defn- twice [x] (bucket/grab (* 2 (or x 0)) :logs (log/log [] "doubled")))

(defn- times-2 [x] (* x 2))

(defn- adult? [age] (>= age 18))

(s/def ::age int?)

(s/def ::name string?)

(s/def ::user (s/keys :req-un [::name ::age]))

(defn- at [s] (Instant/parse s))

(def l1 {:depth 0 :time (at "2024-01-15T10:30:00Z") :level :info :value "A"})

(def l2 {:depth 0 :time (at "2024-01-15T10:30:01Z") :level :info :value "B"})

(defn- even-only
  "A step that records each item it sees in `seen` and fails on odd ones."
  [seen x]
  (swap! seen conj x)
  (if (odd? x)
    (bucket/grab nil :errors [(str x " is odd")])
    (bucket/grab x)))

(defn check-password [user pw] (and (= user "ann") (= pw "hunter2")))

(defn- total [xs] (reduce + xs))

(defn- report [xs] (let [t (total xs)] (println "total" t) t))

(deftest bucket?
  (testing "standard: a bucket"
    (is (true? (bucket/bucket? (bucket/grab 1)))))
  (testing "edge: a map missing a key, or anything else"
    (is (false? (bucket/bucket? (dissoc (bucket/grab 1) :logs))))
    (is (false? (bucket/bucket? 1)))
    (is (false? (bucket/bucket? nil)))))

(deftest failed?
  (testing "standard: a bucket with errors has failed"
    (is (true? (bucket/failed? (bucket/grab nil :errors ["bad"]))))
    (is (false? (bucket/failed? (bucket/grab 1)))))
  (testing "edge: a nil value alone isn't a failure"
    (is (false? (bucket/failed? (bucket/grab nil))))))

(deftest fail
  (testing "standard: errors added to the bucket, its value nil, its name kept"
    (let [b (bucket/fail (bucket/grab 1 :name "job") "bad")]
      (is (= [nil "job"] ((juxt :value :name) b)))
      (is (= [[:reported "bad"]] (map (juxt :kind :message) (:errors b))))))
  (testing "standard: several errors, appended"
    (is (= ["a" "b" "c"]
           (map :message (:errors (bucket/fail (bucket/grab nil :errors ["a"]) "b" "c"))))))
  (testing "edge: no errors: still failed, so the value isn't silently lost"
    (is (true? (bucket/failed? (bucket/fail (bucket/grab 1)))))))

(deftest pass
  (testing "standard: basic"
    (let [bucket-one (bucket/grab 5)
          result (bucket/pass bucket-one (fn [x] (bucket/grab (* x 2))))]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 5
              :errors []
              :logs []}
             bucket-one))
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 10
              :errors []
              :logs []}
             result)))
    (let [bucket-one (bucket/grab "hello")
          append-world (fn [s] (bucket/grab (str s " world")))
          to-upper (fn [s] (bucket/grab (.toUpperCase s)))
          result (-> bucket-one
                     (bucket/pass append-world)
                     (bucket/pass to-upper))]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value "hello"
              :errors []
              :logs []}
             bucket-one))
      (is (= {:id (:id bucket-one)
              :meta {}
              :value "HELLO WORLD"
              :errors []
              :logs []}
             result))))
  (testing "standard: logs"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Step1"}
          l2 {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Step2"}
          bucket-one (bucket/grab 1 :logs [l1])
          inc-with-log (fn [n] (bucket/grab (inc n) :logs [l2]))
          result (-> bucket-one
                     (bucket/pass inc-with-log))]
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 1
              :errors []
              :logs [l1]}
             bucket-one))
      (is (= {:id (:id bucket-one)
              :meta {}
              :value 2
              :errors []
              :logs [l1 l2]}
             result))))
  (testing "standard: metadata preserved when only input bucket has metadata"
    (let [bucket-one (bucket/grab 5 :meta {:source :db :query-id 123})
          result (bucket/pass bucket-one (fn [x] (bucket/grab (* x 2))))]
      (is (= {:source :db :query-id 123}
             (:meta bucket-one))
          "original bucket should have metadata")
      (is (= {:source :db :query-id 123}
             (:meta result))
          "pass preserves input bucket metadata")))
  (testing "standard: metadata from input bucket preserved even when function returns bucket with different metadata"
    (let [bucket-one (bucket/grab 10 :meta {:user "bob" :action "calculate"})
          with-meta-fn (fn [x] (bucket/grab (* x 2) :meta {:computed true :timestamp 9999}))
          result (bucket/pass bucket-one with-meta-fn)]
      (is (= {:user "bob" :action "calculate" :computed true :timestamp 9999}
             (:meta result))
          "by default pass merges the step's meta into the bucket's")
      (is (= {:user "bob" :action "calculate"}
             (:meta (bucket/pass bucket-one with-meta-fn :meta-fn (fn [mine _] mine))))
          ":meta-fn is called with the bucket's meta, then the step's")
      (is (= {:computed true :timestamp 9999}
             (:meta (bucket/pass bucket-one with-meta-fn :meta-fn (fn [_ theirs] theirs)))))
      (is (= {:keys 4}
             (:meta (bucket/pass bucket-one with-meta-fn :meta-fn (fn [a b] {:keys (count (merge a b))})))))))
  (testing "standard: metadata preserved through multiple passes"
    (let [bucket-one (bucket/grab 10 :meta {:session-id "xyz" :version 1})
          add-five (fn [x] (bucket/grab (+ x 5) :meta {:step :add}))
          times-two (fn [x] (bucket/grab (* x 2) :meta {:step :multiply}))
          result (-> bucket-one
                     (bucket/pass add-five)
                     (bucket/pass times-two))]
      (is (= {:session-id "xyz" :version 1 :step :multiply}
             (:meta result))
          "meta accumulates through the chain, later steps winning")))
  (testing "standard: every skipped step leaves a :warning"
    (let [res (-> (bucket/grab nil :errors ["boom"])
                  (bucket/pass (fn [x] (bucket/grab x)))
                  (bucket/pass (fn [x] (bucket/grab x))))]
      (is (= [:warning :warning] (map :level (:logs res))))))
  (testing "edge: errors"
    (let [ex (ex-info "Invalid" {})
          err (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "ctx"}])
          res (bucket/pass err never-called)]
      (is (= err (assoc res :logs [])))
      (is (= [[:warning "skipped pass bucket-test/never-called: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs res))))
      (is (= [:skip] (map :kind (:logs res))))))
  (testing "edge: a step returning a plain value fails the bucket with an explanation"
    (let [res (bucket/pass (bucket/grab 5 :name "job") (fn [x] (* x 2)))]
      (is (bucket/failed? res))
      (is (re-find #"returned java.lang.Long, not a bucket.*b/step" (:message (first (:errors res)))))
      (is (= "job" (:name res)))))
  (testing "edge: a step that throws fails the bucket with the exception"
    (let [res (bucket/pass (bucket/grab 5) (fn [_] (throw (ex-info "step blew up" {:k 1}))))]
      (is (= "step blew up" (:message (first (:errors res)))))
      (is (instance? clojure.lang.ExceptionInfo (:exception (first (:errors res)))))))
  (testing "edge: a message-only error short-circuits"
    (let [ran (atom false)]
      (bucket/pass (bucket/grab nil :errors ["validation failed"]) (fn [_] (reset! ran true) (bucket/grab 1)))
      (is (false? @ran))))
  (testing "edge: unknown options and bad strategies throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pass: unknown option :mta"
                          (misusing (fn [] (bucket/pass (bucket/grab 1) bucket/grab :mta :merge)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":meta-fn must be a function of the metas, got :collect"
                          (misusing (fn [] (bucket/pass (bucket/grab 1) bucket/grab :meta-fn :collect))))))
  (let [warned (bucket/grab 5 :errors [{:message "stale cache" :recoverable? true}])
        broken (bucket/grab nil :errors [{:message "db down"}])]
    (testing "edge: by default a failed bucket skips the step"
      (is (= 5 (:value (bucket/pass warned twice :continue-if (constantly false)))))
      (is (= ["stale cache"] (map :message (:errors (bucket/pass warned twice))))))
    (testing "edge: (constantly true) runs the step on the current value, keeping the errors"
      (let [res (bucket/pass warned twice :continue-if (constantly true))]
        (is (= 10 (:value res)))
        (is (= ["stale cache"] (map :message (:errors res))))
        (is (= ["doubled"] (map :value (:logs res)))))
      (let [res (bucket/pass broken (fn [_] (bucket/grab nil :errors ["also failed"])) :continue-if (constantly true))]
        (is (= ["db down" "also failed"] (map :message (:errors res))) "the step's errors are added")))
    (testing "edge: a predicate continues only when it accepts every error entry"
      (is (= 10 (:value (bucket/pass warned twice :continue-if (fn [error] (:recoverable? error))))))
      (let [res (bucket/pass broken twice :continue-if (fn [error] (:recoverable? error)))]
        (is (nil? (:value res)))
        (is (= ["skipped pass bucket-test/twice: the bucket has 1 error"] (map :value (:logs res)))))
      (let [mixed (bucket/grab 5 :errors [{:message "a" :recoverable? true} {:message "b"}])]
        (is (= 5 (:value (bucket/pass mixed twice :continue-if (fn [error] (:recoverable? error))))) "one error it refuses is enough to skip")))
    (testing "edge: a :continue-if that isn't a function throws"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"pass: :continue-if must be a function of one error entry, such as bucket.error/reported\?, got clojure.lang.PersistentVector"
                            (misusing (fn [] (bucket/pass warned twice :continue-if [:accept])))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :log-skip\?"
                            (misusing (fn [] (bucket/pass warned twice :log-skip? false))))))))

(deftest stir-in
  (testing "standard: numeric transformation"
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
  (testing "standard: string length"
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
  (testing "standard: logs preserved"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Data loaded"}]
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
  (testing "standard: metadata preserved from input bucket"
    (let [bucket-one (bucket/grab 10 :meta {:source :api :version 1})
          times-2 (fn [x] (* x 2))
          stirred-bucket (bucket/stir-in bucket-one times-2)]
      (is (= {:source :api :version 1}
             (:meta bucket-one))
          "original bucket should have metadata")
      (is (= {:source :api :version 1}
             (:meta stirred-bucket))
          "stir-in preserves input bucket metadata")))
  (testing "edge: error short-circuit"
    (let [ioe (java.io.IOException. "fail")
          err (bucket/grab nil :errors [{:exception ioe :message (ex-message ioe)} {:message "Failed"}])
          result (bucket/stir-in err inc)]
      (is (= err (assoc result :logs [])))
      (is (= ["skipped stir-in clojure.core/inc: the bucket has 2 errors"] (map :value (:logs result))))
      (is (= [[:skip "clojure.core/inc"]] (map (juxt :kind :fn) (:logs result))))))
  (testing "edge: metadata preserved when input has metadata but pure function doesn't affect it"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Data loaded"}]
          bucket-one (bucket/grab "hello" :logs logs  :meta {:user "alice" :session-id "xyz"})
          stirred-bucket (bucket/stir-in bucket-one count)]
      (is (= {:user "alice" :session-id "xyz"}
             (:meta stirred-bucket))
          "metadata persists through stir-in with logs")))
  (testing "edge: an exception becomes an error instead of escaping"
    (let [b (bucket/grab "abc" :name "parse" :meta {:k 1})
          res (-> b
                  (bucket/stir-in parse-long)
                  (bucket/stir-in inc))]
      (is (bucket/failed? res))
      (is (= 1 (count (:errors res))) "later steps are skipped, not run on nil")
      (is (instance? Exception (:exception (first (:errors res)))))
      (is (nil? (:value res)))
      (is (= [(:id b) "parse" {:k 1}] [(:id res) (:name res) (:meta res)])))))

(deftest consolidate
  (testing "standard: consolidate extracts inner bucket value"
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
          "consolidate flattens nested bucket to extract inner value")))
  (testing "standard: consolidate merges outer and inner logs"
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
          "consolidate merges logs from outer and inner buckets")))
  (testing "standard: consolidate preserves outer bucket metadata when only outer has metadata"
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
  (testing "standard: consolidate uses outer metadata when both buckets have metadata"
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
          ":meta-fn is called with the outer meta, then the inner")))
  (testing "edge: consolidate propagates inner bucket errors"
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
          "consolidate extracts and propagates error from inner bucket")))
  (testing "edge: a value that is not a bucket fails the result instead of producing a malformed bucket"
    (let [b (bucket/grab {:a 1} :name "n")
          res (bucket/consolidate b)]
      (is (bucket/failed? res))
      (is (re-find #"consolidate: the value is clojure.lang.PersistentArrayMap, not a bucket, so there is nothing to flatten" (:message (first (:errors res)))))
      (is (= (:id b) (:id res)))
      (is (= "n" (:name res)))
      (is (nil? (:value res))))))

(deftest step
  (testing "standard: a plain function made a step: its value, its printed lines as logs"
    (let [b ((bucket/step (fn [x] (println "doubling") (* 2 x))) 2)]
      (is (= 4 (:value b)))
      (is (= ["doubling"] (map :value (:logs b))))))
  (testing "standard: an exception becomes its error"
    (is (= ["boom"] (map :message (:errors ((bucket/step (fn [_] (throw (ex-info "boom" {})))) 1))))))
  (testing "edge: a bucket it returns is joined, so a step stays a step"
    (is (= 2 (:value ((bucket/step (fn [x] (bucket/grab (inc x)))) 1)))))
  (testing "edge: :capture-stdout? false lets the output through"
    (is (= "loud\n" (with-out-str ((bucket/step (fn [] (println "loud")) :capture-stdout? false))))))
  (testing "edge: :throw-if lets an exception propagate"
    (is (thrown? clojure.lang.ExceptionInfo ((bucket/step (fn [] (throw (ex-info "boom" {}))) :throw-if any?)))))
  (testing "edge: marked arguments reach f marked, unless :unwrap-secrets?"
    (is (false? (:value ((bucket/step check-password) "ann" (secret/mark "hunter2")))))
    (is (true? (:value ((bucket/step check-password :unwrap-secrets? true) "ann" (secret/mark "hunter2"))))))
  (testing "edge: unknown options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option" (misusing (fn [] (bucket/step inc :nope 1)))))))

(deftest trace
  (testing "standard: each call recorded around the step's own logs"
    (let [b ((bucket/trace (bucket/step inc) :fn-name "inc") 1)]
      (is (= 2 (:value b)))
      (is (= ["--> inc" "args: [1]" "returning: 2" "<-- inc"] (printed b)))))
  (testing "edge: a failed call has no returning: line"
    (let [b ((bucket/trace (fn [_] (bucket/grab nil :errors ["bad"])) :fn-name "f") 1)]
      (is (bucket/failed? b))
      (is (= ["--> f" "args: [1]" "<-- f"] (printed b))))))

(deftest bucketize
  (testing "standard: creates bucketized fns"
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
  (testing "standard: preserves logs"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Processing"}]
          bucketized-upper-case (bucket/bucketize str/upper-case)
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
  (testing "standard: metadata preserved when input bucket has metadata"
    (let [bucketized-inc (bucket/bucketize inc)
          bucket-one (bucket/grab 10 :meta {:source :api :request-id "abc"})
          result (bucketized-inc bucket-one)]
      (is (= {:source :api :request-id "abc"}
             (:meta bucket-one))
          "original bucket should have metadata")
      (is (= {:source :api :request-id "abc"}
             (:meta result))
          "bucketize preserves input bucket metadata")))
  (testing "standard: metadata preserved with logs and complex data"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Processing"}]
          bucketized-upper-case (bucket/bucketize str/upper-case)
          bucket-one (bucket/grab "data" :logs logs  :meta {:user "charlie" :timestamp 1234567890})
          result (bucketized-upper-case bucket-one)]
      (is (= {:user "charlie" :timestamp 1234567890}
             (:meta result))
          "metadata persists through bucketized operations with logs")))
  (testing "standard: a function of several arguments takes several buckets"
    (let [b1 (bucket/grab 1 :name "first" :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          res ((bucket/bucketize +) b1 b2)]
      (is (= 3 (:value res)))
      (is (= (:id b1) (:id res)) "the result continues the first bucket")
      (is (= "first" (:name res)))
      (is (= {:a 1 :b 2} (:meta res)))
      (is (= {:a 1} (:meta ((bucket/bucketize + :meta-fn (fn [m & _] m)) b1 b2))))))
  (testing "standard: grab if"
    (is (= 3 (:value ((bucket/bucketize +) 1 (bucket/grab 2)))) "plain values are grabbed by default")
    (is (= [] (:logs ((bucket/bucketize +) 1 2))) "still no tracing")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"argument 1 is not a bucket"
                          ((bucket/bucketize + :grab-if (constantly false)) 1)))
    (is (= [true] (:value ((bucket/bucketize (comp vector bucket/bucket?) :grab-if (constantly true)) (bucket/grab 1))))))
  (testing "standard: plain values are still grabbed"
    (is (= 3 (:value ((bucket/bucketize + :fail-fast? true) 1 2)))))
  (testing "standard: can't be combined with :meta-fn"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be combined with :meta-fn"
                          (bucket/bucketize + :fail-fast? true :meta-fn merge))))
  (let [boom (fn [kind] (throw (ex-info "boom" {:kind kind})))]
    (testing "edge: by default the exception is the error"
      (is (bucket/failed? ((bucket/bucketize boom) :minor))))
    (testing "standard: any? lets it through, as the generic lift does"
      (is (thrown? clojure.lang.ExceptionInfo ((bucket/bucketize boom :throw-if any?) :minor))))
    (testing "edge: :throw-if lets through what pred accepts"
      (let [lifted (bucket/bucketize boom :throw-if (fn [e] (= :fatal (:kind (ex-data e)))))]
        (is (thrown? clojure.lang.ExceptionInfo (lifted :fatal)))
        (is (bucket/failed? (lifted :minor)))))
    (testing "edge: the same with :fail-fast?"
      (is (thrown? clojure.lang.ExceptionInfo ((bucket/bucketize boom :throw-if any? :fail-fast? true) :minor)))))
  (testing "edge: propagates errors"
    (let [bucketized (bucket/bucketize times-2)
          err (bucket/grab nil :errors [(RuntimeException. "boom") "ctx"])
          result (bucketized err)]
      (is (= err (assoc result :logs [])))
      (is (= [[:warning "skipped bucketize bucket-test/times-2: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs result))))
      (is (= [:skip] (map :kind (:logs result))))))
  (testing "edge: exceptions become errors"
    (let [res ((bucket/bucketize /) (bucket/grab 1) (bucket/grab 0))]
      (is (bucket/failed? res))
      (is (= "Divide by zero" (:message (first (:errors res)))))))
  (testing "edge: a failed argument short-circuits with all argument errors"
    (let [called (atom false)
          res ((bucket/bucketize (fn [& _] (reset! called true)))
               (bucket/grab nil :errors ["a"]) (bucket/grab nil :errors ["b"]))]
      (is (false? @called))
      (is (= ["a" "b"] (map :message (:errors res))))
      (is (nil? (:value res)))))
  (testing "edge: no tracing logs are added (that is what wrap is for)"
    (is (= [] (:logs ((bucket/bucketize inc) (bucket/grab 1))))))
  (testing "edge: non-bucket arguments throw when :grab-if refuses them"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bucketize: argument 1 is not a bucket .*or pass a :grab-if that accepts them"
                          ((bucket/bucketize inc :grab-if (constantly false)) 1))))
  (testing "edge: only the first failed argument's errors, and no skip warning"
    (let [add (bucket/bucketize + :fail-fast? true)
          result (add (bucket/grab nil :errors ["a failed"]) (bucket/grab nil :errors ["b failed"]))]
      (is (= ["a failed"] (map :message (:errors result))))
      (is (empty? (:logs result)))))
  (testing "edge: bucketize is the bare lift: marked arguments reach f marked"
    (is (false? (:value ((bucket/bucketize check-password) "ann" (secret/mark "hunter2"))))))
  (testing "edge: lifting a step that unmarks unwraps them, and hides them from its errors"
    (is (true? (:value ((bucket/bucketize (bucket/step check-password :unwrap-secrets? true)) "ann" (secret/mark "hunter2")))))
    (let [b ((bucket/bucketize (bucket/step (fn [p] (throw (ex-info (str "bad " p) {}))) :unwrap-secrets? true)) (secret/mark "hunter2"))]
      (is (= "bad <redacted>" (:message (first (:errors b))))))))

(deftest recover
  (let [failed (-> (bucket/grab 1 :name "job" :meta {:a 1})
                   (bucket/pass (fn [_] (bucket/grab nil :errors ["db down"]))))]
    (testing "edge: a successful bucket is returned unchanged; f isn't called"
      (let [ok (bucket/grab 1)]
        (is (= ok (bucket/recover ok (fn [_] (throw (Exception. "never"))))))))
    (testing "edge: a successful recovery clears the errors and logs what was recovered"
      (let [res (bucket/recover failed (fn [errors] (bucket/grab (count errors) :meta {:b 2})))]
        (is (= 1 (:value res)))
        (is (= [] (:errors res)))
        (is (= [(:id failed) "job" {:a 1 :b 2}] [(:id res) (:name res) (:meta res)]))
        (is (= "recovered from 1 error: db down" (:value (peek (:logs res)))))))
    (testing "standard: processing continues after recovery"
      (is (= 42 (:value (-> failed
                            (bucket/pass (fn [x] (bucket/grab x)))
                            (bucket/recover (fn [_] (bucket/grab 41)))
                            (bucket/pass (fn [x] (bucket/grab (inc x)))))))))
    (testing "edge: a failed recovery replaces the errors"
      (let [res (bucket/recover failed (fn [_] (bucket/grab nil :errors ["still down"])))]
        (is (= ["still down"] (map :message (:errors res))))))
    (testing "edge: a throwing or non-bucket handler keeps the original errors and adds its own"
      (is (= ["db down" "handler broke"]
             (map :message (:errors (bucket/recover failed (fn [_] (throw (ex-info "handler broke" {}))))))))
      (is (re-find #"recover: the handler must return a bucket"
                   (:message (second (:errors (bucket/recover failed (fn [_] 7)))))))))
  (let [reported (bucket/grab nil :errors ["no email"])
        thrown (bucket/pass (bucket/grab 1) (fn [_] (throw (ex-info "boom" {}))))
        both (bucket/gather [reported thrown])
        fallback (fn [_] (bucket/grab :guest))]
    (testing "edge: the handler runs when :recover-if accepts every error"
      (is (= :guest (:value (bucket/recover reported fallback :recover-if error/reported?)))))
    (testing "edge: an error :recover-if rejects leaves the bucket unchanged, still failed"
      (is (= thrown (bucket/recover thrown fallback :recover-if error/reported?)))
      (is (= both (bucket/recover both fallback :recover-if error/reported?))))
    (testing "standard: any predicate on one entry works"
      (is (= :guest (:value (bucket/recover thrown fallback
                                            :recover-if (fn [error] (= "boom" (:message error))))))))
    (testing "edge: a successful bucket is returned unchanged"
      (let [ok (bucket/grab 1)]
        (is (= ok (bucket/recover ok fallback :recover-if error/reported?))))))
  (testing "standard: :recover-if must be a function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"recover: :recover-if must be a function of one error entry, such as bucket.error/reported\?, got clojure.lang.Keyword"
                          (bucket/recover (bucket/grab 1) bucket/grab :recover-if :reported))))
  (testing "edge: a predicate that throws keeps the errors and adds its own"
    (is (= ["no email" "bad predicate"]
           (->> (bucket/recover (bucket/grab nil :errors ["no email"])
                                (fn [_] (bucket/grab 0))
                                :recover-if (fn [_] (throw (ex-info "bad predicate" {}))))
                :errors
                (map :message))))))

(deftest check
  (testing "standard: a value the predicate accepts leaves the bucket as it was"
    (let [b (bucket/grab 34 :name "age" :meta {:source :form})]
      (is (= b (bucket/check b adult?)))))
  (testing "standard: any truthy result accepts"
    (is (= {:email "a@b"} (:value (bucket/check (bucket/grab {:email "a@b"}) :email)))))
  (testing "standard: :message replaces the default message"
    (is (= [{:kind :invalid :message "must be 18 or older"}]
           (:errors (bucket/check (bucket/grab 15) adult? :message "must be 18 or older")))))
  (testing "standard: :explain's result becomes the entry's :data"
    (is (= [{:kind :invalid :message "check failed: bucket-test/adult?" :data {:age 15 :min 18}}]
           (:errors (bucket/check (bucket/grab 15) adult? :explain (fn [age] {:age age :min 18}))))))
  (let [failed (bucket/grab nil :errors ["no form"])]
    (testing "edge: a failed bucket skips the check and logs it"
      (let [result (bucket/check failed adult?)]
        (is (= (:errors failed) (:errors result)))
        (is (= [[:warning "skipped check bucket-test/adult?: the bucket has 1 error"]]
               (map (juxt :level :value) (:logs result))))))
    (testing "standard: the skip is recorded as a :skip entry naming the check"
      (is (= [[:skip "bucket-test/adult?"]]
             (map (juxt :kind :fn) (:logs (bucket/check failed adult?)))))))
  (testing "standard: a predicate that can't be called"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"check: the predicate must be a function of the value, got java.lang.String"
                          (misusing (fn [] (bucket/check (bucket/grab 1) "adult?"))))))
  (testing "standard: clojure.spec: s/valid? and s/explain-data"
    (let [result (bucket/check (bucket/grab "15")
                               (partial s/valid? ::age)
                               :message "not an age"
                               :explain (partial s/explain-data ::age))]
      (is (= [:invalid] (map :kind (:errors result))))
      (is (= "not an age" (-> result :errors first :message)))
      (is (= [{:path [] :pred `int? :val "15" :via [::age] :in []}]
             (-> result :errors first :data ::s/problems)))))
  (testing "edge: a rejected value fails the bucket with one :invalid entry and a nil value"
    (let [b (bucket/grab 15 :name "age")
          result (bucket/check b adult?)]
      (is (= (assoc b
                    :value nil
                    :errors [{:kind :invalid :message "check failed: bucket-test/adult?"}])
             result))))
  (testing "edge: :explain isn't called for a valid value"
    (is (= 34 (:value (bucket/check (bucket/grab 34) adult? :explain (fn [_] (throw (ex-info "called" {}))))))))
  (testing "edge: a predicate that throws fails the bucket with that exception, :thrown"
    (let [result (bucket/check (bucket/grab "15") adult?)]
      (is (= [:thrown] (map :kind (:errors result))))
      (is (nil? (:value result)))))
  (testing "edge: so does an explainer that throws"
    (is (= ["explain broke"]
           (->> (bucket/check (bucket/grab 15) adult? :explain (fn [_] (throw (ex-info "explain broke" {}))))
                :errors
                (map :message)))))
  (testing "edge: bad options"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: :explain must be a function of the value, got java.lang.String"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :explain "why")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: :message must be a string, got clojure.lang.Keyword"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :message :too-young)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :log-skip\?"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :log-skip? false)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :message"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :mesage "x")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check"
                          (misusing (fn [] (bucket/check (bucket/grab 1) adult? :message))))))
  (testing "edge: a first argument that isn't a bucket"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"check: argument 1 is not a bucket"
                          (misusing (fn [] (bucket/check 15 adult?))))))
  (testing "edge: recover can tell invalid data from a bug"
    (is (= {:name "guest" :age 0}
           (-> (bucket/grab {:name "Cy"})
               (bucket/check (partial s/valid? ::user))
               (bucket/recover (fn [_errors] (bucket/grab {:name "guest" :age 0})) :recover-if error/invalid?)
               :value)))))

(deftest brigade
  (testing "standard: brigade composes bucket functions sequentially"
    (let [add5 (fn [x] (bucket/grab (+ x 5)))
          mul2 (fn [x] (bucket/grab (* x 2)))
          pipeline (bucket/brigade add5 mul2)
          input-val 3
          intermediate (add5 input-val)
          result (pipeline input-val)]
      (is (not= (:id intermediate) (:id result)))
      (is (= {:id (:id result)
              :meta {}
              :value 16
              :errors []
              :logs []}
             result)
          "brigade pipes result through composed functions with unique IDs")))
  (testing "standard: brigade accumulates logs from all functions"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Step1"}
          l2 {:depth 0 :time (Instant/parse "2024-01-15T10:30:01Z") :level :info :value "Step2"}
          add-one-with-log (fn [x] (bucket/grab (+ x 1) :logs [l1]))
          triple-with-log (fn [x] (bucket/grab (* x 3) :logs [l2]))
          pipeline (bucket/brigade add-one-with-log triple-with-log)
          input-val 2
          intermediate (add-one-with-log input-val)
          result (pipeline input-val)]
      (is (not= (:id intermediate) (:id result)))
      (is (= {:id (:id result)
              :meta {}
              :value 9
              :errors []
              :logs [l1 l2]}
             result)
          "brigade accumulates logs from each step in the pipeline")))
  (testing "standard: brigade preserves metadata from first function in pipeline"
    (let [add5-with-meta (fn [x] (bucket/grab (+ x 5) :meta {:step :add :value 5}))
          mul2-with-meta (fn [x] (bucket/grab (* x 2) :meta {:step :multiply :value 2}))
          pipeline (bucket/brigade add5-with-meta mul2-with-meta)
          result (pipeline 3)]
      (is (= 16
             (:value result)))
      (is (= {:step :multiply :value 2}
             (:meta result))
          "brigade merges meta; the later step wins on conflicting keys")))
  (testing "standard: brigade metadata behavior with multiple steps"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Step1"}
          l2 {:depth 0 :time (Instant/parse "2024-01-15T10:30:01Z") :level :info :value "Step2"}
          step1 (fn [x] (bucket/grab (+ x 1) :logs [l1] :meta {:stage :first :input x}))
          step2 (fn [x] (bucket/grab (* x 3) :logs [l2] :meta {:stage :second :factor 3}))
          pipeline (bucket/brigade step1 step2)
          result (pipeline 2)]
      (is (= 9
             (:value result)))
      (is (= [l1 l2]
             (:logs result))
          "logs are accumulated")
      (is (= {:stage :second :input 2 :factor 3}
             (:meta result))
          "meta from both steps is merged")))
  (testing "standard: any number of steps run in order, passing the bucket along"
    (let [l1 {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "fetched"}
          fetch (fn [id] (bucket/grab {:id id} :logs [l1]))
          price (fn [order] (bucket/grab (assoc order :subtotal 10)))
          tax (fn [order] (bucket/grab (assoc order :total 12) :meta {:tax-rate 0.2}))
          checkout (bucket/brigade fetch price tax)
          result (checkout 7)]
      (is (= {:id 7 :subtotal 10 :total 12} (:value result)))
      (is (= [l1] (:logs result)))
      (is (= {:tax-rate 0.2} (:meta result)))))
  (testing "standard: a failure in the middle skips the rest, logging each skip"
    (let [ran (atom [])
          step-a (fn [x] (swap! ran conj :a) (bucket/grab x))
          step-b (fn [_] (swap! ran conj :b) (bucket/grab nil :errors ["no stock"]))
          step-c (fn [x] (swap! ran conj :c) (bucket/grab x))
          step-d (fn [x] (swap! ran conj :d) (bucket/grab x))
          result ((bucket/brigade step-a step-b step-c step-d) 1)]
      (is (= [:a :b] @ran))
      (is (bucket/failed? result))
      (is (= 2 (count (filter (fn [entry] (= :warning (:level entry))) (:logs result)))))))
  (testing "standard: one step is allowed, and is protected like any other"
    (is (= 2 (:value ((bucket/brigade (fn [x] (bucket/grab (inc x)))) 1))))
    (is (bucket/failed? ((bucket/brigade (fn [_] (throw (ex-info "boom" {})))) 1)))
    (is (re-find #"brigade: .* returned java.lang.Long, not a bucket"
                 (-> ((bucket/brigade (fn [x] (* 2 x))) 1)
                     :errors
                     first
                     :message))))
  (let [add1 (fn [x] (bucket/grab (inc x)))
        double-it (fn [x] (bucket/grab (* 2 x)))
        both (bucket/brigade add1 double-it)]
    (testing "standard: brigades nest"
      (is (= 5 (:value ((bucket/brigade both add1) 1)))))
    (testing "standard: a brigade can be passed and gathered over"
      (is (= 4 (:value (bucket/pass (bucket/grab 1) both))))
      (is (= [4 6] (:value (bucket/gather-with both [1 2]))))))
  (testing "standard: checks its steps"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"brigade: step 2 is not a function"
                          (misusing (fn [] (bucket/brigade (fn [x] (bucket/grab x)) 42))))))
  (testing "edge: brigade short-circuits on error"
    (let [fail (fn [_] (bucket/grab nil :errors [{:message "fail"}]))
          next (fn [x] (bucket/grab (inc x)))
          pipeline (bucket/brigade fail next)
          err (fail :any)
          result (update (pipeline :any) :logs (fn [x] (vec (remove (fn [e] (= :warning (:level e))) x))))]
      (is (= 1 (count (:logs (pipeline :any)))) "the skipped step is logged")
      (is (not= (:id err) (:id result)))
      (is (= {:id (:id result)
              :meta {}
              :value nil
              :errors [{:kind :reported :message "fail"}]
              :logs []}
             result)
          "brigade stops at first error without executing remaining functions"))))

(deftest gather
  (testing "standard: values are collected into a new bucket"
    (let [bs [(bucket/grab 1) (bucket/grab 2) (bucket/grab 3)]
          result (bucket/gather bs)]
      (is (not-any? #{(:id result)} (map :id bs)) "gather makes a new bucket")
      (is (= {:id (:id result) :meta {} :value [1 2 3] :errors [] :logs []} result))))
  (testing "standard: logs keep their order and record their bucket of origin"
    (let [b1 (bucket/grab "x" :logs [l1])
          b2 (bucket/grab "y" :logs [l2])
          result (bucket/gather [b1 b2])]
      (is (= ["x" "y"] (:value result)))
      (is (= [(assoc l1 :bucket (:id b1)) (assoc l2 :bucket (:id b2))] (:logs result)))))
  (testing "standard: meta is merged by default, later buckets win"
    (let [result (bucket/gather [(bucket/grab 1 :meta {:source :db :stage 1})
                                 (bucket/grab 2 :meta {:validated true :stage 2})])]
      (is (= {:source :db :validated true :stage 2} (:meta result)))))
  (testing "standard: :meta-fn gets the metas in order"
    (let [bs [(bucket/grab 1 :meta {:a 1}) (bucket/grab 2 :meta {:b 2}) (bucket/grab 3 :meta {:c 3})]]
      (is (= {:a 1} (:meta (bucket/gather bs :meta-fn (fn [m & _] m)))))
      (is (= {:c 3} (:meta (bucket/gather bs :meta-fn (fn [& ms] (last ms))))))
      (is (= {} (:meta (bucket/gather bs :meta-fn (fn [& _] nil)))) "nil gives {}")
      (is (= {:count 3} (:meta (bucket/gather bs :meta-fn (fn [& metas] {:count (count metas)})))))
      (is (= {} (:meta (bucket/gather []))) "no buckets, no meta")))
  (let [b1 (bucket/grab 1 :logs [l2])
        b2 (bucket/grab 2 :logs [l1])
        tagged (fn [l b] (assoc l :bucket (:id b)))]
    (testing "edge: :gather (default) keeps bucket order"
      (is (= [(tagged l2 b1) (tagged l1 b2)] (:logs (bucket/gather [b1 b2])))))
    (testing "standard: :chronological sorts by time"
      (is (= [(tagged l1 b2) (tagged l2 b1)] (:logs (bucket/gather [b1 b2] :logs-fn log/chronological)))))
    (testing "standard: :take-first / :take-last / :drop"
      (is (= [(tagged l2 b1)] (:logs (bucket/gather [b1 b2] :logs-fn (fn [l & _] l)))))
      (is (= [(tagged l1 b2)] (:logs (bucket/gather [b1 b2] :logs-fn (fn [& ls] (last ls))))))
      (is (= [] (:logs (bucket/gather [b1 b2] :logs-fn (constantly nil))))))
    (testing "standard: a function receives the tagged log vectors"
      (is (= 2 (count (:logs (bucket/gather [b1 b2] :logs-fn concat)))))))
  (testing "standard: history shared by derived buckets is kept once"
    (let [base (bucket/grab 10 :logs (log/log [] "start"))
          result (bucket/gather [(bucket/stir-in base inc) (bucket/stir-in base dec)])]
      (is (= [11 9] (:value result)))
      (is (= ["start"] (map :value (:logs result))))))
  (testing "edge: a name is not invented"
    (is (not (contains? (bucket/gather [(bucket/grab 1 :name "a")]) :name))))
  (testing "edge: empty input"
    (is (= [] (:value (bucket/gather [])))))
  (testing "edge: by default every input's errors are collected, tagged with their origin"
    (let [ok (bucket/grab 1 :logs [l1])
          e1 (bucket/grab nil :errors [{:message "boom"}])
          e2 (bucket/grab nil :errors [(RuntimeException. "bad") "ctx"])
          result (bucket/gather [ok e1 e2])]
      (is (bucket/failed? result))
      (is (= [["boom" (:id e1)] ["bad" (:id e2)] ["ctx" (:id e2)]]
             (map (juxt :message :bucket) (:errors result))))
      (is (= [1 nil nil] (:value result)) "values of the inputs are still collected")
      (is (= [(assoc l1 :bucket (:id ok))] (:logs result)) "logs of all inputs are kept")))
  (testing "edge: an :errors-fn can keep only the first failing bucket's errors"
    (let [result (bucket/gather [(bucket/grab 1)
                                 (bucket/grab nil :errors ["first" "first-b"])
                                 (bucket/grab nil :errors [{:message "second"}])]
                                :errors-fn (fn [& es] (first (filter seq es))))]
      (is (= ["first" "first-b"] (map :message (:errors result))))))
  (testing "edge: :errors-fn as a function"
    (let [result (bucket/gather [(bucket/grab nil :errors [{:message "a"}]) (bucket/grab nil :errors [{:message "b"}])]
                                :errors-fn (fn [& error-vecs] (take 1 (apply concat error-vecs))))]
      (is (= ["a"] (map :message (:errors result))))))
  (testing "edge: unknown options and strategies throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :meta-fn"
                          (misusing (fn [] (bucket/gather [] :meta-fun merge)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":logs-fn must be a function of the log vectors, got :sorted"
                          (misusing (fn [] (bucket/gather [] :logs-fn :sorted))))))
  (testing "edge: non-bucket inputs throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"argument 2 is not a bucket"
                          (misusing (fn [] (bucket/gather [(bucket/grab 1) 2]))))))
  (testing "edge: stops at the first failed bucket: its errors, the logs before it, no value"
    (let [result (bucket/gather [(bucket/grab 1 :logs (log/log [] "one"))
                                 (bucket/grab nil :errors ["two failed"])
                                 (bucket/grab nil :errors ["three failed"])]
                                :fail-fast? true)]
      (is (= ["two failed"] (map :message (:errors result))))
      (is (= ["one"] (map :value (:logs result))))
      (is (nil? (:value result)))))
  (testing "edge: without a failure, the vector of values"
    (is (= [1 2] (:value (bucket/gather [(bucket/grab 1) (bucket/grab 2)] :fail-fast? true)))))
  (testing "edge: a non-bucket input still throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: argument 1 is not a bucket"
                          (misusing (fn [] (bucket/gather [1] :fail-fast? true)))))))

(deftest gather-with
  (testing "standard: double numbers"
    (let [result (bucket/gather-with (fn [x] (bucket/grab (* x 2))) [1 2 3 4 5])]
      (is (= {:id (:id result) :meta {} :value [2 4 6 8 10] :errors [] :logs []} result))))
  (testing "standard: logs from each call are gathered, tagged with the call's bucket"
    (let [log-for (fn [s] {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :debug :value (str "Do " s)})
          result (bucket/gather-with (fn [s] (bucket/grab (str s "!") :logs [(log-for s)])) ["a" "b"])]
      (is (= ["a!" "b!"] (:value result)))
      (is (= ["Do a" "Do b"] (map :value (:logs result))))
      (is (every? string? (map :bucket (:logs result))))
      (is (apply not= (map :bucket (:logs result))))))
  (testing "standard: meta is merged by default; :meta-fn combines it otherwise"
    (let [step (fn [x] (bucket/grab (* x 2) :meta {:last-input x}))]
      (is (= {:last-input 3} (:meta (bucket/gather-with step [1 2 3]))))
      (is (= {:last-input 1} (:meta (bucket/gather-with step [1 2 3] :meta-fn (fn [m & _] m)))))))
  (testing "standard: the same result as the generic monad/map-m, apart from the id"
    (let [generic (monad/map-m bucket-monad/instance (partial even-only (atom [])) [2 3 4])
          fail-fast (bucket/gather-with (partial even-only (atom [])) [2 3 4] :fail-fast? true)]
      (is (= (dissoc generic :id) (dissoc fail-fast :id)))))
  (testing "edge: every failing item contributes its errors"
    (let [ensure-positive (fn [n] (if (pos? n)
                                    (bucket/grab n)
                                    (bucket/grab nil :errors [(str n " must be positive")])))
          result (bucket/gather-with ensure-positive [1 0 3 -1])]
      (is (bucket/failed? result))
      (is (= ["0 must be positive" "-1 must be positive"] (map :message (:errors result))))))
  (testing "edge: a step that throws or forgets to grab fails only that item"
    (let [step (fn [x] (case x 1 (bucket/grab :ok) 2 (throw (ex-info "kaboom" {})) 3 :plain))
          result (bucket/gather-with step [1 2 3])]
      (is (= [:ok nil nil] (:value result)))
      (is (= "kaboom" (:message (first (:errors result)))))
      (is (re-find #"must return a bucket" (:message (second (:errors result)))))))
  (testing "edge: unknown options throw"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (bucket/gather-with bucket/grab [1] :log :none))))))
  (testing "edge: the step isn't called after the first failure, whose errors are the result's"
    (let [seen (atom [])
          result (bucket/gather-with (partial even-only seen) [2 3 4 5] :fail-fast? true)]
      (is (= [2 3] @seen))
      (is (= ["3 is odd"] (map :message (:errors result))))
      (is (nil? (:value result)))))
  (testing "edge: without a failure, the same value as the default"
    (is (= [2 4] (:value (bucket/gather-with (partial even-only (atom [])) [2 4] :fail-fast? true)))))
  (testing "edge: can't be combined with :logs-fn, :meta-fn or :errors-fn"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"can't be combined with :errors"
                          (bucket/gather-with bucket/grab [1] :fail-fast? true :errors-fn concat)))))

(deftest grab
  (testing "standard: simple value wrapping"
    (let [grabbed-bucket (bucket/grab 42)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value 42
              :errors []
              :logs []}
             grabbed-bucket))))
  (testing "standard: string value wrapping"
    (let [grabbed-bucket (bucket/grab "hello world")]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value "hello world"
              :errors []
              :logs []}
             grabbed-bucket))))
  (testing "standard: complex data structure wrapping"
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
  (testing "standard: function value wrapping (by reference)"
    (let [add-one (fn [x] (inc x))
          grabbed-bucket (bucket/grab add-one)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value add-one
              :errors []
              :logs []}
             grabbed-bucket))
      (is (fn? (:value grabbed-bucket)))))
  (testing "standard: single log entry"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "User authenticated"}
          grabbed-bucket (bucket/grab "user-token-xyz" :logs [log])]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value "user-token-xyz"
              :errors []
              :logs [log]}
             grabbed-bucket))))
  (testing "standard: multiple logs"
    (let [logs [{:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Starting process"}
                {:depth 1 :time (Instant/parse "2024-01-15T10:30:01Z") :level :debug :value "Validating input"}]
          grabbed-bucket (bucket/grab {:status "ok"} :logs logs)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value {:status "ok"}
              :errors []
              :logs logs}
             grabbed-bucket))))
  (testing "standard: simple metadata"
    (let [grabbed-bucket (bucket/grab 42 :meta {:source :api :version 1})]
      (th/assert-no-error grabbed-bucket)
      (is (= {:source :api :version 1}
             (:meta grabbed-bucket))
          "bucket should contain specified metadata")))
  (testing "standard: metadata with logs"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "Processing"}
          grabbed-bucket (bucket/grab "data" :logs [log] :meta {:user "alice" :request-id "xyz-123"})]
      (th/assert-no-error grabbed-bucket)
      (is (= {:user "alice" :request-id "xyz-123"}
             (:meta grabbed-bucket))
          "metadata should be preserved alongside logs")))
  (testing "standard: options after the value must come in pairs"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab: options must come in key/value pairs, got 1 argument: :done\. Is a key or a value missing\? The first argument is always the value"
                          (misusing (fn [] (bucket/grab :status :done)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"write \(grab nil :errors"
                          (misusing (fn [] (bucket/grab :errors ["x"]))))))
  (testing "standard: a keyword that is also an option name is still the value"
    (is (= :meta (:value (bucket/grab :meta))))
    (is (= :errors (:value (bucket/grab :errors :meta {:a 1}))))
    (is (= {:a 1} (:meta (bucket/grab :errors :meta {:a 1})))))
  (testing "standard: a :value keyword in front shifts everything and is reported clearly"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab: options must come in key/value pairs, got 3 arguments: :meta :meta <value>"
                          (misusing (fn [] (bucket/grab :value :meta :meta {:a :b}))))))
  (testing "standard: (grab :meta {...}) explains how to write the meta"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"grab: options after the value come in key/value pairs, got one map after :meta\. .*\(grab nil :meta \{\.\.\.\}\)"
                          (misusing (fn [] (bucket/grab :meta {:a :b}))))))
  (testing "standard: a map as the only argument is still the value"
    (is (= {:a :b} (:value (bucket/grab {:a :b})))))
  (testing "edge: empty logs"
    (let [grabbed-bucket (bucket/grab "data")]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value "data"
              :errors []
              :logs []}
             grabbed-bucket))))
  (testing "edge: nil as value"
    (let [grabbed-bucket (bucket/grab nil)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors []
              :logs []}
             grabbed-bucket))))
  (testing "edge: nil with logs"
    (let [log {:depth 0 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "No data found"}
          grabbed-bucket (bucket/grab nil :logs [log])]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors []
              :logs [log]}
             grabbed-bucket))))
  (testing "edge: no arguments at all"
    (let [grabbed-bucket (bucket/grab)]
      (is (= {:id (:id grabbed-bucket)
              :meta {}
              :value nil
              :errors []
              :logs []}
             grabbed-bucket))))
  (testing "edge: value + logs + error creates a fail bucket"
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
             grabbed-bucket))))
  (testing "edge: a misspelled option throws and suggests the intended key"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :nmae \(:nmae -> did you mean :name\?\)"
                          (misusing (fn [] (bucket/grab "data" :nmae "my-bucket")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :errors\?"
                          (misusing (fn [] (bucket/grab nil :error ["x"]))))))
  (testing "edge: the value is positional, not a :value option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"grab: the value is the first argument, not a :value option"
                          (misusing (fn [] (bucket/grab 1 :value 2))))))
  (testing "edge: malformed option values throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":meta must be a map"
                          (misusing (fn [] (bucket/grab 1 :meta [:a])))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":errors must be a vector"
                          (misusing (fn [] (bucket/grab 1 :errors (Exception. "bare")))))))
  (testing "edge: no :name key unless a name is given"
    (is (not (contains? (bucket/grab 1) :name)))
    (is (not (contains? (bucket/grab 1 :name nil) :name)))
    (is (= "job" (:name (bucket/grab 1 :name "job")))))
  (testing "edge: errors are normalized into entry maps and any entry means failed"
    (let [ex (ex-info "boom" {})]
      (is (= [{:kind :reported :exception ex :message "boom"} {:kind :reported :message "msg"} {:kind :reported :code 1} {:kind :reported}]
             (:errors (bucket/grab nil :errors [ex "msg" {:code 1} nil]))))
      (is (bucket/failed? (bucket/grab nil :errors [nil])))
      (is (not (bucket/failed? (bucket/grab nil :errors []))))))
  (testing "edge: (grab :meta :meta {...}) holds :meta with that meta; no :value needed"
    (let [grabbed (bucket/grab :meta :meta {:a :b})]
      (is (= :meta (:value grabbed)))
      (is (= {:a :b} (:meta grabbed))))))

(deftest print
  (testing "standard: the whole bucket to stdout, secrets redacted"
    (let [out (with-out-str (bucket/print (bucket/grab {:password "pw" :api-key (secret/mark "k") :n 1}) :out :stdout))]
      (is (str/includes? out "=== Bucket ==="))
      (is (str/includes? out ":password <redacted>"))
      (is (str/includes? out ":api-key <redacted>"))
      (is (not (re-find #"\"pw\"|\"k\"" out)))))
  (testing "standard: returns nil"
    (is (nil? (bucket/print (bucket/grab 1) :out :none))))
  (testing "edge: unknown options throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option" (misusing (fn [] (bucket/print (bucket/grab 1) :nope 1)))))))

(deftest trace!
  (testing "standard: returns the vars newly traced; already traced ones are left alone"
    (try
      (is (= [#'total] (bucket/trace! #'total)))
      (is (= [] (bucket/trace! #'total)))
      (finally (bucket/untrace! #'total)))))

(deftest untrace!
  (testing "standard: returns the vars restored"
    (bucket/trace! #'total)
    (is (= [#'total] (bucket/untrace! #'total))))
  (testing "edge: a var that isn't traced: nothing to restore"
    (is (= [] (bucket/untrace! #'total)))))

(deftest fill
  (testing "standard: f's value, with its printed lines and traced calls as logs"
    (try
      (bucket/trace! #'total)
      (let [b (bucket/fill report [1 2])]
        (is (= 3 (:value b)))
        (is (= ["--> bucket-test/total" "args: [[1 2]]" "returning: 3" "<-- bucket-test/total" "total 3"]
               (printed b))))
      (finally (bucket/untrace! #'total))))
  (testing "standard: options first name the bucket"
    (is (= "nightly" (:name (bucket/fill {:name "nightly"} inc 1)))))
  (testing "standard: :stream-fn gets each entry while f runs: the bucket's logs, in order"
    (try
      (bucket/trace! #'total)
      (let [streamed (atom [])
            b (bucket/fill {:stream-fn (fn [entry] (swap! streamed conj entry))} report [1 2])]
        (is (= (printed b) (printed @streamed))))
      (finally (bucket/untrace! #'total))))
  (testing "edge: an exception escaping f becomes its error"
    (is (= ["boom"] (map :message (:errors (bucket/fill (fn [] (throw (ex-info "boom" {}))))))))))

(deftest with-tracing
  (testing "standard: traced while thunk runs, restored after"
    (let [b (bucket/with-tracing [#'total] (fn [] (bucket/fill report [1 2])))]
      (is (= "--> bucket-test/total" (first (printed b))))
      (is (= [] (bucket/untrace! #'total)))))
  (testing "edge: returns what thunk returns"
    (is (= 1 (bucket/with-tracing [#'total] (fn [] 1))))))
