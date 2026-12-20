(ns bucket.core.type-test
  "bucket.core.type - the Bucket type and the machinery behind the monad operations."
  (:require [bucket :as bucket]
            [bucket.monad.combine :as combine]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.spouts :as spouts]
            [bucket.wrap]
            [clojure.test :refer [deftest is testing]]))

(deftest bucket-predicates
  (is (type/bucket? (bucket/grab 1)))
  (is (not (type/bucket? {:value 1 :logs []})))
  (is (not (type/failed? (bucket/grab 1))))
  (is (type/failed? (type/fail (bucket/grab 1) "x"))))

(deftest fail-keeps-identity
  (let [b (bucket/grab 1 :name "n" :meta {:m 1} :logs (log/log [] "kept"))
        f (type/fail b "first" (ex-info "second" {}))]
    (is (= [(:id b) "n" {:m 1} (:logs b)] [(:id f) (:name f) (:meta f) (:logs f)]))
    (is (nil? (:value f)))
    (is (= ["first" "second"] (map :message (:errors f))))))

(deftest origin-tagging
  (testing "entries without :bucket belong to the bucket holding them"
    (let [b1 (bucket/grab 1 :logs (log/log [] "one"))
          b2 (bucket/grab 2 :logs (log/log [] "two"))
          call (combine/combine-args "test" [b1 b2] {})]
      (is (= [nil (:id b2)] (map :bucket (:logs call)))
          "the first bucket's own logs stay untagged; others record their origin")))
  (testing "a step's logs belong to the bucket that continues"
    (let [res (bucket/pass (bucket/grab 1) (fn [x] (bucket/grab x :logs (log/log [] "step"))))]
      (is (= [nil] (map :bucket (:logs res))))))
  (testing "tags from deeper gathers are kept"
    (let [inner (bucket/grab 1 :logs (log/log [] "deep"))
          g1 (bucket/gather [inner])
          g2 (bucket/gather [g1])]
      (is (= [(:id inner)] (map :bucket (:logs g2)))))))

(deftest failure-rule
  (testing "what becomes a bucket error (the JVM's own errors: see type-jvm-test)"
    (is (type/catchable? (Exception. "x")))
    (is (type/catchable? (AssertionError. "x")))
    (is (type/catchable? (InterruptedException.)))))

(deftest interrupt?
  (is (true? (type/interrupt? (InterruptedException.))))
  (is (false? (type/interrupt? (Exception. "x")))))

(deftest every-operation-catches-assertion-errors
  (let [pre (fn [x] {:pre [(pos? x)]} x)
        caught? (fn [b] (boolean (some (fn [x] (instance? AssertionError (:exception x))) (:errors b))))]
    (is (caught? (bucket.wrap/wrap pre -1)))
    (is (caught? ((bucket/bucketize pre) -1)))
    (is (caught? (bucket/pass (bucket/grab -1) pre)))
    (is (caught? (bucket/stir-in (bucket/grab -1) pre)))
    (is (caught? (bucket/recover (bucket/grab nil :errors ["x"]) (fn [_] (pre -1)))))
    (is (caught? (spouts/pour-in (bucket/grab -1) (bucket/grab pre))))))

(deftest interrupts-are-recorded-and-kept
  (testing "the error is recorded and the thread's interrupt flag is set again"
    (let [result @(future
                    (let [r (bucket.wrap/wrap (fn [] (throw (InterruptedException. "stop"))))
                          r (r)]
                      {:errors (map :message (:errors r))
                       :interrupted? (Thread/interrupted)}))]
      (is (= ["stop"] (:errors result)))
      (is (true? (:interrupted? result)))))
  (testing "a real interrupt of a sleeping wrapped call"
    (let [started (promise)
          result (promise)
          worker (Thread. (fn []
                            (let [r ((bucket.wrap/wrap (fn [] (deliver started true) (Thread/sleep 10000) :done)))]
                              (deliver result {:value (:value r)
                                               :error (class (:exception (first (:errors r))))
                                               :interrupted? (.isInterrupted (Thread/currentThread))}))))]
      (.start worker)
      @started
      (.interrupt worker)
      (is (= {:value nil :error InterruptedException :interrupted? true}
             (deref result 5000 :timed-out))))))

(deftest attempt
  (testing "[value nil] when the body returns"
    (is (= [3 nil] (type/attempt (fn [] (+ 1 2)))))
    (is (= [nil nil] (type/attempt (fn [] nil))) "a nil value is not a failure"))
  (testing "[nil throwable] when it throws"
    (let [[v t] (type/attempt (fn [] (/ 1 0)))]
      (is (nil? v))
      (is (instance? ArithmeticException t)))))

(deftest caught-failure
  (let [ex (ex-info "boom" {})]
    (is (= [{:kind :thrown :exception ex :message "boom"}]
           (:errors (type/caught-failure ex))))))

(deftest fail-caught
  (let [ex (ex-info "boom" {})
        failed (type/fail-caught (bucket/grab 1) ex)]
    (is (nil? (:value failed)))
    (is (= [:thrown] (map :kind (:errors failed))))))

(deftest attempt-fn
  (let [boom (fn [] (throw (ex-info "boom" {:fatal? true})))]
    (is (= [1 nil] ((type/attempt-fn nil) (fn [] 1))))
    (is (instance? clojure.lang.ExceptionInfo (second ((type/attempt-fn nil) boom))) "caught by default")
    (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn any?) boom)))
    (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn (fn [e] (:fatal? (ex-data e)))) boom)))
    (is (some? (second ((type/attempt-fn (fn [_] false)) boom))))
    (is (some? (second ((type/attempt-fn true) boom))) "bucket.monad's :catch? true")
    (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn false) boom)))))

(deftest tagged-entries
  (let [b {:id "id1" :meta {} :value nil :logs [] :errors [{:kind :reported :message "m"}]}]
    (is (= [{:kind :reported :message "m" :bucket "id1"}] (type/tagged-entries :errors nil b))
        "tagged with the id of the bucket they come from")
    (is (= [{:kind :reported :message "m"}] (type/tagged-entries :errors "id1" b))
        "the bucket they end up in keeps them untagged")))

