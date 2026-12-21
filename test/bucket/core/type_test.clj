(ns bucket.core.type-test
  "Tests of bucket.core.type, the Bucket type, one deftest per function: the
   standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.monad.combine :as combine]
            [bucket.spouts :as spouts]
            [bucket.wrap]
            [clojure.test :refer [deftest is testing]]))

(deftest bucket?
  (testing "standard: a bucket made by grab"
    (is (true? (type/bucket? (bucket/grab 1)))))
  (testing "edge: a map needs :id, :logs and :errors; :value isn't required"
    (is (false? (type/bucket? {:value 1 :logs []})))
    (is (true? (type/bucket? {:id "x" :logs [] :errors []}))))
  (testing "edge: not a map"
    (is (false? (type/bucket? nil)))
    (is (false? (type/bucket? [[:id "x"] [:logs []] [:errors []]])))))

(deftest failed?
  (testing "standard: a bucket fails when it has errors"
    (is (false? (type/failed? (bucket/grab 1))))
    (is (true? (type/failed? (type/fail (bucket/grab 1) "x")))))
  (testing "edge: a nil value is not a failure"
    (is (false? (type/failed? (bucket/grab nil))))))

(deftest make
  (testing "standard: every key given"
    (let [logs (log/log [] "l")
          made (type/make "t" {:value 1 :name "n" :meta {:m 1} :logs logs :errors ["e"]})]
      (is (string? (:id made)))
      (is (= {:value 1 :name "n" :meta {:m 1} :logs logs}
             (select-keys made [:value :name :meta :logs])))
      (is (= [{:kind :reported :message "e"}] (:errors made)))))
  (testing "standard: the defaults, and no :name unless given"
    (let [made (type/make "t" {})]
      (is (= {:meta {} :value nil :logs [] :errors []} (dissoc made :id)))
      (is (not (contains? (type/make "t" {:name nil}) :name)))))
  (testing "edge: every bucket gets a new id"
    (is (not= (:id (type/make "t" {})) (:id (type/make "t" {})))))
  (testing "edge: any sequential :logs becomes a vector"
    (let [logs (log/log [] "l")]
      (is (= logs (:logs (type/make "t" {:logs (seq logs)}))))
      (is (vector? (:logs (type/make "t" {:logs (seq logs)}))))))
  (testing "edge: malformed options throw, naming the function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"t: unknown option :valu \(:valu -> did you mean :value\?\)"
                          (type/make "t" {:valu 1})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"t: :meta must be a map"
                          (type/make "t" {:meta [1]})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"t: :logs must be a vector of log entries"
                          (type/make "t" {:logs {:a 1}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":errors must be a vector of errors"
                          (type/make "t" {:errors "x"}))))
  (testing "edge: :errors not a vector: the message names the function, not the value"
    (try (type/make "grab" {:errors "hunter2"})
         (is false "should throw")
         (catch clojure.lang.ExceptionInfo e
           (is (= "grab: :errors must be a vector of errors, got java.lang.String; wrap a single error in a vector: [x]"
                  (ex-message e)))
           (is (= {:errors "java.lang.String"} (ex-data e))))))
  (testing "edge: a malformed :meta or :logs: its type in the ex-data, not the value"
    (try (type/make "grab" {:meta "hunter2"})
         (catch clojure.lang.ExceptionInfo e (is (= {:meta "java.lang.String"} (ex-data e)))))
    (try (type/make "grab" {:logs "hunter2"})
         (catch clojure.lang.ExceptionInfo e (is (= {:logs "java.lang.String"} (ex-data e)))))))

(deftest fail
  (testing "standard: errors appended, :value nil, the rest kept"
    (let [b (bucket/grab 1 :name "n" :meta {:m 1} :logs (log/log [] "kept"))
          failed (type/fail b "first" (ex-info "second" {}))]
      (is (= [(:id b) "n" {:m 1} (:logs b)] [(:id failed) (:name failed) (:meta failed) (:logs failed)]))
      (is (nil? (:value failed)))
      (is (= ["first" "second"] (map :message (:errors failed))))))
  (testing "standard: failing a failed bucket adds to its errors"
    (is (= ["a" "b"] (map :message (:errors (type/fail (type/fail (bucket/grab 1) "a") "b"))))))
  (testing "edge: a nil error is still an error, with no message"
    (is (= [{:kind :reported}] (:errors (type/fail (bucket/grab 1) nil)))))
  (testing "edge: no errors: still failed, with one :reported error, as for nil"
    (let [b (type/fail (bucket/grab 1))]
      (is (true? (type/failed? b)))
      (is (nil? (:value b)))
      (is (= [{:kind :reported}] (:errors b))))))

(deftest failure
  (testing "standard: a new failed bucket"
    (let [failed (type/failure "bad" {:message "worse" :data 1})]
      (is (type/failed? failed))
      (is (nil? (:value failed)))
      (is (= ["bad" "worse"] (map :message (:errors failed))))))
  (testing "edge: each failure is a new bucket"
    (is (not= (:id (type/failure "x")) (:id (type/failure "x")))))
  (testing "edge: no errors: still failed"
    (is (= [{:kind :reported}] (:errors (type/failure))))))

(deftest caught-failure
  (testing "standard: the exception as a :thrown error"
    (let [ex (ex-info "boom" {})]
      (is (= [{:kind :thrown :exception ex :message "boom"}]
             (:errors (type/caught-failure ex))))))
  (testing "edge: an exception marked invalid is :invalid"
    (is (= [:invalid] (map :kind (:errors (type/caught-failure (ex-info "no" {:bucket.error/invalid true}))))))))

(deftest fail-caught
  (testing "standard: the bucket failed with the exception as a :thrown error"
    (let [ex (ex-info "boom" {})
          failed (type/fail-caught (bucket/grab 1 :name "n") ex)]
      (is (nil? (:value failed)))
      (is (= "n" (:name failed)))
      (is (= [:thrown] (map :kind (:errors failed))))))
  (testing "edge: an exception marked invalid is :invalid"
    (is (= [:invalid] (map :kind (:errors (type/fail-caught (bucket/grab 1) (ex-info "no" {:bucket.error/invalid true}))))))))

(deftest catchable?
  (testing "standard: exceptions and assertion errors become bucket errors (the JVM's own errors: see type-jvm-test)"
    (is (type/catchable? (Exception. "x")))
    (is (type/catchable? (AssertionError. "x")))
    (is (type/catchable? (InterruptedException.))))
  (testing "standard: every operation follows the rule (here: a failed :pre is caught)"
    (let [pre (fn [x] {:pre [(pos? x)]} x)
          caught? (fn [b] (boolean (some (fn [x] (instance? AssertionError (:exception x))) (:errors b))))]
      (is (caught? (bucket.wrap/wrap pre -1)))
      (is (caught? ((bucket/bucketize pre) -1)))
      (is (caught? (bucket/pass (bucket/grab -1) pre)))
      (is (caught? (bucket/stir-in (bucket/grab -1) pre)))
      (is (caught? (bucket/recover (bucket/grab nil :errors ["x"]) (fn [_] (pre -1)))))
      (is (caught? (spouts/pour-in (bucket/grab -1) (bucket/grab pre)))))))

(deftest interrupt?
  (testing "standard: an InterruptedException"
    (is (true? (type/interrupt? (InterruptedException.)))))
  (testing "edge: other exceptions, even one wrapping an interrupt, are not"
    (is (false? (type/interrupt? (Exception. "x"))))
    (is (false? (type/interrupt? (Exception. "x" (InterruptedException.)))))))

(deftest attempt
  (testing "standard: [value nil] when the body returns"
    (is (= [3 nil] (type/attempt (fn [] (+ 1 2))))))
  (testing "standard: [nil throwable] when it throws"
    (let [[v t] (type/attempt (fn [] (/ 1 0)))]
      (is (nil? v))
      (is (instance? ArithmeticException t))))
  (testing "edge: a nil value is not a failure"
    (is (= [nil nil] (type/attempt (fn [] nil)))))
  (testing "edge: an AssertionError is caught too"
    (is (instance? AssertionError (second (type/attempt (fn [] (assert false)))))))
  (testing "edge: an interrupt is recorded and the thread's interrupt flag is set again"
    (let [result @(future
                    (let [r ((bucket.wrap/wrap (fn [] (throw (InterruptedException. "stop")))))]
                      {:errors (map :message (:errors r))
                       :interrupted? (Thread/interrupted)}))]
      (is (= ["stop"] (:errors result)))
      (is (true? (:interrupted? result)))))
  (testing "edge: a real interrupt of a sleeping wrapped call"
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

(deftest attempt-fn
  (let [boom (fn [] (throw (ex-info "boom" {:fatal? true})))]
    (testing "standard: nil (the default) and true catch"
      (is (= [1 nil] ((type/attempt-fn nil) (fn [] 1))))
      (is (instance? clojure.lang.ExceptionInfo (second ((type/attempt-fn nil) boom))))
      (is (some? (second ((type/attempt-fn true) boom))) "bucket.monad's :catch? true"))
    (testing "standard: false and any? catch nothing"
      (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn false) boom)))
      (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn any?) boom))))
    (testing "standard: a predicate rethrows what it is truthy for"
      (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn (fn [e] (:fatal? (ex-data e)))) boom)))
      (is (some? (second ((type/attempt-fn (fn [_] false)) boom)))))
    (testing "edge: a predicate that throws itself counts as false: the failure is kept"
      (let [[_ failure] ((type/attempt-fn (fn [_] (throw (ex-info "bad pred" {})))) boom)]
        (is (= "boom" (ex-message failure)))))
    (testing "edge: values are passed through untouched by every choice"
      (is (= [nil nil] ((type/attempt-fn false) (fn [] nil))))
      (is (= [2 nil] ((type/attempt-fn (fn [_] true)) (fn [] 2)))))))

(deftest tag
  (testing "standard: entries without an origin get :bucket"
    (is (= [{:value 1 :bucket "id1"}] (type/tag [{:value 1}] "id1"))))
  (testing "edge: an origin already recorded is kept"
    (is (= [{:value 1 :bucket "deep"}] (type/tag [{:value 1 :bucket "deep"}] "id1"))))
  (testing "edge: no entries"
    (is (= [] (type/tag [] "id1")))))

(deftest tagged-entries
  (let [b {:id "id1" :meta {} :value nil :logs [] :errors [{:kind :reported :message "m"}]}]
    (testing "standard: tagged with the id of the bucket they come from"
      (is (= [{:kind :reported :message "m" :bucket "id1"}] (type/tagged-entries :errors nil b))))
    (testing "standard: the bucket they end up in keeps them untagged"
      (is (= [{:kind :reported :message "m"}] (type/tagged-entries :errors "id1" b)))))
  (testing "standard: in use, the first bucket of a call keeps its own logs untagged; others record their origin"
    (let [b1 (bucket/grab 1 :logs (log/log [] "one"))
          b2 (bucket/grab 2 :logs (log/log [] "two"))
          call (combine/combine-args "test" [b1 b2] {})]
      (is (= [nil (:id b2)] (map :bucket (:logs call))))))
  (testing "edge: tags from deeper gathers are kept"
    (let [inner (bucket/grab 1 :logs (log/log [] "deep"))
          g1 (bucket/gather [inner])
          g2 (bucket/gather [g1])]
      (is (= [(:id inner)] (map :bucket (:logs g2)))))))

(deftest untag-own
  (testing "standard: entries tagged with the holder's id lose the tag, others keep theirs"
    (let [entry {:depth 0 :time 0 :level :info :value "x"}
          error {:kind :reported :message "e"}]
      (is (= {:id "a" :meta {} :value nil :logs [entry (assoc entry :bucket "b") entry] :errors [error]}
             (type/untag-own {:id "a" :meta {} :value nil
                              :logs [(assoc entry :bucket "a") (assoc entry :bucket "b") entry]
                              :errors [(assoc error :bucket "a")]})))))
  (testing "standard: in use, a step's logs belong to the bucket that continues"
    (let [res (bucket/pass (bucket/grab 1) (fn [x] (bucket/grab x :logs (log/log [] "step"))))]
      (is (= [nil] (map :bucket (:logs res)))))))
