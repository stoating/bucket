(ns bucket.monad.run-test
  "Tests of bucket.monad.run, one step on one bucket, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.monad.run :as run]
            [clojure.test :refer [deftest is testing]]))

(defn- double-it [x] (* 2 x))

(deftest require-bucket
  (testing "standard: a bucket as it is"
    (let [b (bucket/grab 1)]
      (is (= b (run/require-bucket "pass" inc b)))))
  (testing "edge: anything else: a misuse naming the step and the type"
    (is (= [[:misuse (str "pass: clojure.core/inc returned java.lang.Long, not a bucket. A step must return"
                          " a bucket: make a plain function a step with b/step or b/wrap")]]
           (map (juxt :kind :message) (:errors (run/require-bucket "pass" inc 2)))))))

(deftest call-step
  (testing "standard: the step's bucket"
    (is (= 2 (:value (run/call-step "pass" (fn [x] (bucket/grab (inc x))) 1)))))
  (testing "edge: an exception becomes a caught failure"
    (is (= [:thrown] (map :kind (:errors (run/call-step "pass" (fn [_] (throw (ex-info "boom" {}))) 1))))))
  (testing "edge: a throw-if that lets it through"
    (is (thrown? clojure.lang.ExceptionInfo
                 (run/call-step "pass" (fn [_] (throw (ex-info "boom" {}))) 1 false))))
  (testing "edge: a plain value returned fails"
    (is (= [:misuse] (map :kind (:errors (run/call-step "pass" inc 1)))))))

(deftest continue-with
  (let [outer (bucket/grab 1 :name "job" :meta {:a 1} :logs (log/log [] "outer"))
        inner (bucket/grab 2 :meta {:b 2} :errors ["bad"] :logs (log/log [] "inner"))
        r (run/continue-with outer inner merge)]
    (testing "standard: inner's value, both logs and errors, metas combined"
      (is (= 2 (:value r)))
      (is (= ["outer" "inner"] (map :value (:logs r))))
      (is (= ["bad"] (map :message (:errors r))))
      (is (= {:a 1 :b 2} (:meta r))))
    (testing "standard: outer's id and name"
      (is (= [(:id outer) "job"] ((juxt :id :name) r))))
    (testing "edge: outer's errors come first"
      (is (= ["first" "bad"]
             (map :message (:errors (run/continue-with (bucket/grab nil :errors ["first"]) inner merge))))))))

(deftest nothing-to-flatten
  (testing "standard: a misuse naming the value's type"
    (is (= [[:misuse (str "consolidate: the value is java.lang.Long, not a bucket, so there is nothing to"
                          " flatten. Consolidate a bucket whose value is a bucket, such as (grab (grab x))")]]
           (map (juxt :kind :message) (:errors (run/nothing-to-flatten (bucket/grab 1))))))))

(deftest told
  (testing "standard: nil with one :info entry"
    (let [b (run/told "t" "hi")]
      (is (nil? (:value b)))
      (is (= [[:info "hi"]] (map (juxt :level :value) (:logs b))))))
  (testing "standard: a map gives the entry's options"
    (is (= [:warning "hi"] ((juxt :level :value) (first (:logs (run/told "t" {:value "hi" :level :warning}))))))))

(deftest proceed?
  (let [failed (bucket/grab nil :errors ["bad"])]
    (testing "standard: a bucket that hasn't failed"
      (is (true? (run/proceed? (bucket/grab 1) (constantly false)))))
    (testing "standard: a failed one only when continue-if accepts every error"
      (is (false? (run/proceed? failed (constantly false))))
      (is (true? (run/proceed? failed (constantly true)))))
    (testing "edge: one error not accepted stops it"
      (is (false? (run/proceed? (bucket/grab nil :errors ["a" "b"])
                                (fn [error] (= "a" (:message error)))))))))

(deftest count-errors
  (testing "standard: singular and plural"
    (is (= "1 error" (run/count-errors 1)))
    (is (= "2 errors" (run/count-errors 2))))
  (testing "edge: zero is plural"
    (is (= "0 errors" (run/count-errors 0)))))

(deftest step-name
  (testing "standard: a function's name"
    (is (= "clojure.core/inc" (@#'run/step-name inc))))
  (testing "edge: a string as it is"
    (is (= "abs" (@#'run/step-name "abs")))))

(deftest skip-message
  (let [one (type/failure "boom")
        two (type/failure "boom" "bang")]
    (testing "standard: names the operation, the function and the error count"
      (is (= "skipped pass bucket.monad.run-test/double-it: the bucket has 1 error"
             (run/skip-message one "pass" double-it)))
      (is (= "skipped stir-in clojure.core/inc: the bucket has 2 errors"
             (run/skip-message two "stir-in" inc))))
    (testing "edge: a string is used as the step's name"
      (is (= "skipped wrap abs: the bucket has 1 error"
             (run/skip-message one "wrap" "abs"))))))

(deftest skip
  (let [one (type/failure "boom")]
    (testing "standard: logs the skip message as a :warning, :kind :skip"
      (let [logged (run/skip one "pass" double-it true)]
        (is (= [[:warning :skip "bucket.monad.run-test/double-it" (run/skip-message one "pass" double-it)]]
               (map (juxt :level :kind :fn :value) (:logs logged))))))
    (testing "edge: nothing logged when warn-on-skip? is false (the monad laws hold)"
      (is (= one (run/skip one "pass" double-it false))))))
