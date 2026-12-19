(ns bucket.core.step-test
  "Helpers in bucket.core.step."
  (:require [bucket :as bucket]
            [bucket.core.step :as step]
            [bucket.core.type :as type]
            [clojure.test :refer [deftest is testing]]))

(defn- double-it [x] (* 2 x))

(deftest skip-message
  (let [one (type/failure "boom")
        two (type/failure "boom" "bang")]
    (testing "names the operation and the function"
      (is (= "skipped pass bucket.core.step-test/double-it: the bucket has 1 error"
             (step/skip-message one "pass" double-it)))
      (is (= "skipped stir-in clojure.core/inc: the bucket has 2 errors"
             (step/skip-message two "stir-in" inc))))

    (testing "a string is used as the step's name"
      (is (= "skipped wrap abs: the bucket has 1 error"
             (step/skip-message one "wrap" "abs"))))

    (testing "skip logs the message as a :warning"
      (let [logged (step/skip one "pass" double-it true)]
        (is (= [[:warning (step/skip-message one "pass" double-it)]]
               (map (juxt :level :value) (:logs logged))))
        (is (= one (step/skip one "pass" double-it false))
            "nothing is logged when warn-on-skip? is false")))))

(deftest apply-to-values
  (let [apply-to-values @#'step/apply-to-values
        call (type/make "t" {:value [1 2] :logs [] :errors [] :meta {}})]
    (is (= 3 (:value (apply-to-values + call :merge))) "a plain value becomes :value")
    (is (= :x (:value (apply-to-values (fn [_ _] (bucket/grab :x)) call :merge)))
        "a returned bucket is absorbed")))

(deftest tagged-entries
  (let [tagged-entries @#'step/tagged-entries]
    (is (= [{:message "m" :bucket "id1"}]
           (tagged-entries :errors {:id "id1" :errors [{:message "m"}]})))))

(deftest check-steps!
  (testing "functions pass"
    (is (nil? (step/check-steps! "brigade" [inc (fn [x] x) :k]))))
  (testing "a non-function names its position and type"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"brigade: step 2 is not a function \(java.lang.Long\)"
                          (step/check-steps! "brigade" [inc 42])))))

(deftest check-booleans!
  (testing "true, false and absent options pass"
    (is (nil? (step/check-booleans! "gather" [:fail-fast?] {:fail-fast? true})))
    (is (nil? (step/check-booleans! "gather" [:fail-fast?] {}))))
  (testing "anything else throws, naming the option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :fail-fast\? must be true or false, got :yes"
                          (step/check-booleans! "gather" [:fail-fast?] {:fail-fast? :yes})))))

(deftest fail-fast-conflict-message
  (is (= (str "gather: :fail-fast? true stops at the first failure like the plain monad, "
              "so it can't be combined with :logs, :meta")
         (@#'step/fail-fast-conflict-message "gather" [:logs :meta]))))

(deftest check-fail-fast!
  (testing ":fail-fast? alone, or false with other options, passes"
    (is (nil? (step/check-fail-fast! "gather" {:fail-fast? true} [:logs :meta])))
    (is (nil? (step/check-fail-fast! "gather" {:fail-fast? false :logs :drop} [:logs :meta]))))
  (testing "true with an excluded option throws, naming the options but not their values"
    (let [e (try (step/check-fail-fast! "gather" {:fail-fast? true :meta :take-first :logs :drop} [:logs :meta])
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= "gather: :fail-fast? true stops at the first failure like the plain monad, so it can't be combined with :logs, :meta"
             (ex-message e)))
      (is (= [:logs :meta] (:options (ex-data e)))))))

(deftest attempt-fn
  (let [boom (fn [] (throw (ex-info "boom" {:fatal? true})))]
    (is (= [1 nil] ((type/attempt-fn nil) (fn [] 1))))
    (is (instance? clojure.lang.ExceptionInfo (second ((type/attempt-fn nil) boom))) "caught by default")
    (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn any?) boom)))
    (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn (fn [e] (:fatal? (ex-data e)))) boom)))
    (is (some? (second ((type/attempt-fn (fn [_] false)) boom))))
    (is (some? (second ((type/attempt-fn true) boom))) "bucket.core.monad's :catch? true")
    (is (thrown? clojure.lang.ExceptionInfo ((type/attempt-fn false) boom)))))

(deftest check-throw-if!
  (is (= any? (step/check-throw-if! "op" any?)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: :throw-if must be a function" (step/check-throw-if! "op" :fatal?))))
