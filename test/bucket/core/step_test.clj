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
            "nothing is logged when log-skip? is false")))))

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
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"brigade: argument 1 is not a function \(java.lang.Long\)"
                          (step/check-steps! "brigade" [inc 42])))))
