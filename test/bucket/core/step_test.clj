(ns bucket.core.step-test
  "Helpers in bucket.core.step."
  (:require [bucket.core.step :as step]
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
