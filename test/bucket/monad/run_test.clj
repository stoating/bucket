(ns bucket.monad.run-test
  "Helpers in bucket.monad.run."
  (:require [bucket.monad.run :as run]
            [bucket.core.type :as type]
            [clojure.test :refer [deftest is testing]]))

(defn- double-it [x] (* 2 x))

(deftest skip-message
  (let [one (type/failure "boom")
        two (type/failure "boom" "bang")]
    (testing "names the operation and the function"
      (is (= "skipped pass bucket.monad.run-test/double-it: the bucket has 1 error"
             (run/skip-message one "pass" double-it)))
      (is (= "skipped stir-in clojure.core/inc: the bucket has 2 errors"
             (run/skip-message two "stir-in" inc))))

    (testing "a string is used as the step's name"
      (is (= "skipped wrap abs: the bucket has 1 error"
             (run/skip-message one "wrap" "abs"))))

    (testing "skip logs the message as a :warning"
      (let [logged (run/skip one "pass" double-it true)]
        (is (= [[:warning (run/skip-message one "pass" double-it)]]
               (map (juxt :level :value) (:logs logged))))
        (is (= one (run/skip one "pass" double-it false))
            "nothing is logged when warn-on-skip? is false")))))

(deftest told
  (is (= [{:value "hi" :level :info}] (map (fn [entry] (select-keys entry [:value :level])) (:logs (run/told "t" "hi")))))
  (is (= [:warning "hi"] ((juxt :level :value) (first (:logs (run/told "t" {:value "hi" :level :warning})))))))
