(ns bucket.monad.recover-test
  "Tests of bucket.monad.recover, failing and recovering, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.monad :as monad]
            [bucket.monad.recover :as recover]
            [clojure.test :refer [deftest is testing]]))

(deftest caught-entry
  (testing "standard: an exception as a caught entry"
    (is (= :thrown (:kind (@#'recover/caught-entry (ex-info "boom" {}))))))
  (testing "edge: anything else as it is"
    (is (= "bad" (@#'recover/caught-entry "bad")))))

(deftest thrown
  (testing "standard: a failed bucket holding the error"
    (let [b (recover/thrown "bad")]
      (is (type/failed? b))
      (is (= [[:reported "bad"]] (map (juxt :kind :message) (:errors b))))))
  (testing "standard: a vector gives several errors, exceptions as caught"
    (is (= [:reported :thrown] (map :kind (:errors (recover/thrown ["bad" (ex-info "worse" {})])))))))

(deftest covers-every-error?
  (let [failed (monad/pure nil :errors ["a" (error-entry/misuse "b")])]
    (testing "standard: true when recover-if accepts every error"
      (is (true? (recover/covers-every-error? (constantly true) failed)))
      (is (false? (recover/covers-every-error? (fn [error] (= :reported (:kind error))) failed))))
    (testing "edge: a keyword is a predicate; truthy results count"
      (is (true? (recover/covers-every-error? :kind failed))))
    (testing "edge: a bucket with no errors is covered"
      (is (true? (recover/covers-every-error? (constantly false) (monad/pure 1)))))))

(deftest log-recovered
  (testing "standard: an :info entry naming what was recovered"
    (let [errors (:errors (monad/pure nil :errors ["a" "b"]))]
      (is (= [[:info "recovered from 2 errors: a; b"]]
             (map (juxt :level :value) (:logs (recover/log-recovered (monad/pure 1) errors))))))))

(deftest handler-not-a-bucket
  (testing "standard: a misuse naming the type returned"
    (is (= {:kind :misuse :message "recover: the handler must return a bucket (use grab), but it returned java.lang.Long"}
           (@#'recover/handler-not-a-bucket 3)))))

(deftest replace-failure
  (let [failed (monad/pure nil :errors ["bad"])
        errors (:errors failed)]
    (testing "standard: the handler's bucket replaces the failure; a log names what was recovered"
      (let [recovered (@#'recover/replace-failure failed (monad/pure 0) errors :merge true)]
        (is (= 0 (:value recovered)))
        (is (= [] (:errors recovered)))
        (is (= ["recovered from 1 error: bad"] (map :value (:logs recovered))))))
    (testing "standard: without log-recovery? nothing is logged"
      (is (= [] (:logs (@#'recover/replace-failure failed (monad/pure 0) errors :merge false)))))
    (testing "edge: a failed handler bucket logs nothing either"
      (is (= [] (:logs (@#'recover/replace-failure failed (monad/pure nil :errors ["worse"]) errors :merge true)))))))

(deftest recover-with
  (let [failed (monad/pure nil :errors ["bad"])]
    (testing "standard: a failure replaced by the handler's bucket"
      (is (= 0 (:value (recover/recover-with failed (fn [_] (monad/pure 0)) :merge false)))))
    (testing "standard: a success is returned as it is"
      (let [ok (monad/pure 1)]
        (is (= ok (recover/recover-with ok (fn [_] (monad/pure 0)) :merge false)))))
    (testing "edge: a handler that throws adds its error"
      (is (= ["bad" "boom"]
             (->> (recover/recover-with failed (fn [_] (throw (ex-info "boom" {}))) :merge false)
                  :errors
                  (map :message)))))
    (testing "edge: a handler returning a non-bucket adds an error"
      (is (= [:reported :misuse]
             (map :kind (:errors (recover/recover-with failed (fn [_] 0) :merge false))))))))
