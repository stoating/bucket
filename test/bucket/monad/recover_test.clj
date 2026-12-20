(ns bucket.monad.recover-test
  "Helpers in bucket.monad.recover."
  (:require [bucket.monad :as monad]
            [bucket.monad.recover :as recover]
            [bucket.error.entry :as error-entry]
            [clojure.test :refer [deftest is testing]]))

(deftest caught-entry
  (let [ex (ex-info "boom" {})]
    (is (= :thrown (:kind (@#'recover/caught-entry ex))))
    (is (= "bad" (@#'recover/caught-entry "bad")))))

(deftest covers-every-error?
  (let [covers-every-error? @#'recover/covers-every-error?
        failed (monad/pure nil :errors ["a" (error-entry/misuse "b")])]
    (is (true? (covers-every-error? (constantly true) failed)) "the default covers every error")
    (is (true? (covers-every-error? :kind failed)))
    (is (false? (covers-every-error? (fn [error] (= :reported (:kind error))) failed)))))

(deftest handler-not-a-bucket
  (is (= {:kind :misuse :message "recover: the handler must return a bucket (use grab), but it returned java.lang.Long"}
         (@#'recover/handler-not-a-bucket 3))))

(deftest replace-failure
  (let [failed (monad/pure nil :errors ["bad"])
        errors (:errors failed)]
    (testing "the handler's bucket replaces the failure; a log names what was recovered"
      (let [recovered (@#'recover/replace-failure failed (monad/pure 0) errors :merge true)]
        (is (= 0 (:value recovered)))
        (is (= [] (:errors recovered)))
        (is (= ["recovered from 1 error: bad"] (map :value (:logs recovered))))))
    (testing "without log-recovery? nothing is logged"
      (is (= [] (:logs (@#'recover/replace-failure failed (monad/pure 0) errors :merge false)))))
    (testing "a failed handler bucket logs nothing either"
      (is (= [] (:logs (@#'recover/replace-failure failed (monad/pure nil :errors ["worse"]) errors :merge true)))))))

(deftest recover-with
  (let [failed (monad/pure nil :errors ["bad"])]
    (is (= ["bad" "boom"]
           (->> (@#'recover/recover-with failed (fn [_] (throw (ex-info "boom" {}))) :merge false)
                :errors
                (map :message)))
        "a handler that throws adds its error")
    (is (= 2 (count (:errors (@#'recover/recover-with failed (fn [_] 0) :merge false))))
        "a handler returning a non-bucket adds an error")))
