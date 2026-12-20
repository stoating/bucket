(ns bucket.wrap.wrap-errors-test
  (:require [bucket :as bucket]
            [bucket.wrap :as wrap]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed]]))

(defn add [x y] (+ x y))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(deftest wrap-collects-all-argument-errors
  (testing "every failed argument's errors are returned, tagged with their bucket"
    (let [b1 (bucket/grab 1 :errors [{:message "first failed"}])
          b2 (bucket/grab 2 :errors [{:message "second failed"}])
          resp (wrap/wrap add b1 b2)]
      (is (= ["first failed" "second failed"] (map :message (:errors resp))))
      (is (= [nil (:id b2)] (map :bucket (:errors resp)))
          "the first argument's errors belong to the result; others record their origin")
      (is (= (:id b1) (:id resp))))))

(deftest wrap-rejects-unknown-options
  (testing "a misspelled option throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :throw-if\?"
                          (wrap/wrap {:throw-iff any?} add (bucket/grab 1) (bucket/grab 2)))))
  (testing ":catch-error? is now :throw-if"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option :catch-error\?"
                          (wrap/wrap {:catch-error? false} add 1 2))))
  (testing "the logging options are gone: printing decides what is shown"
    (doseq [option [:log-args? :log-return? :log-function? :log-limits :args-limits :return-limits
                    :check-secrets? :secret-keys :show-return :note-passed? :log-skip?]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option"
                            (wrap/wrap {option false} add 1 2))))))

(defn- add-three [x y z] (+ x y z))

(deftest wrap-short-circuits-on-input-error
  (testing "f is not called when an argument already carries an error"
    (let [ex (Exception. "earlier")
          resp (wrap/wrap add-three
                          (bucket/grab 1)
                          (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "earlier"}])
                          (bucket/grab 3))]
      (is (= [{:kind :reported :exception ex :message "earlier"} {:kind :reported :message "earlier"}]
             (map (fn [x] (dissoc x :bucket)) (:errors resp))))
      (is (nil? (:value resp)) "no value: f never returned one")
      (is (= [[:warning "skipped wrap bucket.wrap.wrap-errors-test/add-three: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs resp)))
          "no trace logs (no --> line): the call never ran, only the skip")
      (is (= [[:skip "bucket.wrap.wrap-errors-test/add-three"]] (map (juxt :kind :fn) (:logs resp)))))))

(deftest wrap-catches-exceptions
  (testing "exceptions become :error, keeping identity, meta and trace logs"
    (let [b1 (bucket/grab 1 :name "job" :meta {:user "bob"})
          resp (wrap/wrap boom b1 (bucket/grab 2))]
      (is (nil? (:value resp)))
      (is (= "explode" (:message (first (:errors resp)))))
      (is (= (:id b1) (:id resp)))
      (is (= "job" (:name resp)))
      (is (= {:user "bob"} (:meta resp)))
      (is (= ["--> bucket.wrap.wrap-errors-test/boom" "args: [1 2]" "<-- bucket.wrap.wrap-errors-test/boom"]
             (printed resp))))))

(deftest wrap-propagates-returned-error
  (testing "an error bucket returned by f becomes the result's error"
    (let [ex (Exception. "nope")
          resp (wrap/wrap (fn [_] (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "nope"}])) (bucket/grab 1))]
      (is (= [{:kind :reported :exception ex :message "nope"} {:kind :reported :message "nope"}] (:errors resp))))))

(deftest wrap-catch-error-off
  (testing ":throw-if any? lets exceptions propagate"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"explode"
                          (wrap/wrap {:throw-if any?} boom 1)))))
