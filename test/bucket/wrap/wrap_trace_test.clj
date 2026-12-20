(ns bucket.wrap.wrap-trace-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed]]))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(deftest trace
  (testing "a step in, a step out: the trace lines around the step's own logs"
    (let [checked (fn [x] (log/info (bucket/grab x) "checked"))
          made ((wrap/trace checked :fn-name "check") 1)]
      (is (= 1 (:value made)))
      (is (= ["--> check" "args: [1]" "checked" "returning: 1" "<-- check"] (printed made)))))
  (testing "a failed step: no returning: line, the <-- line names the error"
    (let [made ((wrap/trace (wrap/step boom) :fn-name "boom") 1)]
      (is (bucket/failed? made))
      (is (= ["--> boom" "args: [1]" "<-- boom"] (printed made)))))
  (testing "a step that throws: the exception is the error"
    (is (= [:thrown] (map :kind (:errors ((wrap/trace (fn [_] (throw (ex-info "out" {})))) 1))))))
  (testing ":throw-if any? lets it through"
    (is (thrown? clojure.lang.ExceptionInfo ((wrap/trace (fn [_] (throw (ex-info "out" {}))) :throw-if any?) 1))))
  (testing "secrets in the arguments stay marked and are hidden from what is recorded"
    (let [made ((wrap/trace (fn [pw] (log/info (bucket/grab (secret/secret? pw)) (str "got " (secret/reveal pw)))))
                (secret/mark "hunter22"))]
      (is (true? (:value made)))
      (is (not (str/includes? (pr-str (:logs made)) "hunter22")))))
  (testing "options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"trace: unknown option :capture-stdout\?"
                          (misusing (fn [] (wrap/trace inc :capture-stdout? true)))))))
