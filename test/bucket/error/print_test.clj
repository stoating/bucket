(ns bucket.error.print-test
  "Tests of bucket.error.print, error entries as printed text, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket.error.entry :as entry]
            [bucket.error.print :as print]
            [bucket.log.secret :as secret]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(deftest check-error-exit!
  (testing "standard: nil or 0 to 255 is returned"
    (is (nil? (print/check-error-exit! "error/handle" nil)))
    (is (= 0 (print/check-error-exit! "error/handle" 0)))
    (is (= 255 (print/check-error-exit! "error/handle" 255))))
  (testing "edge: out of range, or not a whole number"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: :error-exit must be an exit status from 0 to 255, or nil to keep running, got 256"
                          (print/check-error-exit! "error/handle" 256)))
    (is (thrown? clojure.lang.ExceptionInfo (print/check-error-exit! "error/handle" -1)))
    (is (thrown? clojure.lang.ExceptionInfo (print/check-error-exit! "error/handle" 1.0)))
    (is (thrown? clojure.lang.ExceptionInfo (print/check-error-exit! "error/handle" true)))))

(deftest exit!
  (testing "standard: nil keeps running and prints nothing (a status ends the process: not tested)"
    (is (= "" (with-out-str (is (nil? (print/exit! nil))))))))

(deftest detail-lines
  (let [detail-lines @#'print/detail-lines]
    (testing "standard: origin, cause, data, ex-data, stack trace, in that order"
      (let [ex (ex-info "outer" {:id 7} (ex-info "inner" {}))
            lines (detail-lines {:kind :thrown :exception ex :message "outer" :data {:n 1} :bucket "b1"})]
        (is (= ["  from bucket: b1" "  cause: inner" "  data: {:n 1}" "  ex-data: {:id 7}"] (butlast lines)))
        (is (str/starts-with? (last lines) "  stacktrace:\n"))))
    (testing "edge: a message alone has no details"
      (is (= [] (detail-lines {:kind :reported :message "m"}))))
    (testing "edge: data without a message is the heading itself, not a detail"
      (is (= [] (detail-lines {:kind :reported :data :not-found}))))
    (testing "edge: secrets in data and ex-data are redacted"
      (is (= ["  data: {:pw <redacted>}"] (detail-lines {:kind :reported :message "m" :data {:pw (secret/mark "x")}}))))))

(deftest heading
  (let [heading @#'print/heading]
    (testing "standard: number, kind and description"
      (is (= "error 1/2 (thrown): ExceptionInfo: boom" (heading 2 0 (entry/caught (ex-info "boom" {})))))
      (is (= "error 2/2 (misuse): not a bucket" (heading 2 1 (entry/misuse "not a bucket")))))
    (testing "edge: an entry without a :kind (bucket never makes one) shows none"
      (is (= "error 1/1: no kind" (misusing (fn [] (heading 1 0 {:message "no kind"}))))))))

(deftest error-text
  (testing "standard: the heading, then its details"
    (is (= "error 1/1 (reported): m\n  from bucket: b" (@#'print/error-text 1 0 {:kind :reported :message "m" :bucket "b"})))))

(deftest errors-text
  (testing "standard: each error numbered, then its indented details"
    (let [text (print/errors-text [{:kind :reported :message "first" :bucket "b1"} {:kind :reported :message "second"}])]
      (is (= "error 1/2 (reported): first\n  from bucket: b1\nerror 2/2 (reported): second" text))))
  (testing "edge: none is nil"
    (is (nil? (print/errors-text [])))))

(deftest text
  (let [errors [{:kind :reported :message "bad"}]]
    (testing "standard: the text report"
      (is (= "error 1/1 (reported): bad" (print/text errors :text))))
    (testing "standard: a structured format, one JSON line per error"
      (is (= ["bad" "bad"] ((juxt (fn [o] (get o "message")) (fn [o] (get o "error.message")))
                            (json/parse-string (print/text errors :ecs))))))
    (testing "edge: nothing without errors, in any format"
      (is (nil? (print/text [] :json-lines)))
      (is (nil? (print/text [] :text))))))

(deftest file-naming
  (let [file-naming @#'print/file-naming]
    (testing "standard: <name>.err for text"
      (is (= {:base "job" :type "error" :ext "err"} (file-naming "job" :text))))
    (testing "standard: <name>-errors.jsonl for JSON lines"
      (is (= {:base "job-errors" :type "errors" :ext "jsonl"} (file-naming "job" :ecs))))
    (testing "edge: no name"
      (is (= {:base nil :type "errors" :ext "jsonl"} (file-naming nil :otel))))))

(deftest naming
  (testing "standard: ./errors, the bucket's name and the file's naming"
    (let [n (print/naming {:id "i" :name "job" :meta {} :value nil :logs [] :errors []} nil :text)]
      (is (= {:bucket-name "job" :default-dir "errors" :base nil :type "error" :ext "err"} (dissoc n :file-text)))
      (is (= "x\n" ((:file-text n) "x")))))
  (testing "edge: a vector of errors has no bucket name"
    (is (nil? (:bucket-name (print/naming [] "n" :json-lines))))))
