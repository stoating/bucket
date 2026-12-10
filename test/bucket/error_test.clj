(ns bucket.error-test
  (:require [util.format :as format]
            [bucket :as bucket]
            [bucket.error :as error]
            [bucket.error.entry :as error-entry]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(deftest make-test
  (testing "normalizes each kind of error value into an entry map"
    (let [ex (RuntimeException. "Test error")]
      (is (= {:exception ex :message "Test error"} (error-entry/make ex)))
      (is (= {:message "bad input"} (error-entry/make "bad input")))
      (is (= {:message "m" :code 7} (error-entry/make {:message "m" :code 7})))
      (is (= {} (error-entry/make nil)) "nil is still an error, just without details")
      (is (= {:data :not-found} (error-entry/make :not-found))))))

(deftest normalize-test
  (testing "normalizes a vector of errors"
    (is (= [] (error-entry/normalize nil)))
    (is (= [{} {:message "x"}] (error-entry/normalize [nil "x"])))
    (is (= [{:message "x"}] (error-entry/normalize '("x")))))
  (testing "a bare error instead of a vector is rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector"
                          (error-entry/normalize (Exception. "x"))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector"
                          (error-entry/normalize "x")))))

(deftest stacktrace-and-describe-test
  (testing "stacktrace is rendered from the exception"
    (let [st (error-entry/stacktrace {:exception (RuntimeException. "Boom")})]
      (is (str/includes? st "RuntimeException"))
      (is (str/includes? st "Boom")))
    (is (nil? (error-entry/stacktrace {:message "no exception"}))))
  (testing "describe gives a one-line summary"
    (is (= "RuntimeException: Boom" (error-entry/describe (error-entry/make (RuntimeException. "Boom")))))
    (is (= "bad input" (error-entry/describe {:message "bad input"})))
    (is (= ":not-found" (error-entry/describe {:data :not-found})))
    (is (= "(no details)" (error-entry/describe {})))))

(deftest error?-test
  (testing "any entry means an error, even one without details"
    (is (true? (error/? [(Exception. "test")])))
    (is (true? (error/? ["message only"])))
    (is (true? (error/? [nil])))
    (is (false? (error/? [])))
    (is (false? (error/? nil))))
  (testing "works with buckets"
    (is (true? (error/? (bucket/grab :something :errors [(Exception. "x")]))))
    (is (true? (error/? (bucket/grab nil :errors [nil]))))
    (is (false? (error/? (bucket/grab :ok))))))

(deftest format-error-text-test
  (testing "one line per entry"
    (is (= "Error: Format test error\nError: second"
           (format/error-text [{:exception (Exception. "Format test error") :message "Format test error"}
                               {:message "second"}]))))
  (testing "falls back to the exception message, data, or a placeholder"
    (is (= "Error: from ex" (format/error-text [{:exception (Exception. "from ex")}])))
    (is (= "Error: {:k 1}" (format/error-text [{:data {:k 1}}])))
    (is (= "Error: (no details)" (format/error-text [{}]))))
  (testing "no errors gives nil"
    (is (nil? (format/error-text [])))
    (is (nil? (format/error-text nil)))))

(deftest handle-stdout-test
  (testing "no errors prints nothing"
    (is (empty? (with-out-str (error/handle [] :out :stdout :exit :continue)))))

  (testing "prints each error with its stacktrace"
    (let [output (with-out-str
                   (error/handle [(RuntimeException. "Test logging error") "extra context"]
                                 :out :stdout :exit :continue))]
      (is (str/includes? output "error 1/2: RuntimeException: Test logging error"))
      (is (str/includes? output "stacktrace:"))
      (is (str/includes? output "error 2/2: extra context"))))

  (testing ":out :none prints nothing"
    (is (empty? (with-out-str (error/handle [(Exception. "Silent")] :out :none :exit :continue)))))

  (testing "prints the exception cause"
    (let [ex (RuntimeException. "Wrapper error" (IllegalArgumentException. "Root cause"))
          output (with-out-str (error/handle [ex] :out :stdout :exit :continue))]
      (is (str/includes? output "cause: Root cause"))))

  (testing "a message-only error has no stacktrace"
    (let [output (with-out-str (error/handle ["just a message"] :out :stdout :exit :continue))]
      (is (str/includes? output "error 1/1: just a message"))
      (is (not (str/includes? output "stacktrace:")))))

  (testing "operates on buckets and shows ex-data"
    (let [output (with-out-str
                   (error/handle (bucket/grab nil :errors [(ex-info "Bucket error" {:id 7})])
                                 :out :stdout :exit :continue))]
      (is (str/includes? output "Bucket error"))
      (is (str/includes? output "ex-data: {:id 7}"))))

  (testing "unknown options are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :exit"
                          (error/handle [] :exitt :continue)))))

(deftest handle-file-output-test
  (testing ":out :file writes the error text"
    (let [test-dir (str th/test-temp-root "/errors")]
      (error/handle [(RuntimeException. "File output test")] :out :file :dir test-dir
                    :timestamp? false :name "test" :exit :continue)
      (let [content (slurp (io/file (str test-dir "/test.err")))]
        (is (str/includes? content "error 1/1: RuntimeException: File output test"))
        (is (str/includes? content "stacktrace:")))))

  (testing "timestamped file names"
    (let [test-dir (str th/test-temp-root "/errors-ts")]
      (error/handle [(Exception. "Timestamp test")] :out :file :dir test-dir :timestamp? true :exit :continue)
      (let [files (.listFiles (io/file test-dir))]
        (is (= 1 (count files)))
        (is (str/ends-with? (.getName (first files)) ".err")))))

  (testing ":out :both writes stdout and file"
    (let [test-dir (str th/test-temp-root "/errors-both")
          stdout (with-out-str
                   (error/handle [(Exception. "Both output test")] :out :both :dir test-dir
                                 :timestamp? false :name "both-test" :exit :continue))]
      (is (str/includes? stdout "Both output test"))
      (is (str/includes? (slurp (io/file (str test-dir "/both-test.err"))) "Both output test"))))

  (testing ":out :none writes nothing"
    (let [test-dir (str th/test-temp-root "/errors-none")]
      (error/handle [(Exception. "None")] :out :none :dir test-dir :exit :continue)
      (is (not (.exists (io/file test-dir)))))))
