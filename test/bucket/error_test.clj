(ns bucket.error-test
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [bucket.error.entry :as error-entry]
            [bucket.error.print :as error-print]
            [bucket.wrap]
            [clojure.java.io :as io]
            [clojure.spec.alpha :as s]
            [clojure.spec.test.alpha :as stest]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(deftest make-test
  (testing "normalizes each kind of error value into an entry map"
    (let [ex (RuntimeException. "Test error")]
      (is (= {:kind :reported :exception ex :message "Test error"} (error-entry/make ex))
          "an exception your code gives is reported: only bucket's catches are :thrown")
      (is (= {:kind :reported :message "bad input"} (error-entry/make "bad input")))
      (is (= {:kind :reported :message "m" :code 7} (error-entry/make {:message "m" :code 7})))
      (is (= {:kind :reported} (error-entry/make nil)) "nil is still an error, just without details")
      (is (= {:kind :reported :data :not-found} (error-entry/make :not-found)))))
  (testing "a map keeps its :kind; without one it is :reported"
    (let [ex (RuntimeException. "boom")]
      (is (= {:kind :misuse :message "m"} (error-entry/make {:kind :misuse :message "m"})))
      (is (= {:kind :reported :exception ex} (error-entry/make {:exception ex})))))
  (testing "making an entry twice changes nothing"
    (let [entry (error-entry/make "x")]
      (is (= entry (error-entry/make entry)))))
  (testing "an unknown :kind throws, naming the kinds"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"error entry: :kind must be one of :reported, :thrown, :invalid or :misuse, got :oops"
                          (error-entry/make {:kind :oops})))))

(deftest with-kind
  (let [with-kind @#'error-entry/with-kind
        e (ex-info "e" {})]
    (is (= {:kind :reported :message "m"} (with-kind {:message "m"})))
    (is (= {:kind :reported :exception e} (with-kind {:exception e})))
    (is (= {:kind :thrown :exception e} (with-kind {:kind :thrown :exception e})))
    (is (= {:kind :misuse} (with-kind {:kind :misuse})))
    (is (= {:kind :invalid :message "m"} (with-kind {:kind :invalid :message "m"})))
    (is (thrown? clojure.lang.ExceptionInfo (with-kind {:kind :other})))))

(deftest unknown-kind-error
  (is (= {:kind :x} (ex-data (@#'error-entry/unknown-kind-error :x)))))

(deftest caught-test
  (testing "a caught exception is :thrown"
    (let [ex (ex-info "boom" {})]
      (is (= {:kind :thrown :exception ex :message "boom"} (error-entry/caught ex)))))
  (testing "unless it is marked as invalid data: then it is :invalid"
    (let [ex (ex-info "no plan called platinum" {:bucket.error/invalid true :plan "platinum"})]
      (is (= {:kind :invalid :exception ex :message "no plan called platinum"} (error-entry/caught ex)))))
  (testing "a validation library's own exceptions aren't recognised: they are often a caller's bug"
    (is (= :thrown (:kind (error-entry/caught (ex-info ":malli.core/invalid-input" {:type :malli.core/invalid-input})))))
    (is (= :thrown (:kind (error-entry/caught (ex-info "did not conform" {:clojure.spec.alpha/problems []})))))))

(deftest cause-chain
  (let [cause-chain @#'error-entry/cause-chain
        inner (ex-info "inner" {})
        outer (ex-info "outer" {} inner)]
    (is (= [outer inner] (cause-chain outer)))
    (is (= [inner] (cause-chain inner)))))

(deftest marked?
  (let [marked? @#'error-entry/marked?]
    (is (marked? (ex-info "x" {:bucket.error/invalid true})))
    (is (not (marked? (ex-info "x" {:bucket.error/invalid "yes"}))) "only true marks it")
    (is (not (marked? (ex-info "x" {}))))
    (is (not (marked? (RuntimeException. "no ex-data"))))
    (is (not (marked? (ex-info "outer" {} (ex-info "inner" {:bucket.error/invalid true}))))
        "looks at the exception itself, not its causes")))

(deftest marked-invalid?
  (is (error-entry/marked-invalid? (ex-info "x" {error-entry/invalid-key true})))
  (is (error-entry/marked-invalid? (ex-info "while saving" {} (ex-info "bad plan" {:bucket.error/invalid true})))
      "a marked exception rethrown wrapped still counts")
  (is (not (error-entry/marked-invalid? (ex-info "boom" {}))))
  (is (not (error-entry/marked-invalid? (ArithmeticException. "Divide by zero")))))

(deftest invalid-test
  (is (= {:kind :invalid :message "too young"} (error-entry/invalid "too young" nil)))
  (is (= {:kind :invalid :message "too young" :data {:age 15}} (error-entry/invalid "too young" {:age 15})))
  (is (= {:kind :invalid :message "m" :data false} (error-entry/invalid "m" false))
      "false is an explanation too; only nil means none"))

(deftest misuse-test
  (is (= {:kind :misuse :message "wrong"} (error-entry/misuse "wrong"))))

(deftest kind-predicates-test
  (let [reported (error-entry/make "no email")
        thrown (error-entry/caught (ex-info "boom" {}))
        invalid (error-entry/invalid "too young" nil)
        misuse (error-entry/misuse "not a bucket")
        entries [reported thrown invalid misuse]]
    (testing "bucket.error/reported?, thrown?, invalid? and misuse? each accept one kind"
      (is (= [true false false false] (map error/reported? entries)))
      (is (= [false true false false] (map error/thrown? entries)))
      (is (= [false false true false] (map error/invalid? entries)))
      (is (= [false false false true] (map error/misuse? entries))))
    (testing "the same predicates in bucket.error.entry"
      (is (error-entry/reported? reported))
      (is (error-entry/thrown? thrown))
      (is (error-entry/invalid? invalid))
      (is (error-entry/misuse? misuse)))))

(deftest kinds-in-buckets-test
  (testing "bucket marks its own errors with their kind"
    (is (= [:thrown] (->> (bucket/pass (bucket/grab 1) (fn [_] (throw (ex-info "boom" {}))))
                          :errors
                          (map :kind))))
    (is (= [:misuse] (->> (bucket/pass (bucket/grab 1) inc)
                          :errors
                          (map :kind))))
    (is (= [:misuse] (->> (bucket/consolidate (bucket/grab 1))
                          :errors
                          (map :kind))))
    (is (= [:reported :reported] (->> (bucket/grab nil :errors ["no email" (ex-info "timed out" {})])
                                      :errors
                                      (map :kind)))
        "exceptions your code puts in :errors are reported, not thrown")
    (is (= [:thrown] (->> ((bucket.wrap/wrap (fn [] (throw (ex-info "boom" {})))))
                          :errors
                          (map :kind)))
        "wrap catches through the instance's throw-error")
    (is (= [:thrown] (->> (bucket/fill (fn [] (throw (ex-info "boom" {}))))
                          :errors
                          (map :kind))))
    (is (= [:thrown] (->> ((bucket/bucketize (fn [_] (throw (ex-info "boom" {})))) (bucket/grab 1))
                          :errors
                          (map :kind))))))

(defn- spec-checked-age [age] age)
(s/fdef spec-checked-age :args (s/cat :age int?))

(deftest invalid-in-buckets-test
  (testing "check marks a rejected value :invalid"
    (is (= [:invalid] (->> (bucket/check (bucket/grab 15) (fn [age] (>= age 18)))
                           :errors
                           (map :kind)))))
  (testing "a marked exception thrown inside a step or fill is :invalid"
    (let [find-plan (fn [plan] (throw (ex-info (str "no plan called " plan) {:bucket.error/invalid true})))]
      (is (= [:invalid] (->> (bucket/pass (bucket/grab "platinum") find-plan)
                             :errors
                             (map :kind))))
      (is (= [:invalid] (->> (bucket/fill find-plan "platinum")
                             :errors
                             (map :kind))))))
  (testing "an instrumented function called with bad arguments is a bug in the caller: :thrown"
    (stest/instrument `spec-checked-age)
    (try
      (is (= [:thrown] (->> (bucket/pass (bucket/grab "15") (fn [age] (bucket/grab (spec-checked-age age))))
                            :errors
                            (map :kind))))
      (finally
        (stest/unstrument `spec-checked-age))))
  (testing "recover's :recover-if can pick out invalid data"
    (let [too-young (bucket/check (bucket/grab 15) (fn [age] (>= age 18)))]
      (is (= :guest (:value (bucket/recover too-young (fn [_errors] (bucket/grab :guest)) :recover-if error/invalid?))))
      (is (bucket/failed? (bucket/recover too-young (fn [_errors] (bucket/grab :guest)) :recover-if error/thrown?))))))

(deftest normalize-test
  (testing "normalizes a vector of errors"
    (is (= [] (error-entry/normalize nil)))
    (is (= [{:kind :reported} {:kind :reported :message "x"}] (error-entry/normalize [nil "x"])))
    (is (= [{:kind :reported :message "x"}] (error-entry/normalize '("x")))))
  (testing "a bare error instead of a vector is rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector"
                          (error-entry/normalize (Exception. "x"))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector"
                          (error-entry/normalize "x")))))

(deftest stacktrace-and-describe-test
  (testing "stacktrace is rendered from the exception"
    (let [st (error-entry/stacktrace {:kind :reported :exception (RuntimeException. "Boom")})]
      (is (str/includes? st "RuntimeException"))
      (is (str/includes? st "Boom")))
    (is (nil? (error-entry/stacktrace {:kind :reported :message "no exception"}))))
  (testing "describe gives a one-line summary"
    (is (= "RuntimeException: Boom" (error-entry/describe (error-entry/make (RuntimeException. "Boom")))))
    (is (= "bad input" (error-entry/describe {:kind :reported :message "bad input"})))
    (is (= ":not-found" (error-entry/describe {:kind :reported :data :not-found})))
    (is (= "(no details)" (error-entry/describe {:kind :reported})))))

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

(deftest handle-stdout-test
  (testing "no errors prints nothing"
    (is (empty? (with-out-str (error/handle [] :out :stdout)))))

  (testing "prints each error with its stacktrace"
    (let [output (with-out-str
                   (error/handle [(RuntimeException. "Test logging error") "extra context"]
                                 :out :stdout))]
      (is (str/includes? output "error 1/2 (reported): RuntimeException: Test logging error"))
      (is (str/includes? output "stacktrace:"))
      (is (str/includes? output "error 2/2 (reported): extra context"))))

  (testing ":out :none prints nothing"
    (is (empty? (with-out-str (error/handle [(Exception. "Silent")] :out :none)))))

  (testing "prints the exception cause"
    (let [ex (RuntimeException. "Wrapper error" (IllegalArgumentException. "Root cause"))
          output (with-out-str (error/handle [ex] :out :stdout))]
      (is (str/includes? output "cause: Root cause"))))

  (testing "a message-only error has no stacktrace"
    (let [output (with-out-str (error/handle ["just a message"] :out :stdout))]
      (is (str/includes? output "error 1/1 (reported): just a message"))
      (is (not (str/includes? output "stacktrace:")))))

  (testing "operates on buckets and shows ex-data"
    (let [output (with-out-str
                   (error/handle (bucket/grab nil :errors [(ex-info "Bucket error" {:id 7})])
                                 :out :stdout))]
      (is (str/includes? output "Bucket error"))
      (is (str/includes? output "ex-data: {:id 7}"))))

  (testing "unknown options are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :error-exit"
                          (misusing (fn [] (error/handle [] :error-exitt 1)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: :error-exit must be an exit status from 0 to 255"
                          (misusing (fn [] (error/handle [] :error-exit 256)))))))

(deftest handle-file-output-test
  (testing ":out :file writes the error text"
    (let [test-dir (str th/test-temp-root "/errors")]
      (error/handle [(RuntimeException. "File output test")] :out :file :dir test-dir
                    :timestamp? false :name "test")
      (let [content (slurp (io/file (str test-dir "/test.err")))]
        (is (str/includes? content "error 1/1 (reported): RuntimeException: File output test"))
        (is (str/includes? content "stacktrace:")))))

  (testing "timestamped file names"
    (let [test-dir (str th/test-temp-root "/errors-ts")]
      (error/handle [(Exception. "Timestamp test")] :out :file :dir test-dir :timestamp? true)
      (let [files (.listFiles (io/file test-dir))]
        (is (= 1 (count files)))
        (is (str/ends-with? (.getName (first files)) ".err")))))

  (testing ":out :both writes stdout and file"
    (let [test-dir (str th/test-temp-root "/errors-both")
          stdout (with-out-str
                   (error/handle [(Exception. "Both output test")] :out :both :dir test-dir
                                 :timestamp? false :name "both-test"))]
      (is (str/includes? stdout "Both output test"))
      (is (str/includes? (slurp (io/file (str test-dir "/both-test.err"))) "Both output test"))))

  (testing ":out :none writes nothing"
    (let [test-dir (str th/test-temp-root "/errors-none")]
      (error/handle [(Exception. "None")] :out :none :dir test-dir)
      (is (not (.exists (io/file test-dir)))))))

(deftest errors-text-layout
  (testing "each error gets a numbered heading, then its indented details"
    (let [text (error-print/errors-text [{:kind :reported :message "first" :bucket "b1"} {:kind :reported :message "second"}])]
      (is (str/starts-with? text "error 1/2 (reported): first\n  from bucket: b1\nerror 2/2 (reported): second")))))

(deftest not-a-vector-error
  (let [error (@#'bucket.error.entry/not-a-vector-error (Exception. "bare"))]
    (is (= ":errors must be a vector of errors, got java.lang.Exception; wrap a single error in a vector: [x]"
           (ex-message error)))
    (is (instance? Exception (:errors (ex-data error))))))

(deftest describe-all
  (is (= "bad; ExceptionInfo: worse"
         (error-entry/describe-all ["bad" {:exception (ex-info "worse" {}) :message "worse"}])))
  (is (= "" (error-entry/describe-all []))))

(deftest text
  (let [errors [{:message "bad"}]]
    (is (str/includes? (error-print/text errors :text) "error 1/1 (reported): bad"))
    (is (= ["bad" "bad"] ((juxt (fn [o] (get o "message")) (fn [o] (get o "error.message")))
                          (json/parse-string (error-print/text errors :ecs))))
        "ECS: one JSON line")
    (is (nil? (error-print/text [] :json-lines)) "nothing without errors")))

(deftest handle-format
  (testing ":format writes structured lines, files as .jsonl"
    (let [test-dir (str th/test-temp-root "/errors-json")
          stdout (with-out-str
                   (error/handle [{:message "bad"}] :out :both :dir test-dir :timestamp? false
                                 :name "job" :format :json-lines))]
      (is (= "bad" (get (json/parse-string stdout) "message")))
      (is (= (dissoc (json/parse-string stdout) "time")
             (dissoc (json/parse-string (slurp (io/file test-dir "job-errors.jsonl"))) "time"))
          "the same line (errors get the time of the export)")))
  (testing "an unknown format throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: invalid :format :xml"
                          (misusing (fn [] (error/handle [{:message "bad"}] :format :xml)))))))

(deftest file-naming
  (let [file-naming @#'error-print/file-naming]
    (is (= {:base "job" :type "error" :ext "err"} (file-naming "job" :text)))
    (is (= {:base "job-errors" :type "errors" :ext "jsonl"} (file-naming "job" :ecs)))
    (is (= {:base nil :type "errors" :ext "jsonl"} (file-naming nil :otel)))))

(deftest heading
  (let [heading @#'error-print/heading]
    (is (= "error 1/2 (thrown): ExceptionInfo: boom"
           (heading 2 0 (error-entry/caught (ex-info "boom" {})))))
    (is (= "error 2/2 (misuse): not a bucket"
           (heading 2 1 (error-entry/misuse "not a bucket"))))
    (is (= "error 1/1: no kind" (misusing (fn [] (heading 1 0 {:message "no kind"}))))
        "an entry without a :kind (bucket never makes one) shows none")))

(defn- thrown-here []
  (try
    (throw (ex-info "boom" {}))
    (catch Exception exception exception)))

(defn- frame-lines [text]
  (->> text
       str/split-lines
       (filter (fn [line] (re-find #"^ +(at )?\S+ \(" line)))))

(deftest check-max-frames!
  (is (nil? (error-entry/check-max-frames! "error/standard" :all)))
  (is (nil? (error-entry/check-max-frames! "error/standard" 0)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/standard: :max-frames must be a whole number, or :all"
                        (error-entry/check-max-frames! "error/standard" -1)))
  (is (thrown? clojure.lang.ExceptionInfo (error-entry/check-max-frames! "error/standard" nil))))

(deftest limit-frames
  (let [exception (thrown-here)
        frames (count (.getStackTrace ^Throwable exception))
        limited (error-entry/limit-frames 2 (error-entry/make exception))
        text (error-entry/stacktrace limited)]
    (testing "two frames, then how many more"
      (is (= 2 (count (frame-lines text))))
      (is (str/includes? text (str "... " (- frames 2) " more frames"))))
    (testing "the exception itself is unchanged"
      (is (= frames (count (.getStackTrace ^Throwable exception)))))
    (testing "nil prints every frame"
      (is (= frames (count (frame-lines (error-entry/stacktrace (error-entry/limit-frames nil limited)))))))
    (testing "a trace already short enough is printed whole"
      (is (not (str/includes? (error-entry/stacktrace (error-entry/limit-frames (inc frames) limited))
                              "more frames"))))
    (testing "printing the entry whole leaves the limit out"
      (is (not (contains? (error-entry/printable limited) ::error-entry/max-frames))))))


(deftest frames-cut?
  (is (@#'error-entry/frames-cut? 2 5))
  (is (not (@#'error-entry/frames-cut? 5 5)))
  (is (not (@#'error-entry/frames-cut? nil 5))))

(deftest handle-error-fn
  (let [failed (bucket/grab nil :errors [(thrown-here) {:kind :misuse :message "misused"}])]
    (testing "5 frames by default"
      (is (= 5 (count (frame-lines (with-out-str (error/handle failed :out :stdout)))))))
    (testing "the error function decides, in every format"
      (is (= 1 (count (frame-lines (with-out-str (error/handle failed :out :stdout :error-fn (error/standard :max-frames 1)))))))
      (is (not (str/includes? (with-out-str (error/handle failed :out :stdout :error-fn (error/frames :all)))
                              "more frames")))
      (is (str/includes? (with-out-str (error/handle failed :out :stdout :format :json-lines :error-fn (error/frames 1)))
                         "more frames")))
    (testing "left out of what is printed"
      (is (not (str/includes? (with-out-str (error/handle failed :out :stdout :error-fn (error/without :misuse)))
                              "misused")))
      (is (= "" (with-out-str (error/handle failed :out :stdout :error-fn (constantly []))))
          "none printed"))
    (testing "checked"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: :error-fn must be a function"
                            (misusing (fn [] (error/handle failed :out :stdout :error-fn "5"))))))))
