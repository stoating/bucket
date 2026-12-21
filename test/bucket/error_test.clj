(ns bucket.error-test
  "Tests of bucket.error, the front door for a bucket's errors, one deftest
   per function: the standard calls first (how buckets make each kind of
   error), then the edge cases. The entries themselves are tested in
   error/entry_test, their text in error/print_test."
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [bucket.error.entry :as entry]
            [bucket.wrap :as wrap]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.spec.alpha :as s]
            [clojure.spec.test.alpha :as stest]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [schema-check :refer [misusing]]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(defn- thrown-here []
  (try
    (throw (ex-info "boom" {}))
    (catch Exception exception exception)))

(defn- frame-lines [text]
  (->> text
       str/split-lines
       (filter (fn [line] (re-find #"^ +(at )?\S+ \(" line)))))

(defn- kinds [b] (map :kind (:errors b)))

(deftest handle
  (testing "standard: prints each error with its stack trace"
    (let [output (with-out-str
                   (error/handle [(RuntimeException. "Test logging error") "extra context"] :out :stdout))]
      (is (str/includes? output "error 1/2 (reported): RuntimeException: Test logging error"))
      (is (str/includes? output "stacktrace:"))
      (is (str/includes? output "error 2/2 (reported): extra context"))))
  (testing "standard: a bucket's errors, with the cause and ex-data"
    (let [ex (ex-info "Bucket error" {:id 7} (IllegalArgumentException. "Root cause"))
          output (with-out-str (error/handle (bucket/grab nil :errors [ex]) :out :stdout))]
      (is (str/includes? output "Bucket error"))
      (is (str/includes? output "cause: Root cause"))
      (is (str/includes? output "ex-data: {:id 7}"))))
  (testing "standard: :out :file writes <name>.err"
    (let [test-dir (str th/test-temp-root "/errors")]
      (error/handle [(RuntimeException. "File output test")] :out :file :dir test-dir :timestamp? false :name "test")
      (let [content (slurp (io/file (str test-dir "/test.err")))]
        (is (str/includes? content "error 1/1 (reported): RuntimeException: File output test"))
        (is (str/includes? content "stacktrace:")))))
  (testing "standard: :out :both writes stdout and file"
    (let [test-dir (str th/test-temp-root "/errors-both")
          stdout (with-out-str
                   (error/handle [(Exception. "Both output test")] :out :both :dir test-dir
                                 :timestamp? false :name "both-test"))]
      (is (str/includes? stdout "Both output test"))
      (is (str/includes? (slurp (io/file (str test-dir "/both-test.err"))) "Both output test"))))
  (testing "standard: :format writes structured lines, files as .jsonl"
    (let [test-dir (str th/test-temp-root "/errors-json")
          stdout (with-out-str
                   (error/handle [{:message "bad"}] :out :both :dir test-dir :timestamp? false
                                 :name "job" :format :json-lines))]
      (is (= "bad" (get (json/parse-string stdout) "message")))
      (is (= (dissoc (json/parse-string stdout) "time")
             (dissoc (json/parse-string (slurp (io/file test-dir "job-errors.jsonl"))) "time"))
          "the same line (errors get the time of the export)")))
  (testing "standard: 5 frames by default; :error-fn decides, in every format"
    (let [failed (bucket/grab nil :errors [(thrown-here) {:kind :misuse :message "misused"}])]
      (is (= 5 (count (frame-lines (with-out-str (error/handle failed :out :stdout))))))
      (is (= 1 (count (frame-lines (with-out-str (error/handle failed :out :stdout :error-fn (error/standard :max-frames 1)))))))
      (is (not (str/includes? (with-out-str (error/handle failed :out :stdout :error-fn (error/frames :all))) "more frames")))
      (is (str/includes? (with-out-str (error/handle failed :out :stdout :format :json-lines :error-fn (error/frames 1)))
                         "more frames"))
      (is (not (str/includes? (with-out-str (error/handle failed :out :stdout :error-fn (error/without :misuse))) "misused")))))
  (testing "edge: no errors, or :out :none, prints nothing"
    (is (= "" (with-out-str (error/handle [] :out :stdout))))
    (is (= "" (with-out-str (error/handle [(Exception. "Silent")] :out :none)))))
  (testing "edge: :out :none writes no file"
    (let [test-dir (str th/test-temp-root "/errors-none")]
      (error/handle [(Exception. "None")] :out :none :dir test-dir)
      (is (not (.exists (io/file test-dir))))))
  (testing "edge: timestamped file names"
    (let [test-dir (str th/test-temp-root "/errors-ts")]
      (error/handle [(Exception. "Timestamp test")] :out :file :dir test-dir :timestamp? true)
      (let [files (.listFiles (io/file test-dir))]
        (is (= 1 (count files)))
        (is (str/ends-with? (.getName ^java.io.File (first files)) ".err")))))
  (testing "edge: a message-only error has no stack trace"
    (is (not (str/includes? (with-out-str (error/handle ["just a message"] :out :stdout)) "stacktrace:"))))
  (testing "edge: an error function leaving every error out prints nothing"
    (is (= "" (with-out-str (error/handle [(thrown-here)] :out :stdout :error-fn (constantly []))))))
  (testing "edge: options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :error-exit"
                          (misusing (fn [] (error/handle [] :error-exitt 1)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: :error-exit must be an exit status from 0 to 255"
                          (misusing (fn [] (error/handle [] :error-exit 256)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: invalid :format :xml"
                          (misusing (fn [] (error/handle [{:message "bad"}] :format :xml)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/handle: :error-fn must be a function"
                          (misusing (fn [] (error/handle [] :out :stdout :error-fn "5")))))))

(deftest standard
  (testing "standard: at most 5 frames of each stack trace, or :max-frames"
    (is (= [5] (map ::entry/max-frames ((error/standard) [(entry/make (thrown-here))]))))
    (is (= [nil] (map ::entry/max-frames ((error/standard :max-frames :all) [(entry/make (thrown-here))])))))
  (testing "edge: checked"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (error/standard :max-frames -1)))))))

(deftest pipeline
  (testing "standard: parts run left to right"
    (is (= [{:kind :thrown :message "b"}]
           ((error/pipeline (error/without :misuse) (error/each (fn [e] (dissoc e :exception))))
            [{:kind :misuse :message "a"} {:kind :thrown :message "b" :exception (ex-info "b" {})}]))))
  (testing "edge: no parts shows every error unchanged"
    (is (= [{:kind :reported :message "a"}] ((error/pipeline) [{:kind :reported :message "a"}])))))

(deftest each
  (testing "standard: f on each error; nil leaves it out"
    (is (= [{:kind :reported :message "A"}]
           ((error/each (fn [e] (when (= "a" (:message e)) (update e :message str/upper-case))))
            [{:kind :reported :message "a"} {:kind :reported :message "b"}])))))

(deftest without
  (testing "standard: the kinds given left out"
    (is (= [:thrown] (map :kind ((error/without :misuse) [{:kind :thrown :message "t"} {:kind :misuse :message "m"}])))))
  (testing "edge: an unknown kind throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid :kind :oops" (misusing (fn [] (error/without :oops)))))))

(deftest frames
  (testing "standard: at most n frames"
    (is (= [2] (map ::entry/max-frames ((error/frames 2) [(entry/make (thrown-here))]))))))

(deftest ?
  (testing "standard: any entry means an error, even one without details"
    (is (true? (error/? [(Exception. "test")])))
    (is (true? (error/? ["message only"])))
    (is (true? (error/? [nil]))))
  (testing "standard: of a bucket"
    (is (true? (error/? (bucket/grab :something :errors [(Exception. "x")]))))
    (is (true? (error/? (bucket/grab nil :errors [nil]))))
    (is (false? (error/? (bucket/grab :ok)))))
  (testing "edge: none, or nil"
    (is (false? (error/? [])))
    (is (false? (error/? nil)))))

(deftest reported?
  (testing "standard: failures your code reported, exceptions too"
    (is (= [:reported :reported] (kinds (bucket/grab nil :errors ["no email" (ex-info "timed out" {})]))))
    (is (every? error/reported? (:errors (bucket/grab nil :errors ["no email" (ex-info "timed out" {})])))))
  (testing "edge: not the other kinds"
    (is (false? (error/reported? (entry/misuse "m"))))))

(deftest error-thrown?
  ;; not named thrown?: clojure.test's (is (thrown? ...)) would read it
  (testing "standard: exceptions bucket caught, in every operation that runs your code"
    (is (= [:thrown] (kinds (bucket/pass (bucket/grab 1) (fn [_] (throw (ex-info "boom" {})))))))
    (is (= [:thrown] (kinds ((wrap/wrap (fn [] (throw (ex-info "boom" {}))))))))
    (is (= [:thrown] (kinds (bucket/fill (fn [] (throw (ex-info "boom" {})))))))
    (is (= [:thrown] (kinds ((bucket/bucketize (fn [_] (throw (ex-info "boom" {})))) (bucket/grab 1)))))
    (is (error/thrown? (first (:errors (bucket/fill (fn [] (throw (ex-info "boom" {})))))))))
  (testing "edge: recover's :recover-if can pick them out"
    (let [too-young (bucket/check (bucket/grab 15) (fn [age] (>= age 18)))]
      (is (bucket/failed? (bucket/recover too-young (fn [_errors] (bucket/grab :guest)) :recover-if error/thrown?))))))

(defn- spec-checked-age [age] age)
(s/fdef spec-checked-age :args (s/cat :age int?))

(deftest invalid?
  (testing "standard: check marks a rejected value :invalid"
    (is (= [:invalid] (kinds (bucket/check (bucket/grab 15) (fn [age] (>= age 18)))))))
  (testing "standard: a marked exception thrown inside a step or fill"
    (let [find-plan (fn [plan] (throw (ex-info (str "no plan called " plan) {:bucket.error/invalid true})))]
      (is (= [:invalid] (kinds (bucket/pass (bucket/grab "platinum") find-plan))))
      (is (= [:invalid] (kinds (bucket/fill find-plan "platinum"))))))
  (testing "standard: recover's :recover-if can pick out invalid data"
    (let [too-young (bucket/check (bucket/grab 15) (fn [age] (>= age 18)))]
      (is (= :guest (:value (bucket/recover too-young (fn [_errors] (bucket/grab :guest)) :recover-if error/invalid?))))))
  (testing "edge: an instrumented function called with bad arguments is a bug in the caller: :thrown"
    (stest/instrument `spec-checked-age)
    (try
      (is (= [:thrown] (kinds (bucket/pass (bucket/grab "15") (fn [age] (bucket/grab (spec-checked-age age)))))))
      (finally
        (stest/unstrument `spec-checked-age)))))

(deftest misuse?
  (testing "standard: bucket reporting a mistake in how it was called"
    (is (= [:misuse] (kinds (bucket/pass (bucket/grab 1) inc))))
    (is (= [:misuse] (kinds (bucket/consolidate (bucket/grab 1)))))
    (is (error/misuse? (first (:errors (bucket/pass (bucket/grab 1) inc))))))
  (testing "edge: not the other kinds"
    (is (false? (error/misuse? (entry/make "m"))))))
