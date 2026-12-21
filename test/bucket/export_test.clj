(ns bucket.export-test
  "Tests of bucket.export, a bucket in standard formats, one deftest per
   function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.export :as export]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [test-helpers :as th]))

(use-fixtures :each th/clean-test-temp-fixture)

(defn- price [sku]
  (if (= "kiwi" sku)
    (throw (ex-info "no price" {:sku sku}))
    1.5))

(def ^:private priced (-> (bucket/grab "pear" :name "job")
                          (bucket/pass (wrap/wrap price))))

(def ^:private failed (-> (bucket/grab "kiwi" :name "job")
                          (bucket/pass (wrap/wrap price))))

(deftest formats
  (testing "standard: the structured formats"
    (is (= [:json-lines :ecs :otel] export/formats))))

(deftest check-format!
  (testing "standard: a structured format is returned"
    (is (= :ecs (export/check-format! "f" :ecs))))
  (testing "standard: plus the choices given"
    (is (= :text (export/check-format! "f" :text :text))))
  (testing "edge: anything else throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :format :xml" (export/check-format! "f" :xml)))
    (is (thrown? clojure.lang.ExceptionInfo (export/check-format! "f" :text)))))

(deftest now
  (testing "standard: the current time in millis"
    (let [before (System/currentTimeMillis)]
      (is (<= before (@#'export/now) (System/currentTimeMillis))))))

(deftest render
  (let [records [{:time 1 :level :info :message "x"}]]
    (testing "standard: each format"
      (is (= 1 (count (@#'export/render records :json-lines))))
      (is (contains? (first (@#'export/render records :ecs)) "@timestamp"))
      (is (contains? (@#'export/render records :otel) :resourceLogs)))
    (testing "edge: no records: an empty vector, or no OTLP document"
      (is (= [] (@#'export/render [] :ecs)))
      (is (nil? (@#'export/render [] :otel))))))

(deftest logs
  (testing "standard: one object per entry, all in the bucket's trace"
    (let [objects (export/logs priced :json-lines)]
      (is (= (count (:logs priced)) (count objects)))
      (is (= 1 (count (set (map (fn [object] (get object "trace_id")) objects)))))))
  (testing "standard: a bare vector of entries has no bucket fields"
    (let [[o] (export/logs [{:depth 0 :time 1 :level :info :value "x"}] :ecs)]
      (is (= "x" (get o "message")))
      (is (not (contains? o "trace.id")))))
  (testing "edge: no entries in OTLP is no document"
    (is (nil? (export/logs [] :otel))))
  (testing "edge: the format is checked"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (export/logs priced :xml)))))))

(deftest errors
  (testing "standard: one object per error, the exception's fields filled in"
    (let [[ecs] (export/errors failed :ecs)]
      (is (= ["clojure.lang.ExceptionInfo" "no price" "{:sku \"kiwi\"}"]
             ((juxt (fn [o] (get o "error.type")) (fn [o] (get o "error.message")) (fn [o] (get o "bucket.error.ex_data"))) ecs)))))
  (testing "edge: secrets in error data are redacted"
    (let [secretive (bucket/grab nil :errors [{:message "bad" :data {:card (secret/mark "4242")}}])]
      (is (not (str/includes? (export/text (export/errors secretive :json-lines)) "4242")))))
  (testing "edge: no errors"
    (is (= [] (export/errors priced :json-lines)))))

(deftest traces
  (testing "standard: the bucket the root span, the call its child"
    (let [[root call :as spans] (get-in (export/traces failed) [:resourceSpans 0 :scopeSpans 0 :spans])]
      (is (= ["job" "bucket.export-test/price"] (map :name spans)))
      (is (= (:spanId root) (:parentSpanId call)))
      (is (= 2 (get-in root [:status :code])) "the bucket failed")
      (is (= 2 (get-in call [:status :code])) "so did the call")
      (is (= ["exception"] (map :name (:events root))))))
  (testing "edge: a bucket with no traced calls is the root span alone, status unset"
    (let [spans (get-in (export/traces (bucket/grab 1)) [:resourceSpans 0 :scopeSpans 0 :spans])]
      (is (= 1 (count spans)))
      (is (= {:code 0} (:status (first spans)))))))

(deftest lines
  (testing "standard: one line per map, or one for a document"
    (is (= ["{\"a\":1}" "{\"a\":2}"] (export/lines [{:a 1} {:a 2}])))
    (is (= ["{\"a\":1}"] (export/lines {:a 1}))))
  (testing "edge: nil is none"
    (is (= [] (export/lines nil)))))

(deftest text
  (testing "standard: each line ending in a newline"
    (is (= "{\"a\":1}\n{\"a\":2}\n" (export/text [{:a 1} {:a 2}]))))
  (testing "edge: none is the empty string"
    (is (= "" (export/text nil)))
    (is (= "" (export/text [])))))

(deftest print-traces
  (testing "standard: stdout: one JSON line"
    (let [printed (with-out-str (export/print-traces priced :out :stdout))]
      (is (= 1 (count (str/split-lines printed))))
      (is (contains? (json/parse-string printed) "resourceSpans"))))
  (testing "standard: a file, the bucket returned"
    (let [dir (str th/test-temp-root "/traces")]
      (is (= priced (export/print-traces priced :out :file :dir dir :timestamp? false)))
      (is (.exists (io/file dir "traces.jsonl")))))
  (testing "standard: :name gives <name>-traces.jsonl"
    (let [dir (str th/test-temp-root "/named")]
      (export/print-traces priced :out :file :dir dir :name "nightly" :timestamp? false)
      (is (.exists (io/file dir "nightly-traces.jsonl")))))
  (testing "edge: options are checked"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (export/print-traces priced :format :ecs)))))))
