(ns bucket.export-test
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

(deftest check-format!
  (is (= :ecs (export/check-format! "f" :ecs)))
  (is (= :text (export/check-format! "f" :text :text)) "plus the choices given")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: invalid :format :xml"
                        (export/check-format! "f" :xml))))

(deftest render
  (let [records [{:time 1 :level :info :message "x"}]]
    (is (= 1 (count (@#'export/render records :json-lines))))
    (is (contains? (first (@#'export/render records :ecs)) "@timestamp"))
    (is (contains? (@#'export/render records :otel) :resourceLogs))
    (is (nil? (@#'export/render [] :otel)) "no document without records")))

(deftest logs
  (testing "one object per entry, all in the bucket's trace"
    (let [objects (export/logs priced :json-lines)]
      (is (= (count (:logs priced)) (count objects)))
      (is (= 1 (count (set (map (fn [object] (get object "trace_id")) objects)))))))
  (testing "a bare vector of entries"
    (is (= ["x"] (map (fn [object] (get object "message"))
                      (export/logs [{:depth 0 :time 1 :level :info :value "x"}] :ecs)))))
  (testing "the format is checked"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (export/logs priced :xml)))))))

(deftest errors
  (let [[ecs] (export/errors failed :ecs)]
    (is (= ["clojure.lang.ExceptionInfo" "no price" "{:sku \"kiwi\"}"]
           ((juxt (fn [o] (get o "error.type")) (fn [o] (get o "error.message")) (fn [o] (get o "bucket.error.ex_data"))) ecs))))
  (testing "secrets in error data are redacted"
    (let [secretive (bucket/grab nil :errors [{:message "bad" :data {:card (secret/mark "4242")}}])]
      (is (not (str/includes? (export/text (export/errors secretive :json-lines)) "4242")))))
  (is (= [] (export/errors priced :json-lines))))

(deftest traces
  (let [spans (get-in (export/traces failed) [:resourceSpans 0 :scopeSpans 0 :spans])
        [root call] spans]
    (is (= ["job" "bucket.export-test/price"] (map :name spans)))
    (is (= (:spanId root) (:parentSpanId call)))
    (is (= 2 (get-in root [:status :code])) "the bucket failed")
    (is (= 2 (get-in call [:status :code])) "so did the call")
    (is (= ["exception"] (map :name (:events root))))))

(deftest lines
  (is (= [] (export/lines nil)))
  (is (= ["{\"a\":1}"] (export/lines {:a 1})))
  (is (= ["{\"a\":1}" "{\"a\":2}"] (export/lines [{:a 1} {:a 2}]))))

(deftest text
  (is (= "" (export/text nil)))
  (is (= "{\"a\":1}\n{\"a\":2}\n" (export/text [{:a 1} {:a 2}]))))

(deftest print-traces
  (testing "stdout: one JSON line"
    (let [printed (with-out-str (export/print-traces priced :out :stdout))]
      (is (= 1 (count (str/split-lines printed))))
      (is (contains? (json/parse-string printed) "resourceSpans"))))
  (testing "a file in the bucket's directory"
    (let [dir (str th/test-temp-root "/traces")]
      (is (= priced (export/print-traces priced :out :file :dir dir :timestamp? false)))
      (is (.exists (io/file dir "traces.jsonl")))))
  (testing "options are checked"
    (is (thrown? clojure.lang.ExceptionInfo (misusing (fn [] (export/print-traces priced :format :ecs)))))))
