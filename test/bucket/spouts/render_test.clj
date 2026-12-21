(ns bucket.spouts.render-test
  "Tests of bucket.spouts.render, the text of one part of a bucket, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.spouts.render :as render]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(deftest formatted
  (testing "standard: logs and errors are written in a format"
    (is (= #{:logs :errors} @#'render/formatted))))

(deftest edn?
  (testing "standard: every part but logs, errors and traces"
    (is (true? (render/edn? :value)))
    (is (true? (render/edn? :bucket)))
    (is (false? (render/edn? :logs)))
    (is (false? (render/edn? :traces))))
  (testing "edge: any other key of the bucket"
    (is (true? (render/edn? :extra)))))

(deftest extension
  (testing "standard: log for text, jsonl for JSON lines, edn for the rest"
    (is (= "log" (render/extension :logs :text)))
    (is (= "jsonl" (render/extension :errors :ecs)))
    (is (= "edn" (render/extension :meta :text))))
  (testing "edge: the traces are always JSON lines; EDN parts ignore the format"
    (is (= "jsonl" (render/extension :traces :text)))
    (is (= "edn" (render/extension :value :otel)))))

(deftest header
  (testing "standard: the part's name, capitalized"
    (is (= "=== Bucket Value ===" (render/header :value)))
    (is (= "=== Bucket ===" (render/header :bucket))))
  (testing "edge: a key with dashes"
    (is (= "=== Bucket Previous-buckets ===" (render/header :previous-buckets)))))

(deftest edn-text
  (let [edn-text @#'render/edn-text]
    (testing "standard: pretty EDN"
      (is (= "{:a 1}" (str/trim (edn-text {:a 1})))))
    (testing "edge: secrets redacted, lazy values unrealized"
      (is (= "[<redacted> <lazy, unrealized>]" (str/trim (edn-text [(secret/mark "x") (map inc [1])])))))))

(deftest text
  (let [b (bucket/grab {:a 1} :logs (log/log [] "hello") :errors ["bad"])]
    (testing "standard: logs and errors in a format"
      (is (re-find #"INFO +:hello" (render/text :logs b :text nil nil)))
      (is (= "hello" (get (json/parse-string (render/text :logs b :json-lines nil nil)) "message")))
      (is (str/starts-with? (render/text :errors b :text nil nil) "error 1/1 (reported): bad")))
    (testing "standard: the traces as one OTLP line"
      (is (contains? (json/parse-string (render/text :traces b :text nil nil)) "resourceSpans")))
    (testing "standard: the value, the whole bucket, any key, as EDN"
      (is (= "{:a 1}" (str/trim (render/text :value b :text nil nil))))
      (is (str/includes? (render/text :bucket b :text nil nil) ":id")))
    (testing "standard: the log and error functions apply"
      (is (= "" (render/text :logs b :text (constantly []) nil)) "no lines: empty text, which spill prints as nothing")
      (is (nil? (render/text :errors b :text nil (constantly [])))))
    (testing "edge: no errors gives nil"
      (is (nil? (render/text :errors (bucket/grab 1) :text nil nil))))
    (testing "edge: a key the bucket doesn't have prints nil"
      (is (= "nil" (str/trim (render/text :extra b :text nil nil)))))))
