(ns bucket.log.print-test
  "Tests of bucket.log.print, the lines bucket.log/print prints and how its
   file is named, one deftest per function: the standard calls first, then
   the edge cases."
  (:require [bucket :as bucket]
            [bucket.log.print :as log-print]
            [bucket.util.format :as format]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private logs [{:depth 0 :time 0 :level :info :value "hello"}])

(deftest lines
  (testing "standard: :text, one formatted line per entry"
    (is (= [(format/log-text (first logs))] (log-print/lines logs :text))))
  (testing "standard: a structured format, one JSON line per entry"
    (is (= 1 (count (log-print/lines logs :ecs))))
    (is (str/includes? (first (log-print/lines logs :json-lines)) "\"message\":\"hello\"")))
  (testing "edge: the indent is only for text lines"
    (is (not (str/includes? (first (log-print/lines [(assoc (first logs) :indent 2)] :json-lines)) "indent"))))
  (testing "edge: secrets in a value are redacted, key names kept"
    (is (str/ends-with? (first (log-print/lines [{:depth 0 :time 0 :level :info :value {:password "pw"}}] :text))
                        "{:password <redacted>}"))
    (is (str/ends-with? (first (log-print/lines [{:depth 0 :time 0 :level :info :value "https://u:pw@x.com"}] :text))
                        "https://u:<redacted>@x.com")))
  (testing "edge: a bucket's logs"
    (is (= (log-print/lines logs :text) (log-print/lines (bucket/grab 1 :logs logs) :text)))))

(deftest extension
  (testing "standard: .log for text, .jsonl for the structured formats"
    (is (= "log" (@#'log-print/extension :text)))
    (is (= "jsonl" (@#'log-print/extension :otel)))))

(deftest file-base
  (let [file-base @#'log-print/file-base]
    (testing "standard: the name for text"
      (is (= "job" (file-base "job" :text))))
    (testing "standard: <name>-logs for JSON lines, which may share a directory with the errors'"
      (is (= "job-logs" (file-base "job" :ecs))))
    (testing "edge: no name"
      (is (nil? (file-base nil :ecs)))
      (is (nil? (file-base nil :text))))))

(deftest text
  (testing "standard: the lines joined, without a final newline"
    (is (= (str (format/log-text (first logs)) "\n" (format/log-text (first logs)))
           (log-print/text (into logs logs) :text))))
  (testing "edge: no logs, no text"
    (is (= "" (log-print/text [] :text)))))

(deftest naming
  (testing "standard: ./logs, <name>.log"
    (is (= {:bucket-name nil :default-dir "logs" :base "job" :type "logs" :ext "log"}
           (dissoc (log-print/naming logs "job" :text) :file-text))))
  (testing "standard: a named bucket's logs go under out/<bucket-name>"
    (is (= "job" (:bucket-name (log-print/naming (bucket/grab 1 :name "job") nil :text)))))
  (testing "edge: JSON lines files end with a newline, text files don't; no lines, no newline"
    (let [file-text (fn [text log-format] ((:file-text (log-print/naming nil nil log-format)) text))]
      (is (= "a\nb" (file-text "a\nb" :text)))
      (is (= "{}\n{}\n" (file-text "{}\n{}" :json-lines)))
      (is (= "" (file-text "" :json-lines))))))
