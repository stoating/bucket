(ns bucket.log.print
  "Log entries as the lines bucket.log/print and spill print, and how their file is named."
  (:require [bucket.types :refer [Format LogSink]]
            [bucket.util.format :as format]
            [bucket.export :as export]
            [bucket.log.entry :as entry]
            [bucket.log.secret :as secret]
            [bucket.util.output :as output]
            [clojure.string :as str]))

(defn lines
  "The lines printed for `sink`'s logs in `log-format`: :text, or JSON lines; secrets redacted."
  {:malli/schema [:=> [:cat LogSink Format] [:sequential :string]]}
  [sink log-format]
  (if (= :text log-format)
    (map (fn [log-entry] (format/log-text (update log-entry :value secret/redact)))
         (entry/logs-of sink))
    (export/lines (export/logs sink log-format))))

(defn- extension
  "The file extension for `log-format`."
  {:malli/schema [:=> [:cat Format] :string]}
  [log-format]
  (if (= :text log-format) "log" "jsonl"))

(defn- file-base
  "`name` for :text, <name>-logs for JSON lines (which may share the errors' directory)."
  {:malli/schema [:=> [:cat [:maybe :string] Format] [:maybe :string]]}
  [name log-format]
  (if (= :text log-format)
    name
    (output/labeled-name name "logs")))

(defn text
  "The `lines` of `sink`'s logs in `log-format`, as one text."
  {:malli/schema [:=> [:cat LogSink Format] :string]}
  [sink log-format]
  (str/join "\n" (lines sink log-format)))

(defn naming
  "print-part!'s naming for `sink`'s logs: <name>.log or <name>-logs.jsonl in ./logs or out/<bucket-name>."
  {:malli/schema [:=> [:cat LogSink [:maybe :string] Format] :map]}
  [sink name log-format]
  {:bucket-name (output/sink-name sink)
   :default-dir "logs"
   :base (file-base name log-format)
   :type "logs"
   :ext (extension log-format)
   :file-text (fn [text]
                (cond-> text
                  (and (not= :text log-format) (seq text)) (str "\n")))})
