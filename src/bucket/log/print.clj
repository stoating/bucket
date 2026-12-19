(ns bucket.log.print
  "Log entries as the lines bucket.log/print and spill print, and how their file is named."
  (:require [bucket.util.format :as format]
            [bucket.export :as export]
            [bucket.log.entry :as entry]
            [bucket.util.output :as output]
            [clojure.string :as str]))

(defn lines
  "The lines printed for `sink`'s logs in `log-format`: :text, or JSON lines."
  [sink log-format]
  (if (= :text log-format)
    (map format/log-text
         (entry/logs-of sink))
    (export/lines (export/logs sink log-format))))

(defn- extension
  "The file extension for `log-format`."
  [log-format]
  (if (= :text log-format) "log" "jsonl"))

(defn- file-base
  "`name` for :text, <name>-logs for JSON lines (which may share the errors' directory)."
  [name log-format]
  (if (= :text log-format)
    name
    (output/labeled-name name "logs")))

(defn text
  "The `lines` of `sink`'s logs in `log-format`, as one text."
  [sink log-format]
  (str/join "\n" (lines sink log-format)))

(defn naming
  "print-part!'s naming for `sink`'s logs: <name>.log or <name>-logs.jsonl in ./logs or out/<bucket-name>."
  [sink name log-format]
  {:bucket-name (output/sink-name sink)
   :default-dir "logs"
   :base (file-base name log-format)
   :type "logs"
   :ext (extension log-format)
   :file-text (fn [text]
                (cond-> text
                  (and (not= :text log-format) (seq text)) (str "\n")))})
