(ns bucket.log.print
  "Log entries as the lines bucket.log/print and spill print, and how their
   file is named."
  (:require [bucket.util.format :as format]
            [bucket.export :as export]
            [bucket.log.entry :as entry]
            [bucket.util.output :as output]
            [clojure.string :as str]))

(defn lines
  "The lines printed for the logs of `sink` in `log-format`: :text (one
   formatted line per entry, see bucket.util.format/log-text), or a structured
   format of bucket.export (JSON lines, which keep the level as a number)."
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
  "The file name (without extension) for logs in `log-format`: `name` for
   :text, <name>-logs for JSON lines, which may share a directory with the
   errors' JSON lines."
  [name log-format]
  (if (= :text log-format)
    name
    (output/labeled-name name "logs")))

(defn text
  "The `lines` of `sink`'s logs in `log-format`, as one text."
  [sink log-format]
  (str/join "\n" (lines sink log-format)))

(defn naming
  "How the file of `sink`'s logs in `log-format` is named and written (see
   bucket.util.output/print-part!): <name>.log, <name>-logs.jsonl (which may share a
   directory with the errors'), logs.log without a name; ./logs, or
   out/<bucket-name> for a named bucket. JSON lines end with a newline."
  [sink name log-format]
  {:bucket-name (output/sink-name sink)
   :default-dir "logs"
   :base (file-base name log-format)
   :type "logs"
   :ext (extension log-format)
   :file-text (fn [text]
                (cond-> text
                  (and (not= :text log-format) (seq text)) (str "\n")))})
