(ns bucket.log.print
  "Printing log entries, to stdout or a .log file. bucket.log/print is the
   public front door."
  (:require [util.format :as format]
            [bucket.export :as export]
            [bucket.log.protocol :as protocol]
            [util.defaults :as default]
            [util.output :as output]
            [clojure.string :as str]))

(defn lines
  "The lines printed for the logs of `sink` in `log-format`: :text (one
   formatted line per entry, indented `spacing` spaces per nesting level),
   or a structured format of bucket.export (JSON lines, which keep the
   level as a number)."
  [sink log-format spacing]
  (if (= :text log-format)
    (map (fn [entry] (format/log-text entry spacing))
         (protocol/-current-logs sink))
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

(defn- file-text
  "The `lines` as a file's contents: JSON lines end with a newline."
  [lines log-format]
  (cond-> (str/join "\n" lines)
    (and (not= :text log-format) (seq lines)) (str "\n")))

(defn ->stdout
  "Print logs from a sink (vector, bucket, etc.) to stdout, in `log-format`
   (default :text), indented `spacing` spaces per nesting level (default
   util.defaults/spacing)."
  ([sink]
   (->stdout sink :text default/spacing))
  ([sink log-format spacing]
   (doseq [line (lines sink log-format spacing)]
     (println line))
   (protocol/-with-logs sink (protocol/-current-logs sink))))

(defn ->file
  "Write logs from a sink (vector, bucket, etc.) to a file.

   Args:
   - sink: any LogSink (log vector, bucket map, nil)
   - dir: optional output directory (defaults to ./logs, or out/<bucket-name> when the sink is a bucket with a name)
   - name: optional base filename (without extension)
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)
   - format: :text (default) or a structured format of bucket.export, written
     to a .jsonl file
   - spacing: spaces per nesting level in :text (default util.defaults/spacing)

   Filename generation (in a JSON format the name is <name>-logs, see
   `file-base`, and the extension .jsonl):
   - If both name and timestamp?: <timestamp>-<name>.log
   - If only timestamp?: <timestamp>.log
   - If only name: <name>.log
   - If neither: logs.log

   Returns the sink unchanged."
  [sink & {:keys [dir name timestamp? format spacing]
           :or {format :text spacing default/spacing}}]
  (-> (lines sink format spacing)
      (file-text format)
      (output/write-file! {:dir dir
                           :bucket-name (output/sink-name sink)
                           :default-dir "logs"
                           :base (file-base name format)
                           :timestamp? timestamp?
                           :type "logs"
                           :ext (extension format)}))
  (protocol/-with-logs sink (protocol/-current-logs sink)))
