(ns bucket.error.print
  "Rendering error entries as text, to stdout or an .err file. bucket.error/handle
   is the public front door."
  (:require [util.format :as format]
            [bucket.error.entry :as entry]
            [bucket.error.protocol :as protocol]
            [bucket.log.secret :as secret]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn errors-text
  "Human-readable text for a vector of error entries, or nil when empty."
  [errors]
  (when (seq errors)
    (let [n (count errors)]
      (->> errors
           (map-indexed
            (fn [i {:keys [exception message data bucket] :as e}]
              (->> (cond-> [(str "error " (inc i) "/" n ": " (entry/describe e))]
                     bucket
                     (conj (str "  from bucket: " bucket))

                     (and exception (ex-cause exception))
                     (conj (->> (ex-cause exception)
                                (entry/exception-message e)
                                (str "  cause: ")))

                     (and (some? data) message)
                     (conj (->> data secret/redact pr-str (str "  data: ")))

                     (and exception (seq (ex-data exception)))
                     (conj (->> (entry/exception-data e exception)
                                secret/redact
                                pr-str
                                (str "  ex-data: ")))

                     exception
                     (conj (->> (entry/stacktrace e) str/trimr (str "  stacktrace:\n"))))
                   (str/join "\n"))))
           (str/join "\n")))))

(defn ->stdout
  "Print the errors of a sink (error vector or bucket) to stdout."
  [sink]
  (when-let [text (errors-text (protocol/-current-errors sink))]
    (println text)))

(defn ->file
  "Write the errors of a sink (error vector or bucket) to a file.

   Args:
   - sink: error vector or bucket
   - dir: optional output directory (defaults to ./errors, or out/<bucket-name> for a named bucket)
   - name: optional base filename (without extension)
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)

   Returns the sink unchanged."
  [sink & {:keys [dir name timestamp?]
           :or {timestamp? true}}]
  (let [errors (protocol/-current-errors sink)]
    (when (seq errors)
      (let [bucket-name (when (map? sink) (:name sink))
            chosen-dir (or dir (if bucket-name (str "out/" bucket-name) "errors"))
            filename (format/filename name :timestamp? timestamp? :type "error" :ext "err")]
        (.mkdirs (io/file chosen-dir))
        (spit (str chosen-dir "/" filename) (str (errors-text errors) "\n"))))
    sink))
