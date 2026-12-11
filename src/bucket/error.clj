(ns bucket.error
  "Error handling helpers for Bucket processing.

   A bucket's :errors is a vector of entries (see bucket.error.entry); the
   bucket has failed when it is non-empty."
  (:require [util.opts :as opts]
            [bucket.error.print :as print]
            [bucket.export :as export]
            [bucket.error.protocol :as protocol]
            [util.output :as output]))

(defn- exit-per!
  "End the process for `exit` :success (status 0) or :fail (status 1);
   :continue does nothing."
  [exit]
  (case exit
    :success (do (println "exit with status success")
                 (System/exit 0))
    :fail (do (println "exit with status fail")
              (System/exit 1))
    nil))

(defn handle
  "Report the errors of a sink (error vector or bucket) and optionally exit.

   Args:
   - sink: error vector or bucket
   - out: :none, :stdout, :file, or :both (default :both)
   - dir, name, timestamp?: file options, see bucket.error.print/->file
   - exit: :continue (default), :success or :fail - what to do when there
     are errors. :success and :fail end the process with System/exit (status
     0 or 1); only use them in scripts, never in a REPL
   - format: :text (default) the human-readable report | :json-lines | :ecs |
     :otel, the structured formats of bucket.export (files get the .jsonl
     extension)"
  [sink & args]
  (let [{:keys [out exit format] :or {out :both exit :continue format :text} :as options} (opts/keyword-args "error/handle" args)]
    (output/check-options! "error/handle" #{:exit :format} options)
    (opts/check-choice! "error/handle" :exit [:continue :success :fail] exit)
    (export/check-format! "error/handle" format :text)
    (let [errors (protocol/-current-errors sink)]
      (when (seq errors)
        (output/emit! out
                      (fn [] (print/->stdout sink format))
                      (fn [] (apply print/->file sink :format format (output/file-args options))))
        (exit-per! exit)))))

(defn ?
  "True when the sink (error vector or bucket) has any errors."
  [sink]
  (->> sink
       protocol/-current-errors
       seq
       boolean))
