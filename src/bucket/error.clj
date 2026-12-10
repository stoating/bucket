(ns bucket.error
  "Error handling helpers for Bucket processing.

   A bucket's :errors is a vector of entries (see bucket.error.entry); the
   bucket has failed when it is non-empty."
  (:require [util.opts :as opts]
            [bucket.error.print :as print]
            [bucket.error.protocol :as protocol]))

(defn handle
  "Report the errors of a sink (error vector or bucket) and optionally exit.

   Args:
   - sink: error vector or bucket
   - out: :none, :stdout, :file, or :both (default :both)
   - dir, name, timestamp?: file options, see bucket.error.print/->file
   - exit: :continue (default), :success or :fail - what to do when there
     are errors. :success and :fail end the process with System/exit (status
     0 or 1); only use them in scripts, never in a REPL"
  [sink & {:keys [out dir name timestamp? exit]
           :or {out :both exit :continue}
           :as options}]
  (opts/check! "error/handle" #{:out :dir :name :timestamp? :exit} (or options {}))
  (opts/check-choice! "error/handle" :exit [:continue :success :fail] exit)
  (opts/check-choice! "error/handle" :out [:none :stdout :file :both] out)
  (let [errors (protocol/-current-errors sink)
        file-opts (cond-> {}
                    dir (assoc :dir dir)
                    name (assoc :name name)
                    (some? timestamp?) (assoc :timestamp? timestamp?))]
    (when (seq errors)
      (case out
        :none nil
        :stdout (print/->stdout errors)
        :file (apply print/->file sink (apply concat file-opts))
        :both (do
                (print/->stdout errors)
                (apply print/->file sink (apply concat file-opts))))
      (case exit
        :success (do
                   (println "exit with status success")
                   (System/exit 0))
        :fail (do
                (println "exit with status fail")
                (System/exit 1))
        nil))))

(defn ?
  "True when the sink (error vector or bucket) has any errors."
  [sink]
  (->> sink protocol/-current-errors seq boolean))
