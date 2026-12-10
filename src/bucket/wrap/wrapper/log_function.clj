(ns bucket.wrap.wrapper.log-function
  "The log-function wrapper of wrap's pipeline: the --> / <-- lines."
  (:require [util.defaults :as default]
            [util.format :as format]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [clojure.string :as str]))

(def fn-name
  "Readable name for a function; see `util.format/fn-name`."
  format/fn-name)

(defn log-function
  "Wrap a function to add entry/exit logging using indentation.

   Emits \"-->\"/\"<--\" trace lines around the wrapped invocation, nested by
   `spacing`. While the wrapped function runs, `bucket.log.entry/*indent*` is
   bound to the trace indent, so wrapped calls made from inside it (which start
   from fresh buckets) nest beneath it.

   Args:
   - f: function (call-bucket -> Bucket)
   - :spacing (optional keyword arg) controls indentation width (default 4)

   Returns: wrapped function with entry/exit logging."
  [f & {:keys [spacing]
        :or {spacing default/spacing}}]
  (let [fname (fn-name f)
        wrapped (fn [bucket]
                  (let [logs (:logs bucket [])
                        base-indent (entry/next-indent logs)
                        indent (+ base-indent spacing)
                        entry-logs (log/log logs
                                            (str "--> " fname)
                                            :level :info
                                            :indent indent
                                            :indent-next indent)
                        response (binding [entry/*indent* indent]
                                   (f (assoc bucket :logs entry-logs)))
                        response-logs (or (:logs response) entry-logs)
                        final-logs (log/log response-logs
                                            (str "<-- " fname)
                                            :level :info
                                            :indent indent
                                            :indent-next base-indent)]
                    (assoc response :logs final-logs)))]
    (with-meta wrapped (meta f))))
