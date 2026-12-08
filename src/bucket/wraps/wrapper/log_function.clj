(ns bucket.wraps.wrapper.log-function
  (:require [bin.defaults :as default]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [clojure.string :as str]))

(defn fn-name
  "Readable name for `f`: its :name metadata, else the demunged class name
   (\"my.ns/my-fn\"), with compiler suffixes such as \"--1234\" removed."
  [f]
  (or (some-> f meta :name str)
      (-> (.getName (class f))
          (clojure.lang.Compiler/demunge)
          (str/replace #"--\d+" ""))))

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
