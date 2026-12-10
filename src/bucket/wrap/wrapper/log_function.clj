(ns bucket.wrap.wrapper.log-function
  "The log-function wrapper of wrap's pipeline: the --> / <-- lines."
  (:require [util.defaults :as default]
            [util.format :as format]
            [bucket.log :as log]
            [bucket.log.entry :as entry]))

(def fn-name
  "Readable name for a function; see `util.format/fn-name`."
  format/fn-name)

(defn log-function
  "Wrap a function to add entry/exit logging using indentation.

   Emits \"-->\"/\"<--\" lines around the wrapped invocation at the caller's
   indent; everything logged in between (args, printed output, the return
   value, nested calls) is indented by `spacing`:

   --> f
       args: [1]
       --> g
           ...
       <-- g (f)
       returning: 2
   <-- f

   The <-- line names the wrapped or funneled function control returns to, if
   any: <-- g (f).

   While the wrapped function runs, `bucket.log.entry/*indent*` is bound to
   the body indent, so wrapped calls made from inside it (which start from
   fresh buckets) nest beneath it.

   Args:
   - f: function (call-bucket -> Bucket)
   - :spacing (optional keyword arg) controls indentation width (default 4)

   Returns: wrapped function with entry/exit logging."
  [f & {:keys [spacing]
        :or {spacing default/spacing}}]
  (let [fname (fn-name f)
        wrapped (fn [bucket]
                  (let [logs (:logs bucket [])
                        call-indent (entry/next-indent logs)
                        body-indent (+ call-indent spacing)
                        entry-logs (log/log logs
                                            (str "--> " fname)
                                            :level :info
                                            :indent call-indent
                                            :indent-next body-indent)
                        caller entry/*caller*
                        response (binding [entry/*indent* body-indent
                                           entry/*caller* fname]
                                   (f (assoc bucket :logs entry-logs)))
                        response-logs (or (:logs response) entry-logs)
                        final-logs (log/log response-logs
                                            (entry/exit-message fname caller false)
                                            :level :info
                                            :indent call-indent
                                            :indent-next call-indent)]
                    (assoc response :logs final-logs)))]
    (with-meta wrapped (meta f))))
