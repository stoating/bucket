(ns util.output
  "Sending output to stdout and/or a file per an :out mode, shared by the
   print functions (bucket/print, bucket.log/print, bucket.meta/print,
   bucket.error/handle).")

(def modes
  "The :out modes."
  [:none :stdout :file :both])

(defn file-args
  "The file options given in `opts` (:dir, :name, :timestamp?) as keyword
   arguments for a ->file function. Options left out (nil) are not passed, so
   the ->file defaults apply."
  [opts]
  (->> (select-keys opts [:dir :name :timestamp?])
       (remove (fn [[_ v]] (nil? v)))
       (apply concat)))

(defn emit!
  "Call `to-stdout!` and/or `to-file!` (no-argument functions) per output mode
   `out`. Returns what the last one called returned; nil for :none."
  [out to-stdout! to-file!]
  (case out
    :none nil
    :stdout (to-stdout!)
    :file (to-file!)
    :both (do (to-stdout!)
              (to-file!))))
