(ns util.output
  "Sending output to stdout and/or a file per an :out mode, shared by the
   print functions (bucket/print, bucket.log/print, bucket.meta/print,
   bucket.error/handle)."
  (:require [util.opts :as opts]))

(def modes
  "The :out modes."
  [:none :stdout :file :both])

(def option-keys
  "The options every print function takes: the :out mode and the file
   options."
  #{:out :dir :name :timestamp?})

(defn check-options!
  "Throw when `options` hold keys outside `option-keys` and `extra-keys`, or
   an :out that isn't one of `modes`. Returns `options`."
  [fn-name extra-keys options]
  (let [options (or options {})]
    (opts/check! fn-name (into option-keys extra-keys) options)
    (when (contains? options :out)
      (opts/check-choice! fn-name :out modes (:out options)))
    options))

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
