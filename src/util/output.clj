(ns util.output
  "Sending output to stdout and/or a file per an :out mode, shared by the
   print functions (bucket/print, bucket.log/print, bucket.meta/print,
   bucket.error/handle)."
  (:require [util.format :as format]
            [util.opts :as opts]))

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

(defn labeled-name
  "The base file name for one part written next to others (`label`, e.g.
   \"logs\"): <name>-<label>, so the parts of one bucket don't overwrite
   each other; nil without a name (the file is then named after its type)."
  [name label]
  (some-> name
          (str "-" label)))

(defn write-file!
  "Write `text` to a file for `sink` and return the file's path. The
   directory is `dir`, else out/<name> for a named bucket, else
   `default-dir`; the file is <name>-<type>.<ext> (see `labeled-name`), or
   <type>.<ext> without a name."
  [sink text {:keys [dir name timestamp? default-dir type ext]
              :or {timestamp? true}}]
  (let [bucket-name (when (map? sink) (:name sink))
        chosen-dir (or dir (if bucket-name (str "out/" bucket-name) default-dir))
        path (str chosen-dir "/" (format/filename (labeled-name name type) :timestamp? timestamp? :type type :ext ext))]
    (.mkdirs (java.io.File. ^String chosen-dir))
    (spit path text)
    path))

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
