(ns bucket.util.output
  "Sending output to stdout and/or a file per an :out mode, shared by the
   print functions (bucket/print, bucket.log/print, bucket.meta/print,
   bucket.error/handle), and capturing what a function prints."
  (:require [clojure.string :as str]
            [bucket.util.format :as format]
            [bucket.opts :as opts]))

(defn capturing
  "Call `thunk` with what it prints captured: [what it returns, the non-blank
   lines it printed]. With `capture?` false the output goes where it always
   does, and there are no lines."
  ([thunk]
   (capturing true thunk))
  ([capture? thunk]
   (if capture?
     (let [captured (java.io.StringWriter.)
           made (binding [*out* (java.io.PrintWriter. captured true)]
                  (thunk))]
       [made (->> (str captured)
                  str/split-lines
                  (remove str/blank?))])
     [(thunk) []])))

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

(defn part-name
  "The base file name for the part `label` (\"meta\", \"value\", ...) of
   `bucket`: <name>-<label> (see `labeled-name`), where name defaults to the
   bucket's :name, else its :id."
  [bucket name label]
  (labeled-name (or name (:name bucket) (:id bucket)) label))

(defn sink-name
  "The :name of `sink` when it is a bucket (a map), else nil."
  [sink]
  (when (map? sink)
    (:name sink)))

(defn- output-dir
  "Where a file goes: `dir` when given, else out/<bucket-name> for a named
   bucket, else `default-dir`."
  [dir bucket-name default-dir]
  (cond
    dir dir
    bucket-name (str "out/" bucket-name)
    :else default-dir))

(defn write-text!
  "Write `text` to the file at `path`, making its directories, and return
   the path."
  [path text]
  (let [file (java.io.File. ^String path)]
    (some-> (.getParentFile file) .mkdirs)
    (spit file text)
    path))

(defn write-file!
  "Write `text` to a file and return the file's path. Every print function's
   ->file writes through here. Options:
   - :dir, :bucket-name, :default-dir  the directory (see `output-dir`)
   - :base        the file name without extension; nil names the file after
                  :type (see bucket.util.format/filename)
   - :timestamp?  prefix the name with a timestamp (default true; nil, which
                  callers pass for an option the user left out, means true)
   - :type, :ext  the fallback name and the extension"
  [text {:keys [dir bucket-name default-dir base timestamp? type ext]}]
  (let [chosen-dir (output-dir dir bucket-name default-dir)
        filename (format/filename base :timestamp? (not (false? timestamp?)) :type type :ext ext)]
    (write-text! (str chosen-dir "/" filename) text)))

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

(defn show!
  "Print `text` to stdout: under `header` (after a blank line) when given,
   else as it is, unless it is blank."
  [header text]
  (if header
    (do (println (str "\n" header))
        (print text)
        (flush))
    (when-not (str/blank? text)
      (println text))))

(defn print-part!
  "What every print function does with the text of its part: show it on
   stdout (under :header) and/or write it to the file `naming` names (see
   `write-file!`), per the :out mode of `options` (default :both) and its file
   options :dir, :name and :timestamp?. `naming` may hold :file-text (the
   file's text from `text`, default as it is) and :announce (\"Bucket\":
   print \"Bucket written to: <path>\"). Nothing at all when `text` is nil."
  [text {:keys [out dir timestamp?] :or {out :both}} {:keys [header file-text announce] :as naming}]
  (when (some? text)
    (emit! out
           (fn [] (show! header text))
           (fn []
             (let [path (write-file! ((or file-text identity) text)
                                     (assoc naming :dir dir :timestamp? timestamp?))]
               (when announce
                 (println (str announce " written to: " path))))))))
