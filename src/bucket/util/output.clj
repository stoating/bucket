(ns bucket.util.output
  "Sending a print function's text to stdout and/or a file per its :out mode, and capturing what a function prints."
  (:require [bucket.types :refer [OutputMode PrintOptions Thunk]]
            [clojure.string :as str]
            [bucket.util.format :as format]
            [bucket.opts :as opts]))

(defn capturing
  "[what `thunk` returns, the non-blank lines it printed]; with `capture?` false, nothing is captured."
  {:malli/schema [:function
                 [:=> [:cat Thunk] [:tuple :any [:sequential :string]]]
                 [:=> [:cat [:maybe :boolean] Thunk] [:tuple :any [:sequential :string]]]]}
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
  "The options every print function takes: :out and the file options."
  #{:out :dir :name :timestamp?})

(defn check-options!
  "Throw unless `options` hold only `option-keys` and `extra-keys`, with a valid :out."
  {:malli/schema [:=> [:cat :string coll? [:maybe :map]] :map]}
  [fn-name extra-keys options]
  (let [options (or options {})]
    (opts/check! fn-name (into option-keys extra-keys) options)
    (when (contains? options :out)
      (opts/check-choice! fn-name :out modes (:out options)))
    options))

(defn labeled-name
  "<name>-<label>, so the parts of one bucket don't overwrite each other; nil without a name."
  {:malli/schema [:=> [:cat [:maybe :string] :string] [:maybe :string]]}
  [name label]
  (some-> name
          (str "-" label)))

(defn part-name
  "<name>-<label> for a part of `bucket`, the name defaulting to its :name, else its :id."
  {:malli/schema [:=> [:cat [:maybe :map] [:maybe :string] :string] [:maybe :string]]}
  [bucket name label]
  (labeled-name (or name (:name bucket) (:id bucket)) label))

(defn sink-name
  "The :name of `sink` when it is a bucket (a map), else nil."
  {:malli/schema [:=> [:cat :any] [:maybe :string]]}
  [sink]
  (when (map? sink)
    (:name sink)))

(defn- output-dir
  "`dir`, else out/<bucket-name> for a named bucket, else `default-dir`."
  {:malli/schema [:=> [:cat [:maybe :string] [:maybe :string] [:maybe :string]] [:maybe :string]]}
  [dir bucket-name default-dir]
  (cond
    dir dir
    bucket-name (str "out/" bucket-name)
    :else default-dir))

(defn write-text!
  "Write `text` to `path`, making its directories; returns the path."
  {:malli/schema [:=> [:cat :string :string] :string]}
  [path text]
  (let [file (java.io.File. ^String path)]
    (some-> (.getParentFile file) .mkdirs)
    (spit file text)
    path))

(defn write-file!
  "Write `text` to a file named from :dir, :bucket-name, :default-dir, :base,
   :timestamp? (nil means true), :type and :ext; returns its path."
  {:malli/schema [:=> [:cat :string [:map
                                      [:dir {:optional true} [:maybe :string]]
                                      [:bucket-name {:optional true} [:maybe :string]]
                                      [:default-dir {:optional true} [:maybe :string]]
                                      [:base {:optional true} [:maybe :string]]
                                      [:timestamp? {:optional true} [:maybe :boolean]]
                                      [:type {:optional true} [:maybe :string]]
                                      [:ext :string]]]
                  :string]}
  [text {:keys [dir bucket-name default-dir base timestamp? type ext]}]
  (let [chosen-dir (output-dir dir bucket-name default-dir)
        filename (format/filename base {:timestamp? (not (false? timestamp?)) :type type :ext ext})]
    (write-text! (str chosen-dir "/" filename) text)))

(defn emit!
  "Call `to-stdout!` and/or `to-file!` per output mode `out`."
  {:malli/schema [:=> [:cat OutputMode Thunk Thunk] :any]}
  [out to-stdout! to-file!]
  (case out
    :none nil
    :stdout (to-stdout!)
    :file (to-file!)
    :both (do (to-stdout!)
              (to-file!))))

(defn show!
  "Print `text` under `header` (after a blank line) when given, else as it is unless blank."
  {:malli/schema [:=> [:cat [:maybe :string] :string] :nil]}
  [header text]
  (if header
    (do (println (str "\n" header))
        (print text)
        (flush))
    (when-not (str/blank? text)
      (println text))))

(defn print-part!
  "Show `text` on stdout and/or write it to the file `naming` names, per
   `options` (:out, :dir, :name, :timestamp?). `naming` may add :header,
   :file-text and :announce. Nothing when `text` is nil."
  {:malli/schema [:=> [:cat [:maybe :string] PrintOptions :map] :any]}
  [text {:keys [out dir timestamp?] :or {out :both}} {:keys [header file-text announce] :as naming}]
  (when (some? text)
    (emit! out
           (fn [] (show! header text))
           (fn []
             (let [path (write-file! ((or file-text identity) text)
                                     (assoc naming :dir dir :timestamp? timestamp?))]
               (when announce
                 (println (str announce ": " path))))))))
