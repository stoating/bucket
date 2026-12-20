(ns bucket.spouts.emit
  "Printing and writing spill's parts: each part, in order, rendered to
   text (bucket.spouts.render) and shown on stdout or written to the file
   its path function names. Used by bucket.spouts/spill."
  (:require [bucket.types :refer [Bucket ErrorFn LogFn]]
            [bucket.util.output :as output]
            [bucket.spouts.destination :as destination]
            [bucket.spouts.render :as render]
            [clojure.string :as str])
  (:import [java.time Instant]))

(defn- to-stdout!
  {:malli/schema [:=> [:cat :keyword :string] :nil]}
 
  [part text]
  (output/show! (when (render/edn? part) (render/header part)) text))

(defn- to-file!
  {:malli/schema [:=> [:cat :keyword :string :string] :nil]}
 
  [part text file-path]
  (output/write-text! file-path (cond-> text
                                  (and (not (render/edn? part)) (seq text)) (str "\n")))
  (println (str (str/capitalize (name part)) " written to: " file-path)))

(defn emit-parts!
  "Print the parts of `bucket` that `stdout` takes and write those `file` takes, in spill's order."
  {:malli/schema [:=> [:cat Bucket :map :map [:maybe LogFn] [:maybe ErrorFn]] :nil]}
  [bucket stdout file log-fn error-fn]
  (let [time (Instant/now)
        text-for (fn [part chosen] (render/text part bucket (:format chosen) log-fn error-fn))]
    (doseq [part (destination/part-order bucket)]
      (when-let [text (and (destination/listed? stdout part) (text-for part stdout))]
        (to-stdout! part text))
      (when-let [text (and (destination/listed? file part) (text-for part file))]
        (to-file! part text ((:path file) {:bucket bucket
                                           :part part
                                           :ext (render/extension part (:format file))
                                           :time time}))))))
