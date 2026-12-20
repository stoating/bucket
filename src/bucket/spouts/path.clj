(ns bucket.spouts.path
  "The standard path function, where spill writes each part of a bucket:
   <dir>/<timestamp>-<name>-<part>.<ext>. Used by bucket.spouts."
  (:require [bucket.types :refer [PathFn PathOptions keyword-options]]
            [bucket.util.format :as format]
            [bucket.opts :as opts]
            [bucket.core.options :as options]))

(def ^:private path-keys
  #{:dir :name :timestamp?})

(defn path
  "bucket.spouts/path: the standard path function, <dir>/<timestamp>-<name>-<part>.<ext>."
  {:malli/schema [:=> [:cat (keyword-options PathOptions)] PathFn]}
  [& given-options]
  (let [{:keys [dir name timestamp?] :or {timestamp? true} :as given} (opts/keyword-args "spouts/path" given-options)]
    (opts/check! "spouts/path" path-keys given)
    (options/check-booleans! "spouts/path" [:timestamp?] given)
    (fn [{:keys [bucket part ext time]}]
      (let [base (or name (:name bucket) (:id bucket))]
        (str (or dir ".") "/"
             (when timestamp? (str (format/timestamp-text time) "-"))
             base "-" (clojure.core/name part) "." ext)))))
