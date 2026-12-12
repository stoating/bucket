(ns invoicer.csv
  (:require [clojure.string :as str]))

(defn parse-row
  "\"17,Acme GmbH,DE,100.00\" -> {:id 17 :customer \"Acme GmbH\" :country \"DE\" :net 100.0}"
  [line]
  (let [[id customer country net] (str/split line #",")]
    {:id (Long/parseLong id)
     :customer customer
     :country country
     :net (Double/parseDouble net)}))

(defn read-rows
  "The data lines of a CSV file (the header is dropped)."
  [path]
  (->> (slurp path)
       str/split-lines
       rest
       (remove str/blank?)))
