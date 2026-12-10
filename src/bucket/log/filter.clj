(ns bucket.log.filter
  "Filtering log entries by level, indent, time or message. bucket.log/filter
   is the public front door; each function here takes the log vector, a
   comparison type and a target value, and returns the kept entries as a vector."
  (:refer-clojure :exclude [time])
  (:require [util.time :as time])
  (:import [java.time Instant]))

(def ^:private level-order
  {:debug 0 :info 1 :warning 2 :error 3 :critical 4})

(defn level
  "Entries whose :level compares to level `value` per `type` (:lte, :gte, :eq),
   in the order :debug < :info < :warning < :error < :critical. Unknown levels
   count as :debug."
  [logs type value]
  (let [target (level-order value 0)]
    (filterv (fn [{:keys [level]}]
               (let [lvl (level-order level 0)]
                 (case type
                   :lte (<= lvl target)
                   :gte (>= lvl target)
                   :eq (= lvl target)
                   false)))
             logs)))

(defn indent
  "Entries whose :indent (missing counts as 0) compares to `value` per `type`
   (:lte, :gte, :eq). A non-numeric `value` counts as 0."
  [logs type value]
  (let [target (if (number? value) value 0)]
    (filterv (fn [{:keys [indent]}]
               (let [indent (or indent 0)]
                 (case type
                   :lte (<= indent target)
                   :gte (>= indent target)
                   :eq (= indent target)
                   false)))
             logs)))

(defn time
  "Entries whose :time compares to `value` (an Instant or epoch millis; nil
   means now) per `type` (:lte, :gte, :eq). Entries without a time are dropped."
  [logs type value]
  (let [comparison-ms (or (time/->millis value)
                          (inst-ms (Instant/now)))]
    (filterv (fn [{:keys [time]}]
               (let [entry-ms (time/->millis time)]
                 (when entry-ms
                   (case type
                     :lte (<= entry-ms comparison-ms)
                     :gte (>= entry-ms comparison-ms)
                     :eq (= entry-ms comparison-ms)
                     false))))
             logs)))

(defn value
  "Entries whose :value matches regex `value` (a Pattern, or a string turned
   into one) when `type` is :eq, or doesn't match when it is :neq."
  [logs type value]
  (let [pattern (if (instance? java.util.regex.Pattern value)
                  value
                  (re-pattern (str value)))]
    (filterv (fn [{:keys [value]}]
               (let [matches? (some? (and value (re-find pattern value)))]
                 (case type
                   :eq matches?
                   :neq (not matches?)
                   false)))
             logs)))