(ns bucket.log.filter
  "Filtering log entries by level, indent, time or message. bucket.log/filter
   is the public front door; each function here takes the log vector, a
   comparison type and a target value, and returns the kept entries as a vector."
  (:refer-clojure :exclude [time])
  (:require [util.time :as time])
  (:import [java.time Instant]))

(def ^:private level-order
  {:debug 0 :info 1 :warning 2 :error 3 :critical 4})

(defn- level-rank
  "Position of `level` in :debug < :info < :warning < :error < :critical;
   unknown levels rank as :debug."
  [level]
  (level-order level 0))

(defn- compares?
  "Does `x` compare to `target` per `type` (:lte, :gte or :eq)? Any other
   type keeps nothing."
  [type x target]
  (case type
    :lte (<= x target)
    :gte (>= x target)
    :eq (= x target)
    false))

(defn- ->pattern [value]
  (if (instance? java.util.regex.Pattern value)
    value
    (re-pattern (str value))))

(defn- matches? [pattern text]
  (boolean (and text (re-find pattern text))))

(defn level
  "Entries whose :level compares to level `value` per `type` (:lte, :gte, :eq),
   in the order :debug < :info < :warning < :error < :critical. Unknown levels
   count as :debug."
  [logs type value]
  (let [target (level-rank value)]
    (filterv (fn [entry] (compares? type (level-rank (:level entry)) target))
             logs)))

(defn indent
  "Entries whose :indent (missing counts as 0) compares to `value` per `type`
   (:lte, :gte, :eq). A non-numeric `value` counts as 0."
  [logs type value]
  (let [target (if (number? value) value 0)]
    (filterv (fn [entry] (compares? type (or (:indent entry) 0) target))
             logs)))

(defn time
  "Entries whose :time compares to `value` (an Instant or epoch millis; nil
   means now) per `type` (:lte, :gte, :eq). Entries without a time are dropped."
  [logs type value]
  (let [target (or (time/->millis value) (inst-ms (Instant/now)))]
    (filterv (fn [entry]
               (when-let [entry-ms (time/->millis (:time entry))]
                 (compares? type entry-ms target)))
             logs)))

(defn value
  "Entries whose :value matches regex `value` (a Pattern, or a string turned
   into one) when `type` is :eq, or doesn't match when it is :neq."
  [logs type value]
  (let [pattern (->pattern value)]
    (filterv (fn [entry]
               (let [match? (matches? pattern (:value entry))]
                 (case type
                   :eq match?
                   :neq (not match?)
                   false)))
             logs)))
