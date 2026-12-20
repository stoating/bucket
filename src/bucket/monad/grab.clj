(ns bucket.monad.grab
  "Reading pure's (bucket/grab's) options after the value, and the messages
   for the ways they are given wrongly. Used by bucket.monad/pure."
  (:require [bucket.opts :as opts]))

(def ^:private pure-options
  "The options pure takes after the value."
  #{:logs :errors :meta :name})

(defn- value-option-message
  "The error message for a :value option: the value is pure's first argument."
  {:malli/schema [:=> [:cat :any] :string]}
  [value]
  (str "grab: the value is the first argument, not a :value option. "
       "Write (grab x :meta ...), not (grab " (pr-str value) " :value x ...)"))

(def ^:private value-first-hint
  "Added to grab's unpaired-options error: the usual cause is a missing value."
  "The first argument is always the value: to grab nil with options, write (grab nil :errors [...])")

(defn- lone-map-message
  "The error for a lone map after grab's value: options, or (grab nil :meta {...})?"
  {:malli/schema [:=> [:cat :any] :string]}
  [value]
  (str "grab: options after the value come in key/value pairs, got one map after "
       (if (keyword? value) (pr-str value) "the value")
       ". Write (grab x :meta {...}); to grab nil with options, write (grab nil :meta {...})"))

(defn options-map
  "The keyword options after pure's `value` as a map; throws when unpaired or given :value."
  {:malli/schema [:=> [:cat :any [:maybe [:sequential :any]]] :map]}
  [value options]
  (when (opts/lone-map? options)
    (throw (ex-info (lone-map-message value) {:fn "grab"})))
  (let [options-by-key (opts/keyword-args "grab" options value-first-hint)]
    (when (contains? options-by-key :value)
      (throw (ex-info (value-option-message value) {:fn "grab" :value value})))
    (opts/check! "grab" pure-options options-by-key)))
