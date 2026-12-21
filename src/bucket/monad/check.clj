(ns bucket.monad.check
  "What bucket/check needs besides running: its own options, and the
   :invalid entry for a rejected value. Used by bucket.monad/check."
  (:require [bucket.types :refer [CheckOptions ErrorEntry Predicate]]
            [bucket.opts :as opts]
            [bucket.util.format :as format]
            [bucket.error.entry :as error-entry]))

(def options
  "The options check takes."
  #{:explain :message})

(def option-checks
  "check's own options: :explain must be a function, :message a string."
  {:explain (fn [op explain]
              (when-not (keyword? explain)
                (opts/check-fn! op :explain "the value" explain)))
   :message (fn [_ message]
              (when-not (string? message)
                (throw (ex-info (str "check: :message must be a string, got " (opts/type-name message))
                                {:fn "check" :option :message}))))})

(defn- predicate-name
  "`valid?` as the default message names it: a keyword as written, a set as
   \"a set\" (its values may be secret), a function by its name."
  {:malli/schema [:=> [:cat Predicate] :string]}
  [valid?]
  (cond
    (keyword? valid?) (pr-str valid?)
    (set? valid?) "a set"
    :else (format/fn-name valid?)))

(defn- rejection
  "The :invalid entry for a `value` that `valid?` rejected."
  {:malli/schema [:=> [:cat Predicate :any CheckOptions] ErrorEntry]}
  [valid? value {:keys [explain message]}]
  (error-entry/invalid (or message (str "check failed: " (predicate-name valid?)))
                       (when explain (explain value))))

(defn check-value
  "nil when `valid?` accepts `value`, else the :invalid entry rejecting it."
  {:malli/schema [:=> [:cat Predicate :any CheckOptions] [:maybe ErrorEntry]]}
  [valid? value options]
  (when-not (valid? value)
    (rejection valid? value options)))
