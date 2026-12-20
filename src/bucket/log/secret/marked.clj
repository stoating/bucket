(ns bucket.log.secret.marked
  "The Secret type: a value that prints as <redacted> everywhere (pr, str,
   println, pprint). The bottom of bucket.log.secret, whose `mark` makes
   one."
  (:require [clojure.pprint :as pp]))

(def redacted
  "Placeholder printed in place of a secret. A symbol, so it prints without
   quotes: {:db-url <redacted>}."
  '<redacted>)

(deftype Secret [value]
  clojure.lang.IDeref
  (deref [_] value)
  Object
  (toString [_] (str redacted))
  (equals [_ other] (and (instance? Secret other) (= value (.-value ^Secret other))))
  (hashCode [_] (hash value)))

(defmethod print-method Secret [_ ^java.io.Writer w]
  (.write w (str redacted)))

(defmethod print-dup Secret [_ ^java.io.Writer w]
  (.write w (str redacted)))

;; pprint dispatches IDeref values to a printer that shows their contents
(defmethod pp/simple-dispatch Secret [_]
  (pr redacted))

(defmethod pp/code-dispatch Secret [_]
  (pr redacted))

;; set once the first secret is marked, so code that never marks anything
;; doesn't pay for looking for secrets in arguments
(defonce any-marked? (atom false))

(defn secret?
  "True when `x` is a Secret."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (instance? Secret x))
