(ns bucket.log.limit.kept
  "The copy of a value a log entry keeps: collections rebuilt with their
   metadata, lazy seqs only as far as :realize allows, cut down only when
   printed. Used by bucket.log.limit/kept."
  (:require [bucket.types :refer [AnyFn Limits]]
            [bucket.log.limit.cut :as cut]))

(defn- keep-meta
  "`copy` with `x`'s metadata, so its own limits still apply when printed."
  {:malli/schema [:=> [:cat :any :any] :any]}
  [x copy]
  (if (instance? clojure.lang.IObj copy)
    (with-meta copy (meta x))
    copy))

(defn- kept-seq
  "The part of sequence `xs` a log entry keeps, per :realize (see `kept`)."
  {:malli/schema [:=> [:cat seq? AnyFn [:maybe Limits]] :any]}
  [xs sub {:keys [realize max-items]}]
  (case (or realize :never)
    :never (cut/limit-realized-part xs sub {:max-items nil})
    :shown (cut/limit-seq xs sub {:max-items max-items})
    :all (cut/limit-seq xs sub {:max-items nil})))

(defn kept-copy
  "`x` copied as `kept` says, collections rebuilt with their metadata."
  {:malli/schema [:=> [:cat :any [:maybe Limits]] :any]}
  [x limits]
  (let [sub (fn [child] (kept-copy child limits))]
    (cond
      (map-entry? x) (clojure.lang.MapEntry. (sub (key x)) (sub (val x)))
      (record? x) (cut/limit-record x sub)
      (map? x) (into (empty x) (map (fn [[k v]] [(sub k) (sub v)])) x)
      (or (vector? x) (set? x)) (into (empty x) (map sub) x)
      (seq? x) (keep-meta x (kept-seq x sub limits))
      :else x)))

