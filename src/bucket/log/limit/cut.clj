(ns bucket.log.limit.cut
  "Cutting one value down, kind by kind: a string, a map, a set, a vector,
   a seq (realized only as :realize allows), a tagged literal; the
   markers left where something was cut (...+N, #, <unrealized>). The
   bottom of bucket.log.limit, whose `limit` and `render` put these
   together; bucket.log.limit.kept copies a value with them."
  (:require [bucket.types :refer [AnyFn Limits]]
            [bucket.log.secret :as secret]))

(defn own-limits
  "`limits` with those attached to `x` (bucket.log.limit/with-limits) layered on, by `layer`."
  {:malli/schema [:=> [:cat AnyFn :any [:maybe Limits]] [:maybe Limits]]}
  [layer x limits]
  (if-let [entry (when (instance? clojure.lang.IMeta x)
                   (-> x
                       meta
                       (find :bucket.log.limit/limits)))]
    (layer limits (val entry))
    limits))

(defn cap-chars
  "Cut text `s` to `max-chars` characters, saying how many more there were.
   Characters, not UTF-16 units: an emoji is one, and never cut in half."
  {:malli/schema [:=> [:cat :string [:maybe pos-int?]] :string]}
  [^String s max-chars]
  (let [chars (.codePointCount s 0 (.length s))]
    (if (and max-chars (> chars max-chars))
      (str (subs s 0 (.offsetByCodePoints s 0 max-chars)) "...+" (- chars max-chars) " chars")
      s)))

(defn cap-lines
  "The first `max-lines` of `lines`, then a \"...+N lines\" line."
  {:malli/schema [:=> [:cat [:vector :string] [:maybe pos-int?]] [:vector :string]]}
  [lines max-lines]
  (if (and max-lines (> (count lines) max-lines))
    (-> lines
        (subvec 0 max-lines)
        (conj (str "...+" (- (count lines) max-lines) " lines")))
    lines))

(def depth-marker
  "Printed in place of a collection nested deeper than :max-depth."
  (symbol "#"))

(defn- marker
  {:malli/schema [:=> [:cat :any nat-int?] :symbol]}
  [x n]
  (if (counted? x)
    (symbol (str "...+" (- (count x) n)))
    '...))

(defn- shown
  "[items-to-show more-marker-or-nil] for collection `x`."
  {:malli/schema [:=> [:cat :any [:maybe nat-int?]] [:tuple :any [:maybe :symbol]]]}
  [x n]
  (if (nil? n)
    [(seq x) nil]
    (let [items (take (inc n) x)]
      (if (> (count items) n)
        [(take n items) (marker x n)]
        [items nil]))))

(def ^:private unrealized (symbol "<unrealized>"))
(def ^:private unrealized-whole (symbol "<lazy, unrealized>"))

(defn- pending?
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (and (instance? clojure.lang.IPending x) (not (realized? x))))

(defn- shown-realized
  "Like `shown`, walking seq `x` only as far as it is realized; nil when none of it is."
  {:malli/schema [:=> [:cat :any [:maybe nat-int?]] [:maybe [:tuple [:vector :any] [:maybe :symbol]]]]}
  [x n]
  (when-not (pending? x)
    (loop [remaining x
           items []]
      (let [remaining-items (when-not (pending? remaining) (seq remaining))]
        (cond
          (pending? remaining) [items unrealized]
          (nil? remaining-items) [items nil]
          (and n (= n (count items))) [items (marker x n)]
          :else (recur (rest remaining-items) (conj items (first remaining-items))))))))

(defn realize-all
  "Realize every lazy seq in `x`, at any depth, leaving reference types alone; returns `x`."
  {:malli/schema [:=> [:cat :any] :any]}
  [x]
  (cond
    (instance? clojure.lang.IDeref x) x
    (map? x) (do (doseq [[k v] x] (realize-all k) (realize-all v)) x)
    (or (coll? x) (seq? x)) (do (doseq [e x] (realize-all e)) x)
    :else x))

(defn collection?
  "Seqs count as collections here: a lazy seq is cut down like a list."
  {:malli/schema [:=> [:cat :any] :boolean]}
  [x]
  (or (coll? x) (seq? x)))

(defn too-deep?
  "Is a collection at `depth` past :max-depth?"
  {:malli/schema [:=> [:cat nat-int? Limits] [:maybe :boolean]]}
  [depth {:keys [max-depth]}]
  (and max-depth (>= depth max-depth)))

(defn keep-unrealized?
  "Should seq `x` be shown only as far as it is realized (:realize :never)?"
  {:malli/schema [:=> [:cat :any Limits] :boolean]}
  [x {:keys [realize]}]
  (and (seq? x) (= :never (or realize :never))))

(defn- with-marker
  "`items` with the more-marker appended when there is one."
  {:malli/schema [:=> [:cat coll? [:maybe :symbol]] coll?]}
  [items more]
  (cond-> items
    more (conj more)))

(defn- map-marker-entry
  "The more-marker of a map as one last entry: ...+3 becomes '... +3."
  {:malli/schema [:=> [:cat :symbol] [:tuple :symbol :symbol]]}
  [more]
  ['... (-> more
            str
            (subs 3)
            symbol)])

;; Each limit-* function cuts down one kind of value; `sub` limits a child
;; (one level deeper) with the same limits.

(defn limit-string
  "A string cut to :max-string characters, revealed secrets hidden first."
  {:malli/schema [:=> [:cat :string Limits] :any]}
  [s {:keys [max-string]}]
  ;; hide revealed secrets before cutting, so no prefix of one survives
  (let [scrubbed (secret/scrub-value s)]
    (if (string? scrubbed)
      (cap-chars scrubbed max-string)
      scrubbed)))

(defn limit-record
  "Records keep every field (their keys are fixed); only the values are cut."
  {:malli/schema [:=> [:cat :map AnyFn] :map]}
  [record sub]
  (reduce-kv (fn [limited k v] (assoc limited k (sub v))) record record))

(defn limit-map
  "Built in one step so the entries, and the marker, keep their order."
  {:malli/schema [:=> [:cat :map AnyFn Limits] :map]}
  [m sub {:keys [max-items]}]
  (let [[items more] (shown m max-items)
        kvs (->> items
                 (mapcat (fn [[k v]] [(sub k) (sub v)]))
                 vec)]
    (->> (cond-> kvs
           more (into (map-marker-entry more)))
         (apply array-map))))

(defn limit-set
  "A set cut to :max-items elements, each cut by `sub`."
  {:malli/schema [:=> [:cat [:set :any] AnyFn Limits] [:set :any]]}
  [s sub {:keys [max-items]}]
  (let [[items more] (shown s max-items)]
    (-> (->> items
             (map sub)
             set)
        (with-marker more))))

(defn limit-vector
  "A vector cut to :max-items elements, each cut by `sub`."
  {:malli/schema [:=> [:cat [:vector :any] AnyFn Limits] [:vector :any]]}
  [v sub {:keys [max-items]}]
  (let [[items more] (shown v max-items)]
    (-> (mapv sub items)
        (with-marker more))))

(defn limit-seq
  "Any other seq, realized as far as :max-items needs."
  {:malli/schema [:=> [:cat seq? AnyFn Limits] seq?]}
  [xs sub {:keys [max-items]}]
  (let [[items more] (shown xs max-items)]
    (->> (with-marker (mapv sub items) more)
         (apply list))))

(defn limit-realized-part
  "A lazy seq shown as far as it is realized; <lazy, unrealized> when none of it is."
  {:malli/schema [:=> [:cat seq? AnyFn Limits] :any]}
  [xs sub {:keys [max-items]}]
  (if-let [[items more] (shown-realized xs max-items)]
    (->> (with-marker (mapv sub items) more)
         (apply list))
    unrealized-whole))

(defn limit-tagged
  "A tagged literal (#atom {:n 1}) with its form cut down at the same depth."
  {:malli/schema [:=> [:cat :any AnyFn] :any]}
  [x limit-form]
  (tagged-literal (:tag x) (limit-form (:form x))))
