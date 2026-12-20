(ns bucket.spouts.destination
  "spill's options: what goes to stdout and what to files (each a map of
   :parts and :format, :file also its :path function, by default
   bucket.spouts.path's), and the order the parts are printed in. Mistakes
   found here throw. Used by bucket.spouts."
  (:require [bucket.types :refer [Bucket Thrown]]
            [bucket.opts :as opts]
            [bucket.error.print :as error-print]
            [bucket.error.shape :as error-shape]
            [bucket.export :as export]
            [bucket.log.shape :as shape]
            [bucket.core.type :as type]
            [bucket.spouts.path :as path]))

(def default-parts
  "The parts spill prints to stdout unless told otherwise."
  [:logs :errors :value])

(def ^:private destination-defaults
  {:stdout {:parts default-parts :format :text}
   :file {:parts [] :format :json-lines :path (path/path)}})

(def ^:private destination-keys
  {:stdout #{:parts :format}
   :file #{:parts :format :path}})

(defn destination
  "spill's :stdout or :file option as a map, over its defaults."
  {:malli/schema [:=> [:cat [:enum :stdout :file] :any] :map]}
  [which given]
  (merge (destination-defaults which)
         (cond
           (map? given) given
           (some? given) {:parts given})))

(defn listed?
  "Does destination `chosen` take `part`?"
  {:malli/schema [:=> [:cat :map :keyword] [:maybe :boolean]]}
  [chosen part]
  (some (partial = part) (:parts chosen)))

(def ^:private first-parts
  "The parts printed before any other key of the bucket, in this order."
  [:id :name :logs :meta :errors :value])

(def ^:private last-parts
  "The parts that aren't keys of the bucket, printed last."
  [:bucket :traces])

(defn part-order
  "Every part spill can print for `bucket`, in its order."
  {:malli/schema [:=> [:cat Bucket] [:sequential :keyword]]}
  [bucket]
  (let [own (set first-parts)
        others (->> (keys bucket)
                    (filter keyword?)
                    (remove own)
                    (sort-by str))]
    (concat first-parts others last-parts)))

(def ^:private spill-options
  #{:stdout :file :log-fn :error-fn :error-exit :throw-on-nil?})

(defn- check-destination!
  "Throw unless spill's `which` option is a vector of parts or a map of valid keys."
  {:malli/schema [:=> [:cat Bucket [:enum :stdout :file] :any] :nil]}
  [bucket which given]
  (when (map? given)
    (opts/check! (str "spill " which) (destination-keys which) given))
  (let [{:keys [parts format] :as chosen} (destination which given)]
    (when-not (and (coll? parts) (not (map? parts)))
      (throw (ex-info (str "spill: " which " must be a vector of parts, such as "
                           (pr-str default-parts) ", or a map with :parts, got "
                           (type/type-name parts))
                      {:option which})))
    (doseq [part parts]
      (opts/check-choice! "spill" which (part-order bucket) part))
    (export/check-format! "spill" format :text)
    (when-not (ifn? (:path chosen (path/path)))
      (throw (ex-info (str "spill: :file :path must be a path function, such as (spouts/path :dir \"logs\"), got "
                           (type/type-name (:path chosen)))
                      {:option :path})))))

(defn check-spill-opts!
  "Throw unless spill's options are valid for `bucket`."
  {:malli/schema [:=> [:cat Bucket :map] :map]}
  [bucket given]
  (opts/check! "spill" spill-options given)
  (doseq [which [:stdout :file]]
    (check-destination! bucket which (get given which)))
  (shape/check-log-fn! "spill" (:log-fn given))
  (error-shape/check-error-fn! "spill" (:error-fn given))
  (error-print/check-error-exit! "spill" (:error-exit given))
  given)

(defn nil-value-error
  "What spill throws for a nil value when :throw-on-nil? is true."
  {:malli/schema [:=> [:cat Bucket] Thrown]}
  [bucket]
  (ex-info (str "spill: the bucket's value is nil, but :throw-on-nil? is true. "
                "Pass :throw-on-nil? false to allow a nil value.")
           {:op :spill :throw-on-nil? true :id (:id bucket)}))
