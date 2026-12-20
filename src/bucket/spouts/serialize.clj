(ns bucket.spouts.serialize
  "Serializing a bucket to EDN or JSON text, with secrets redacted.
   bucket.spouts.extra/serialize-bucket is the public front door."
  (:require [bucket.types :refer [Bucket ErrorEntry]]
            [bucket.error.entry :as error-entry]
            [bucket.log.secret :as secret]
            [bucket.util.json :as json]))

(defn- error->json
  {:malli/schema [:=> [:cat ErrorEntry] :map]}
  [{:keys [kind exception message data bucket] :as e}]
  (cond-> {:message message}
    kind (assoc :kind (name kind))
    exception (assoc :exception (.getName (class exception))
                     :stacktrace (error-entry/stacktrace e))
    (some? data) (assoc :data (pr-str data))
    bucket (assoc :bucket bucket)))

(defn prepare-bucket-for-json
  "The bucket for JSON: errors as plain maps, secrets redacted."
  {:malli/schema [:=> [:cat Bucket] :map]}
  [bucket]
  ;; errors first: redact would hide the strings an entry needs to scrub its exception
  (-> bucket
      (update :errors (fn [errors] (mapv error->json errors)))
      secret/redact
      (update :logs (fn [logs]
                      (mapv (fn [log]
                              (update log :time (fn [t] (if (instance? java.time.Instant t) (str t) t))))
                            logs)))))

(defn- error->edn
  {:malli/schema [:=> [:cat ErrorEntry] :map]}
  [{:keys [exception] :as e}]
  (cond-> (dissoc e ::error-entry/scrub)
    exception (assoc :exception {:class (.getName (class exception))
                                 :message (error-entry/exception-message e exception)
                                 :data (error-entry/exception-data e exception)
                                 :stacktrace (error-entry/stacktrace e)})))

(defn prepare-bucket-for-edn
  "The bucket for EDN, readable back: times as longs, exceptions as maps, secrets redacted."
  {:malli/schema [:=> [:cat Bucket] :map]}
  [bucket]
  (let [time->long (fn [time]
                     (if (instance? Long time)
                       time
                       (inst-ms time)))]
    (-> bucket
        (update :errors (fn [errors] (mapv error->edn errors)))
        secret/redact
        (update :logs (fn [logs] (mapv (fn [log] (update log :time time->long)) logs))))))

(defn serialize-to-edn
  "Serialize bucket to EDN string."
  {:malli/schema [:=> [:cat Bucket] :string]}
  [bucket]
  (-> bucket
      prepare-bucket-for-edn
      pr-str))

(defn serialize-to-json
  "Serialize bucket to JSON string (see bucket.util.json/write-string)."
  {:malli/schema [:=> [:cat Bucket] :string]}
  [bucket]
  (-> bucket
      prepare-bucket-for-json
      json/write-string))
