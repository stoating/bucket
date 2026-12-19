(ns bucket.spouts.serialize
  "Serializing a bucket to EDN or JSON text, with secrets redacted.
   bucket.spouts.extra/serialize-bucket is the public front door."
  (:require [bucket.error.entry :as error-entry]
            [bucket.log.secret :as secret]
            [bucket.util.json :as json]))

(defn- error->json [{:keys [kind exception message data bucket] :as e}]
  (cond-> {:message message}
    kind (assoc :kind (name kind))
    exception (assoc :exception (.getName (class exception))
                     :stacktrace (error-entry/stacktrace e))
    (some? data) (assoc :data (pr-str data))
    bucket (assoc :bucket bucket)))

(defn prepare-bucket-for-json
  "Prepare bucket for JSON serialization: errors become plain maps (exceptions
   as class name, message and stacktrace) and secrets are redacted."
  [bucket]
  ;; errors first: redact would hide the strings an entry needs to scrub its exception
  (-> bucket
      (update :errors (fn [errors] (mapv error->json errors)))
      secret/redact
      (update :logs (fn [logs]
                      (mapv (fn [log]
                              (update log :time (fn [t] (if (instance? java.time.Instant t) (str t) t))))
                            logs)))))

(defn- error->edn [{:keys [exception] :as e}]
  (cond-> (dissoc e ::error-entry/scrub)
    exception (assoc :exception {:class (.getName (class exception))
                                 :message (error-entry/exception-message e exception)
                                 :data (error-entry/exception-data e exception)
                                 :stacktrace (error-entry/stacktrace e)})))

(defn prepare-bucket-for-edn
  "Prepare bucket for EDN serialization: timestamps become longs, exceptions
   become readable maps (so the result can be read back) and secrets are
   redacted."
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
  [bucket]
  (-> bucket
      prepare-bucket-for-edn
      pr-str))

(defn serialize-to-json
  "Serialize bucket to JSON string (see bucket.util.json/write-string)."
  [bucket]
  (-> bucket
      prepare-bucket-for-json
      json/write-string))
