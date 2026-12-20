(ns bucket.export.otel.encoding
  "What OpenTelemetry's OTLP JSON logs and traces documents share: times as
   nanoseconds in strings (OTLP JSON writes 64-bit numbers so), attributes,
   the resource and the scope. Used by bucket.export.otel.logs and
   bucket.export.otel.traces.")

(def ^:private service-name
  "The service.name resource attribute: OpenTelemetry's name for an unnamed service."
  "unknown_service")

(defn nanos
  "Epoch `millis` as OTLP JSON nanoseconds: a string."
  {:malli/schema [:=> [:cat :int] :string]}
  [millis]
  (str (* millis 1000000)))

(defn attribute
  "An OTLP key/value attribute, nil for a nil value; integers as strings (int64)."
  {:malli/schema [:=> [:cat :string :any] [:maybe :map]]}
  [k v]
  (when (some? v)
    {:key k
     :value (if (integer? v)
              {:intValue (str v)}
              {:stringValue (str v)})}))

(defn attributes
  "The attributes of `pairs` ([key value] …) whose values aren't nil."
  {:malli/schema [:=> [:cat [:sequential [:tuple :string :any]]] [:vector :map]]}
  [pairs]
  (->> pairs
       (keep (fn [[k v]] (attribute k v)))
       vec))

(def resource
  {:attributes (attributes [["service.name" service-name]])})

(def scope
  {:name "bucket"})
