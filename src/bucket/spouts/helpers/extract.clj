(ns bucket.spouts.helpers.extract
  "Utilities for extracting data from buckets and emitting their contents.")

(defn apply-formatter
  "Apply a formatter to data and print the value if non-nil.

  Args:
  - formatter: function to format the data (can return nil or string)
  - data: the data to format
  - out: output stream/writer

  Returns: nil (side-effecting only)"
  [formatter data out]
  (when formatter
    (when-let [value (formatter data)]
      (binding [*out* out]
        (println value)))))

(defn spill-formatted
  "Spill a bucket using custom formatters for logs, metadata, errors, and optionally the full bucket.

  Args (all keyword arguments):
  - bucket: Bucket map (required as first positional arg)
  - out: output stream/writer (optional, defaults to *out*)
  - log-formatter: function (logs-vector -> nil or string) to handle log entries
  - meta-formatter: function (meta-map -> nil or string) to handle metadata
  - error-formatter: function (error-tuple -> nil or string) to handle error tuples
  - bucket-formatter: function (bucket -> nil or string) to handle full bucket dumps
  - require-value: boolean, when true checks if :value is nil (default false)
  - op: name of the public function, used in the error message (default \"spill\")

  Returns the :value (throws if nil and require-value is true)"
  [bucket & {:keys [out log-formatter meta-formatter error-formatter bucket-formatter require-value op]
             :or {out *out*
                  require-value false
                  op "spill"}}]
  (apply-formatter log-formatter bucket out)
  (apply-formatter meta-formatter bucket out)
  (apply-formatter error-formatter bucket out)
  (apply-formatter bucket-formatter bucket out)
  (let [value (:value bucket)]
    (when (and require-value (nil? value))
      (throw (ex-info (str op ": the bucket's value is nil, but :require-value is true. "
                           "Pass :require-value false to allow a nil value.")
                      {:op (keyword op) :require-value true :id (:id bucket)})))
    value))

(defn output-formatter
  "Create a side-effecting handler based on output mode.

  Args:
  - output-mode: :none, :stdout, :file, or :both
  - output-fn: function to call with data and output options
  - opts: map of options to pass to output-fn (e.g., {:out ... :dir ... :name ...})

  Returns: handler function or nil if output-mode is :none"
  [output-mode output-fn opts]
  (when (not= output-mode :none)
    (let [extra-args (if (seq opts)
                       (vec (apply concat opts))
                       [])]
      (fn [data]
        (apply output-fn (into [data] extra-args))
        nil))))
