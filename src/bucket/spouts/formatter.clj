(ns bucket.spouts.formatter
  "The machinery behind bucket.spouts/spill: formatters that print the parts
   of a bucket in order, and returning the value.")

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
  "Spill a bucket through formatters, in order id, name, logs, meta, errors,
   value, whole bucket, traces.

  Each formatter is called with the whole bucket and may print as a side effect
  and/or return a string, which is printed to `out`; nil formatters are skipped.

  Args (bucket positional, the rest keyword arguments):
  - bucket: Bucket map
  - out: output stream/writer (optional, defaults to *out*)
  - id-formatter, name-formatter, log-formatter, meta-formatter,
    error-formatter, value-formatter, bucket-formatter, trace-formatter:
    functions (bucket -> nil or string)
  - require-value: boolean, when true checks if :value is nil (default false)
  - op: name of the public function, used in the error message (default \"spill\")

  Returns the :value (throws if nil and require-value is true)"
  [bucket & {:keys [out id-formatter name-formatter log-formatter meta-formatter
                    error-formatter value-formatter bucket-formatter trace-formatter require-value op]
             :or {out *out*
                  require-value false
                  op "spill"}}]
  (doseq [formatter [id-formatter name-formatter log-formatter meta-formatter
                     error-formatter value-formatter bucket-formatter trace-formatter]]
    (apply-formatter formatter bucket out))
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
    (let [extra-args (->> opts
                          (apply concat)
                          vec)]
      (fn [data]
        (apply output-fn data extra-args)
        nil))))
