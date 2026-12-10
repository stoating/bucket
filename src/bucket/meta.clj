(ns bucket.meta
  "Printing a bucket's :meta map (to stdout and/or an .edn file). The meta is
   redacted (see bucket.log.secret/redact) and lazy values are not realized
   (see bucket.log.limit/printable) before printing."
  (:refer-clojure :exclude [print])
  (:require [bucket.meta.print :as print]
            [util.opts :as opts]
            [util.output :as output]))

(defn print
  "Print bucket metadata according to output mode.

   Args:
   - bucket: bucket
   - out: output mode - :none, :stdout, :file, or :both (default :both)
   - dir: optional output directory for :file or :both modes (default: ./meta)
   - name: optional base filename (without extension) for :file or :both modes
   - timestamp?: boolean, whether to prepend timestamp to filename (default: true)

   Output modes:
   - :none   - Don't output metadata anywhere
   - :stdout - Print metadata to stdout only
   - :file   - Write metadata to .edn file only
   - :both   - Print to stdout AND write to .edn file

   Filename generation:
   - If both name and timestamp?: <timestamp>-<n>.edn
   - If only timestamp?: <timestamp>.edn
   - If only name: <n>.edn
   - If neither: meta.edn

   Unknown options and an invalid :out throw."
  [bucket & args]
  (let [{:keys [out] :or {out :both} :as options} (opts/keyword-args "meta/print" args)]
    (output/check-options! "meta/print" #{} options)
    (output/emit! out
                  (fn [] (print/->stdout bucket))
                  (fn [] (apply print/->file bucket (output/file-args options))))))
