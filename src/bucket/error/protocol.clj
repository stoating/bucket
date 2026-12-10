(ns bucket.error.protocol
  "`ErrorSink`: reading the errors of a sink, which is an error vector, a seq
   of errors, a bucket (any map with :errors) or nil."
  (:require [bucket.error.entry :as entry]))

(defprotocol ErrorSink
  "Protocol for things that hold errors."
  (-current-errors [sink] "Return the normalized error vector for the sink."))

(extend-protocol ErrorSink
  clojure.lang.IPersistentVector
  (-current-errors [sink] (entry/normalize sink))

  clojure.lang.IPersistentMap
  (-current-errors [sink] (entry/normalize (:errors sink)))

  clojure.lang.ISeq
  (-current-errors [sink] (entry/normalize sink))

  nil
  (-current-errors [_] []))
