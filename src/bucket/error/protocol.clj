(ns bucket.error.protocol
  "`ErrorSink`: reading and replacing the errors of a sink, which is an error
   vector, a seq of errors, a bucket (any map with :errors) or nil."
  (:require [bucket.error.entry :as entry]))

(defprotocol ErrorSink
  "Protocol for things that can provide and accept error vectors."
  (-current-errors [sink] "Return the normalized error vector for the sink.")
  (-with-errors [sink errors] "Return the sink updated with the provided error vector."))

(extend-protocol ErrorSink
  clojure.lang.IPersistentVector
  (-current-errors [sink] (entry/normalize sink))
  (-with-errors [_ errors] (entry/normalize errors))

  clojure.lang.IPersistentMap
  (-current-errors [sink] (entry/normalize (:errors sink)))
  (-with-errors [sink errors] (assoc sink :errors (entry/normalize errors)))

  clojure.lang.ISeq
  (-current-errors [sink] (entry/normalize sink))
  (-with-errors [_ errors] (entry/normalize errors))

  nil
  (-current-errors [_] [])
  (-with-errors [_ errors] (entry/normalize errors)))
