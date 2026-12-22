(ns bucket.wrap.collect.stream
  "Streaming what fill collects: each log entry handed to fill's :stream-fn
   once, as soon as it is final (recorded, or, for a traced call's own
   entries, when it returns its bucket), by the streamer fill makes from it
   when it starts. Used by bucket.wrap.collect and its record and returned
   namespaces."
  (:require [bucket.types :refer [FillTrace LogEntry Streamer]]
            [bucket.core.type :as type]))

(defn streamer
  "fill's streaming, made from its :stream-fn when fill starts: a function of `entries` handing each one not
   handed on yet to `stream-fn`, in order, with *out* as it was when the streamer was made (outside fill, so
   stream-fn can print rather than be recorded). Entries are known by identity; given `originals` and their
   `copies` (the same entries moved deeper), it hands nothing on and counts the copy of each original
   handed on as handed on too. What stream-fn throws is ignored: streaming never changes fill's result."
  {:malli/schema [:=> [:cat [:=> [:cat LogEntry] :any]] Streamer]}
  [stream-fn]
  (let [out *out*
        handed-on (java.util.Collections/newSetFromMap (java.util.IdentityHashMap.))
        hand-on! (fn [an-entry]
                   (when-not (.contains handed-on an-entry)
                     (.add handed-on an-entry)
                     (binding [*out* out]
                       (type/attempt (fn [] (stream-fn an-entry))))))]
    (fn
      ([entries]
       (run! hand-on! entries))
      ([originals copies]
       (run! (fn [[original copy]]
               (when (.contains handed-on original)
                 (.add handed-on copy)))
             (map vector originals copies))))))

(defn stream!
  "Stream `entries` through the trace's :stream, when fill was given a :stream-fn."
  {:malli/schema [:=> [:cat FillTrace [:sequential LogEntry]] :nil]}
  [{:keys [stream]} entries]
  (when stream
    (stream entries)))

(defn moved!
  "`copies` are `originals` moved deeper: a copy of an entry already streamed is not streamed again."
  {:malli/schema [:=> [:cat FillTrace [:sequential LogEntry] [:sequential LogEntry]] :nil]}
  [{:keys [stream]} originals copies]
  (when stream
    (stream originals copies)
    nil))
