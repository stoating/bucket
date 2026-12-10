(ns bucket.wrap.wrapper.unmark-args
  "The unmark-args wrapper of wrap's pipeline: marked arguments reach the
   function unwrapped."
  (:require [bucket.log.secret :as secret]))

(defn unmark-args
  "Wrap a function so it receives marked arguments (bucket.log.secret/mark)
   unwrapped, at any depth of maps, vectors, sets and lists (lazy sequences
   are left alone).

   Runs after the args: line is logged, so that line still shows <redacted>.
   While the rest of the call runs, the revealed strings are hidden from new
   log entries, logged values and error entries (see
   bucket.log.secret/*revealed*).

   Args:
   - f: function (call-bucket -> Bucket); the call bucket's :value is the
     argument vector

   Returns: wrapped function."
  [f]
  (let [wrapped (fn [bucket]
                  (let [[args revealed] (secret/reveal-all (:value bucket))]
                    (if (empty? revealed)
                      (f bucket)
                      (secret/with-revealed revealed
                                            (fn [] (f (assoc bucket :value args)))))))]
    (with-meta wrapped (meta f))))
