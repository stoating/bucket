(ns bucket.wrap.collect.returned
  "A traced call that returned a bucket: its lines go into the bucket's
   logs, after what its bucket arguments already held, so they stay in
   order once it is poured on. Used by bucket.wrap.collect."
  (:require [bucket.types :refer [AnyFn Bucket CallPlace FillTrace LogEntry Logs]]
            [bucket.core.type :as type]
            [bucket.error.entry :as error-entry]
            [bucket.log.entry :as entry]
            [bucket.wrap.collect.record :as record]
            [bucket.wrap.collect.stream :as stream]
            [bucket.wrap.entries :as entries]
            [bucket.wrap.returning :as returning]))

(defn- earlier-part
  "The start of `ret`'s `k` (:logs or :errors) a bucket among `args` already held."
  {:malli/schema [:=> [:cat [:enum :logs :errors] [:maybe [:sequential :any]] Bucket] [:vector :map]]}
  [k args ret]
  (let [all (vec (k ret))]
    (->> args
         (filter type/bucket?)
         (map (fn [arg] (vec (k arg))))
         (filter (fn [held] (and (<= (count held) (count all))
                                 (= held (subvec all 0 (count held))))))
         (reduce (fn [longest held] (if (> (count held) (count longest)) held longest)) []))))

(defn- at-least-depth
  "`entries`, shifted deeper so none is shallower than `depth`."
  {:malli/schema [:=> [:cat nat-int? [:sequential LogEntry]] Logs]}
  [depth entries]
  (let [lowest (when (seq entries) (apply min (map (fn [e] (:depth e 0)) entries)))]
    (if (and lowest (< lowest depth))
      (mapv (fn [e] (assoc e :depth (+ (:depth e 0) (- depth lowest)))) entries)
      (vec entries))))

(defn- take-trace!
  "Remove the trace's entries from index `from` on, and return them."
  {:malli/schema [:=> [:cat FillTrace nat-int?] Logs]}
  [trace from]
  (let [[before _] (swap-vals! (:logs trace) (fn [logs] (subvec logs 0 (min from (count logs)))))]
    (subvec before (min from (count before)))))

(defn bucket-returned
  "A traced call returned bucket `ret`: the call's lines recorded in its logs,
   after what the args already held, so they stay in order once it is poured on; what of them was not
   streamed yet is streamed (fill's :stream-fn), in that order."
  {:malli/schema [:=> [:cat FillTrace CallPlace :string [:maybe AnyFn] [:maybe [:sequential :any]] Bucket] Bucket]}
  [trace {:keys [body-depth caller caller-returns entered-at] :as place} fname view args ret]
  (let [logs (vec (:logs ret))
        earlier (earlier-part :logs args ret)
        new-errors (drop (count (earlier-part :errors args ret)) (:errors ret))
        traced (take-trace! trace (if caller entered-at 0))
        closing (if (seq new-errors)
                  (do (returning/hand-up! caller-returns nil)
                      [(entries/exit-entry place fname (error-entry/describe-all new-errors))])
                  (let [returning-entry (record/return-entry trace place fname view (:value ret))]
                    (returning/hand-up! caller-returns (:value ret))
                    [returning-entry (entries/exit-entry place fname)]))
        body (subvec logs (count earlier))
        shifted (at-least-depth body-depth body)
        joined (-> earlier
                   (into traced)
                   (into shifted))
        all (reduce (fn [sink options] (if options (entry/append sink options) sink))
                    joined
                    closing)]
    (stream/moved! trace body shifted)
    (stream/stream! trace all)
    (assoc ret :logs all)))
