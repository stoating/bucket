(ns bucket.wrap.capture
  "Printed output, line by line, as it is written: the Writer `fill` binds
   *out* to, so each line becomes an :output entry of the traced call
   printing it (see bucket.wrap.collect)."
  (:require [bucket.types :refer [Thunk]]))

(defn- written-text
  "The text of a Writer.write call: a char code, a string or a char array, maybe a slice."
  {:malli/schema [:function
                 [:=> [:cat :any] :string]
                 [:=> [:cat :any :int :int] :string]]}
  ([x]
   (cond
     (integer? x) (str (char x))
     (string? x) x
     :else (String. ^chars x)))
  ([x off len]
   (if (string? x)
     (subs x off (+ off len))
     (String. ^chars x (int off) (int len)))))

(defn line-writer
  "A Writer calling (on-line line) for each line printed to it; closing it
   hands on the last, unfinished line."
  {:malli/schema [:=> [:cat [:=> [:cat :string] :any]] :some]}
  [on-line]
  (let [buf (StringBuilder.)
        flush-line! (fn []
                      (let [line (str buf)]
                        (.setLength buf 0)
                        (on-line line)))
        capture! (fn [text]
                   (locking buf
                     (doseq [c text]
                       (if (= c \newline)
                         (flush-line!)
                         (.append buf c)))))]
    (proxy [java.io.Writer] []
      (write
        ([x] (capture! (written-text x)))
        ([x off len] (capture! (written-text x off len))))
      (flush [] nil)
      (close []
        (locking buf
          (when (pos? (.length buf)) (flush-line!)))))))

(defn call-capturing
  "Call `thunk` with *out* bound to writer `out`, when there is one."
  {:malli/schema [:=> [:cat Thunk :any] :any]}
  [thunk out]
  (if out
    (binding [*out* out] (thunk))
    (thunk)))
