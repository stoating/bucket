(ns bucket.wrap.collect.stream-test
  "Tests of bucket.wrap.collect.stream, streaming what fill collects, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.log :as log]
            [bucket.wrap.collect.stream :as stream]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [fill-trace streaming-trace]]))

(defn- an-entry
  "A log entry as bucket.log/log makes it: a new one each time."
  [value]
  (first (log/log [] value)))

(deftest streamer
  (testing "standard: each entry handed on once, in order, known by identity"
    (let [streamed (atom [])
          stream (stream/streamer (fn [entry] (swap! streamed conj entry)))
          a (an-entry "a")
          b (an-entry "b")]
      (stream [a b])
      (stream [a b (an-entry "c")])
      (stream [(into {} a)])
      (is (= ["a" "b" "c" "a"] (map :value @streamed)) "an equal copy is another entry")))
  (testing "standard: with *out* as it was when it was made, so the stream-fn can print"
    (let [outside (java.io.StringWriter.)
          stream (binding [*out* outside] (stream/streamer (fn [entry] (println (:value entry)))))]
      (is (= "" (with-out-str (stream [(an-entry "hi")]))))
      (is (= "hi\n" (str outside)))))
  (testing "standard: with originals and copies, nothing handed on; the copies of those handed on count as handed on"
    (let [streamed (atom [])
          stream (stream/streamer (fn [entry] (swap! streamed conj entry)))
          seen (an-entry "seen")
          fresh (an-entry "fresh")
          copies [(assoc seen :depth 2) (assoc fresh :depth 2)]]
      (stream [seen])
      (stream [seen fresh] copies)
      (is (= ["seen"] (map :value @streamed)))
      (stream copies)
      (is (= ["seen" "fresh"] (map :value @streamed)))
      (is (= 2 (:depth (second @streamed))) "the copy, as it is in the bucket")))
  (testing "edge: what the stream-fn throws is ignored"
    (is (nil? ((stream/streamer (fn [_] (throw (ex-info "no" {})))) [(an-entry "x")])))))

(deftest stream!
  (testing "standard: through the trace's streamer"
    (let [streamed (atom [])]
      (stream/stream! (streaming-trace streamed) [(an-entry "a")])
      (is (= ["a"] (map :value @streamed)))))
  (testing "edge: no :stream (no :stream-fn given), nothing happens"
    (is (nil? (stream/stream! (fill-trace {}) [(an-entry "x")])))))

(deftest moved!
  (testing "standard: a copy of an entry streamed is not streamed again, the others are when streamed"
    (let [streamed (atom [])
          trace (streaming-trace streamed)
          seen (an-entry "seen")
          fresh (an-entry "fresh")
          copies [(assoc seen :depth 2) (assoc fresh :depth 2)]]
      (stream/stream! trace [seen])
      (is (nil? (stream/moved! trace [seen fresh] copies)))
      (stream/stream! trace copies)
      (is (= ["seen" "fresh"] (map :value @streamed)))))
  (testing "edge: no :stream, nothing happens"
    (is (nil? (stream/moved! (fill-trace {}) [(an-entry "x")] [(an-entry "x")])))))
