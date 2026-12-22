(ns bucket.wrap.collect.returned-test
  "Tests of bucket.wrap.collect.returned, a traced call that returned a
   bucket, one deftest per function: the standard calls first, then the
   edge cases."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.wrap.collect.returned :as returned]
            [bucket.wrap.collect.stream :as stream]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [fill-trace place printed streaming-trace]]))

(deftest earlier-part
  (let [earlier-part @#'returned/earlier-part
        arg (bucket/grab 1 :logs (log/log [] "held"))
        ret (log/log arg "new")]
    (testing "standard: what a bucket argument already held"
      (is (= ["held"] (map :value (earlier-part :logs [arg] ret)))))
    (testing "edge: the longest of several"
      (is (= ["held" "new"] (map :value (earlier-part :logs [arg ret] (log/log ret "newer"))))))
    (testing "edge: no bucket arguments, or none it continues"
      (is (= [] (earlier-part :logs [1 2] ret)))
      (is (= [] (earlier-part :logs [(bucket/grab 1 :logs (log/log [] "other"))] ret))))))

(deftest at-least-depth
  (let [at-least-depth @#'returned/at-least-depth
        entries [{:depth 0 :time 0 :level :info :value "a"} {:depth 1 :time 0 :level :info :value "b"}]]
    (testing "standard: shifted so none is shallower than the depth, keeping their nesting"
      (is (= [2 3] (map :depth (at-least-depth 2 entries)))))
    (testing "edge: already deep enough, or none"
      (is (= [0 1] (map :depth (at-least-depth 0 entries))))
      (is (= [] (at-least-depth 3 []))))))

(deftest take-trace!
  (let [take-trace! @#'returned/take-trace!
        [a b c] (log/log (log/log (log/log [] "a") "b") "c")
        trace (fill-trace {:logs (atom [a b c])})]
    (testing "standard: the entries from the index on, removed from the trace"
      (is (= [b c] (take-trace! trace 1)))
      (is (= [a] @(:logs trace))))
    (testing "edge: an index past the end takes nothing"
      (is (= [] (take-trace! trace 5)))
      (is (= [a] @(:logs trace))))))

(deftest bucket-returned
  (testing "standard: the call's lines and returning: around the bucket's own logs"
    (let [trace (fill-trace {})
          ret (bucket/grab 2 :logs (log/log [] "inside"))
          b (returned/bucket-returned trace (place {:entered-at 0}) "f" nil [] ret)]
      (is (= ["inside" "returning: 2" "<-- f"] (printed b)))))
  (testing "standard: streamed: the bucket's own entries, then the closing ones; not what the args held"
    (let [streamed (atom [])
          trace (streaming-trace streamed)
          arg (bucket/grab 1 :logs (log/log [] "before"))
          ret (log/log arg "inside")
          b (returned/bucket-returned trace (place {:entered-at 0}) "f" nil [arg] ret)]
      (stream/stream! trace (:logs arg))
      (is (= ["before" "inside" "returning: 1" "<-- f"] (printed b)))
      (is (= ["before" "inside" "returning: 1" "<-- f"] (printed @streamed)))))
  (testing "edge: new errors: no returning: line, the <-- entry names them"
    (let [ret (bucket/grab nil :errors ["refused"])
          b (returned/bucket-returned (fill-trace {}) (place {:entered-at 0}) "f" nil [] ret)]
      (is (= ["<-- f"] (printed b)))
      (is (= {:event :exit :fn "f" :error "refused"} (:call (last (:logs b)))))))
  (testing "edge: errors an argument already had are not the call's"
    (let [arg (bucket/grab nil :errors ["old"])
          b (returned/bucket-returned (fill-trace {}) (place {:entered-at 0}) "f" nil [arg] arg)]
      (is (= ["returning: nil" "<-- f"] (printed b))))))
