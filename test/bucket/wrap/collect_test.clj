(ns bucket.wrap.collect-test
  "Tests of bucket.wrap.collect, what fill collects while it runs, one
   deftest per var: the standard calls first, then the edge cases. fill
   itself is tested in wrap_test."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.entry :as entry]
            [bucket.wrap.collect :as collect]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [fill-trace printed printed-logs]]))

(deftest *trace*
  (testing "standard: nil outside fill, the trace while it runs"
    (is (nil? collect/*trace*))
    (is (= [:logs :opts :record-fn :seen] (:value (collect/filled {} (fn [] (vec (sort (keys collect/*trace*))))))))))

(deftest traced-call
  (testing "standard: --> args: returning: <-- around the call, its value returned"
    (let [trace (fill-trace {})]
      (is (= 3 (collect/traced-call trace "f" nil + [1 2])))
      (is (= ["--> f" "args: [1 2]" "returning: 3" "<-- f"] (map :value (printed-logs @(:logs trace)))))))
  (testing "standard: a bucket returned keeps the call's lines in its logs"
    (let [trace (fill-trace {})
          b (collect/traced-call trace "f" nil (fn [] (bucket/grab 1)) [])]
      (is (= ["--> f" "args: []" "returning: 1" "<-- f"] (printed b)))
      (is (= [] @(:logs trace)))))
  (testing "edge: an exception is recorded and rethrown unchanged"
    (let [trace (fill-trace {})
          boom (ex-info "boom" {})]
      (is (identical? boom (try (collect/traced-call trace "f" nil (fn [] (throw boom)) [])
                                (catch clojure.lang.ExceptionInfo e e))))
      (is (= ["--> f" "args: []" "threw ExceptionInfo: boom" "<-- f (threw)"]
             (map :value (printed-logs @(:logs trace))))))))

(deftest printed-line!
  (testing "standard: an :output entry at the current depth"
    (let [trace (fill-trace {})]
      (binding [entry/*depth* 2]
        (@#'collect/printed-line! trace "hello"))
      (is (= [[2 :output "hello"]] (map (juxt :depth :kind :value) @(:logs trace)))))))

(deftest bucket-of
  (let [bucket-of @#'collect/bucket-of]
    (testing "standard: the value, after the trace's entries, named and with meta"
      (let [b (bucket-of {:name "job" :meta {:a 1}} (fill-trace {}) 3 nil)]
        (is (= ["job" {:a 1} 3 []] ((juxt :name :meta :value :errors) b)))))
    (testing "standard: a returned bucket is poured in: its value, logs, meta and errors"
      (let [b (bucket-of {} (fill-trace {}) (bucket/grab 2 :name "inner" :meta {:m 1} :errors ["bad"]) nil)]
        (is (= ["inner" {:m 1} 2] ((juxt :name :meta :value) b)))
        (is (= ["bad"] (map :message (:errors b))))))
    (testing "edge: a failure: its caught entry, no value"
      (let [b (bucket-of {} (fill-trace {}) nil (ex-info "boom" {}))]
        (is (= [:thrown] (map :kind (:errors b))))
        (is (nil? (:value b)))))
    (testing "edge: the options' name and meta win over the returned bucket's"
      (let [b (bucket-of {:name "outer" :meta {:m 2}} (fill-trace {}) (bucket/grab 2 :name "inner" :meta {:m 1}) nil)]
        (is (= ["outer" {:m 2}] ((juxt :name :meta) b)))))))

(deftest filled
  (testing "standard: the bucket of the call"
    (is (= 3 (:value (collect/filled {} (fn [] 3))))))
  (testing "standard: printed lines captured as :output entries"
    (is (= ["hi"] (printed (collect/filled {} (fn [] (println "hi")))))))
  (testing "standard: :stream-fn gets each entry as it is recorded, all of the bucket's, in its order"
    (let [streamed (atom [])
          b (collect/filled {:stream-fn (fn [entry] (swap! streamed conj entry))}
                            (fn [] (println "one") (println "two") (bucket/grab 2 :logs (log/log [] "own"))))]
      (is (= ["one" "two" "own"] (printed b)))
      (is (= (printed b) (printed @streamed)))))
  (testing "edge: :capture-stdout? false leaves them on the console"
    (is (= "hi\n" (with-out-str (collect/filled {:capture-stdout? false} (fn [] (println "hi")))))))
  (testing "edge: an exception fails the bucket; :throw-if lets it through"
    (is (bucket/failed? (collect/filled {} (fn [] (throw (ex-info "boom" {}))))))
    (is (thrown? clojure.lang.ExceptionInfo (collect/filled {:throw-if any?} (fn [] (throw (ex-info "boom" {}))))))))
