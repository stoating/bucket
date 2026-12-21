(ns bucket.wrap.call-test
  "Tests of bucket.wrap.call, what step and trace put around the call of
   f, one deftest per var: the standard calls first, then the edge cases."
  (:require [bucket :as bucket]
            [bucket.core.type :as type]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.wrap.call :as call]
            [clojure.test :refer [deftest is testing]]))

(defn- boom-thunk [] (throw (ex-info "boom" {})))

(def ^:private viewed (with-meta (fn [x] [x x]) {:bucket/show-return count}))

(deftest named
  (testing "standard: g named, carrying f's :bucket/show-return"
    (let [g (call/named (fn [] 1) "my/f" viewed)]
      (is (= {:name "my/f" :bucket/show-return count} (meta g)))
      (is (= 1 (g)))))
  (testing "edge: f without a view: just the name"
    (is (= {:name "my/f"} (meta (call/named (fn [] 1) "my/f" inc))))))

(deftest step-monad
  (testing "standard: the Bucket monad, leaving exceptions to the caller"
    (is (= 2 (:value (bucket/pass (bucket/grab 1) (fn [x] (bucket/grab (inc x)))))))
    (is (some? call/step-monad))))

(deftest with-output
  (let [made (bucket/grab 1 :logs (log/log [] "own"))]
    (testing "standard: the printed lines as :output entries, before f's own logs"
      (let [b (call/with-output made "f" nil ["a line"])]
        (is (= [:output nil] (map :kind (:logs b))))
        (is (= ["a line" "own"] (map :value (:logs b))))))
    (testing "standard: a bucket in a bucket is joined"
      (let [b (call/with-output (bucket/grab (bucket/grab 2 :logs (log/log [] "inner"))) "f" nil [])]
        (is (= 2 (:value b)))
        (is (= ["inner"] (map :value (:logs b))))))
    (testing "edge: a record-fn leaving the lines out"
      (is (= ["own"] (map :value (:logs (call/with-output made "f" (constantly nil) ["a line"]))))))
    (testing "edge: nothing printed"
      (is (= made (call/with-output made "f" nil []))))))

(deftest unwrapping-secrets
  (let [pw (secret/mark "hunter2")
        seen (fn [args] (first args))]
    (testing "standard: with unwrap?, the plain value, hidden meanwhile"
      (is (= "hunter2" (call/unwrapping-secrets true seen [pw])))
      (is (= #{"hunter2"} (call/unwrapping-secrets true (fn [_] secret/*revealed*) [pw]))))
    (testing "standard: without, the marked value"
      (is (identical? pw (call/unwrapping-secrets false seen [pw]))))
    (testing "edge: nothing marked: called as it is"
      (is (= 1 (call/unwrapping-secrets true seen [1]))))))

(deftest trace-monad
  (testing "standard: a monad, distinct from the step's"
    (is (some? call/trace-monad))
    (is (not (identical? call/trace-monad call/step-monad)))))

(deftest traced-options
  (let [options (call/traced-options inc "f" nil nil)]
    (testing "standard: named, its entries bucket's"
      (is (= "f" (:name options)))
      (is (= {:kind :enter :fn "f" :value nil :depth 0 :call {:event :enter :fn "f"}}
             ((:entry options) [:enter "f"]))))
    (testing "standard: the step captures what f prints, not the trace"
      (is (false? (:capture-stdout? options))))
    (testing "standard: exceptions caught by default"
      (is (= type/attempt (:attempt options))))
    (testing "edge: :throw-if any? lets them through"
      (is (thrown? clojure.lang.ExceptionInfo
                   ((:attempt (call/traced-options inc "f" nil any?)) boom-thunk))))))
