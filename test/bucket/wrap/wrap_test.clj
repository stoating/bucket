(ns bucket.wrap.wrap-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import [java.time Instant]))

(defn add [x y] (+ x y))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(defn values+indents [resp]
  (mapv (juxt :indent :value) (:logs resp)))

;;; Helper functions for stdout capture

(defn wrap-helper-level-3 [x]
  (println "Level 3: Processing" x)
  (* x 3))

(defn wrap-helper-level-2 [x]
  (println "Level 2: Starting with" x)
  (let [value (wrap-helper-level-3 x)]
    (println "Level 2: Got value" value)
    (+ value 10)))

(defn plain-nested [x]
  (println "Level 1: Begin nested processing")
  (let [intermediate (wrap-helper-level-2 x)]
    (println "Level 1: Intermediate value is" intermediate)
    (let [final (* intermediate 2)]
      (println "Level 1: Final value is" final)
      final)))

(defn log-thread [value message]
  (println message value)
  value)

(defn add-three [x]
  (wrap-helper-level-2 x))

(defn add-four [x]
  (wrap-helper-level-2 x))

(defn plain-threaded-nested [x]
  (-> x
      (log-thread "Thread Level 1: start")
      (add-three)
      (add-four)
      (log-thread "Thread Level 1: after helper")
      (* 3)))

;;; Calling forms

(deftest wrap-calls-with-multiple-buckets
  (testing "(wrap f b1 b2) applies f to the unwrapped values"
    (let [resp (wrap/wrap add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= [nil nil] (:error resp)))
      (is (= [[4 "--> bucket.wrap.wrap-test/add"]
              [4 "args: [1 2]"]
              [4 "<-- bucket.wrap.wrap-test/add"]]
             (values+indents resp)))
      (is (= 0 (:indent-next (last (:logs resp))))))))

(deftest wrap-returns-fn-without-buckets
  (testing "(wrap f) and (wrap f opts) return a reusable variadic fn"
    (let [plus (wrap/wrap add)
          quiet (wrap/wrap add {:log-function? false :log-args? false})]
      (is (fn? plus))
      (is (= 7 (:value (plus (bucket/grab 3) (bucket/grab 4)))))
      (is (= [] (:logs (quiet (bucket/grab 3) (bucket/grab 4))))))))

(deftest wrap-with-opts-and-buckets
  (testing "(wrap f opts b1 b2) calls immediately with options"
    (let [resp (wrap/wrap add {:log-args? false} (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= ["--> bucket.wrap.wrap-test/add" "<-- bucket.wrap.wrap-test/add"]
             (map :value (:logs resp)))))))

(deftest wrap-single-and-zero-args
  (testing "unary and nullary functions"
    (is (= 6 (:value (wrap/wrap inc (bucket/grab 5)))))
    (let [resp ((wrap/wrap (constantly :hi)))]
      (is (= :hi (:value resp)))
      (is (= "args: []" (:value (second (:logs resp))))))))

(deftest wrap-rejects-plain-values
  (testing "non-bucket arguments raise a helpful error"
    (let [e (try (wrap/wrap add (bucket/grab 1) 2) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= 1 (:index (ex-data e))))
      (is (str/includes? (ex-message e) "bucket/grab")))))

(deftest wrap-uses-fn-name-metadata
  (testing ":name metadata overrides the class-derived name"
    (let [resp (wrap/wrap (with-meta add {:name 'plus}) (bucket/grab 1) (bucket/grab 2))]
      (is (= "--> plus" (:value (first (:logs resp))))))))

;;; Bucket identity, meta and logs

(deftest wrap-keeps-first-bucket-identity
  (testing "result keeps the first argument's :id/:name and merges :meta"
    (let [b1 (bucket/grab 1 :name "first" :meta {:a 1 :shared :b1})
          b2 (bucket/grab 2 :meta {:b 2 :shared :b2})
          resp (wrap/wrap add b1 b2)]
      (is (= (:id b1) (:id resp)))
      (is (= "first" (:name resp)))
      (is (= {:a 1 :b 2 :shared :b2} (:meta resp))))))

(deftest wrap-accumulates-input-logs
  (testing "input logs come first, and nested indent continues from them"
    (let [l0 {:indent 2 :time (Instant/parse "2024-01-15T10:30:00Z") :level :info :value "before"}
          resp (wrap/wrap add (bucket/grab 1 :logs [l0]) (bucket/grab 2))]
      (is (= l0 (first (:logs resp))))
      (is (= [[6 "--> bucket.wrap.wrap-test/add"]
              [6 "args: [1 2]"]
              [6 "<-- bucket.wrap.wrap-test/add"]]
             (rest (values+indents resp))))
      (is (= 2 (:indent-next (last (:logs resp))))))))

(deftest wrap-dedupes-shared-log-prefix
  (testing "buckets derived from one another don't duplicate shared logs"
    (let [b1 (wrap/wrap add (bucket/grab 1) (bucket/grab 1))
          b2 (bucket/pass b1 #(wrap/wrap add (bucket/grab %) (bucket/grab 10)))
          resp (wrap/wrap add b1 b2)]
      (is (= 14 (:value resp)))
      (is (= ["args: [1 1]" "args: [2 10]" "args: [2 12]"]
             (filter #(str/starts-with? % "args") (map :value (:logs resp)))))
      (is (every? #{4} (map :indent (:logs resp)))
          "sequential calls stay at the same level"))))

(deftest wrap-merges-returned-bucket
  (testing "f may return a Bucket; its value, logs and meta are merged"
    (let [f (fn [x y] (bucket/grab (* x y) :meta {:op :mul} :logs (log/log [] "multiplying")))
          resp (wrap/wrap f (bucket/grab 3 :meta {:src :in}) (bucket/grab 4))]
      (is (= 12 (:value resp)))
      (is (= {:src :in :op :mul} (:meta resp)))
      (is (= [4 "multiplying"] (nth (values+indents resp) 2))
          "logs written inside f start at the trace indent"))))

;;; Errors

(deftest wrap-short-circuits-on-input-error
  (testing "f is not called when an argument already carries an error"
    (let [called (atom false)
          ex (Exception. "earlier")
          resp (wrap/wrap (fn [& _] (reset! called true))
                          (bucket/grab 1)
                          (bucket/grab nil :error [ex "earlier"])
                          (bucket/grab 3))]
      (is (false? @called))
      (is (= [ex "earlier"] (:error resp)))
      (is (nil? (:value resp)))
      (is (empty? (:logs resp)) "no trace logs for a call that never ran"))))

(deftest wrap-catches-exceptions
  (testing "exceptions become :error, keeping identity, meta and trace logs"
    (let [b1 (bucket/grab 1 :name "job" :meta {:user "bob"})
          resp (wrap/wrap boom b1 (bucket/grab 2))]
      (is (nil? (:value resp)))
      (is (= "explode" (ex-message (first (:error resp)))))
      (is (= (:id b1) (:id resp)))
      (is (= "job" (:name resp)))
      (is (= {:user "bob"} (:meta resp)))
      (is (= ["--> bucket.wrap.wrap-test/boom" "args: [1 2]" "<-- bucket.wrap.wrap-test/boom"]
             (map :value (:logs resp)))))))

(deftest wrap-propagates-returned-error
  (testing "an error bucket returned by f becomes the result's error"
    (let [ex (Exception. "nope")
          resp (wrap/wrap (fn [_] (bucket/grab nil :error [ex "nope"])) (bucket/grab 1))]
      (is (= [ex "nope"] (:error resp))))))

(deftest wrap-redacts-secret-args
  (testing "argument logging redacts password-like values by default"
    (let [resp (wrap/wrap (fn [_ _] :ok) (bucket/grab "user") (bucket/grab "password=hunter2"))]
      (is (= "* log redacted *" (:value (second (:logs resp))))))
    (let [resp (wrap/wrap (fn [_ _] :ok) {:args-check-secrets false}
                          (bucket/grab "user") (bucket/grab "password=hunter2"))]
      (is (= "args: [\"user\" \"password=hunter2\"]" (:value (second (:logs resp))))))))

;;; Nesting

(defn inner [x]
  (println "inner printing" x)
  (bucket/grab (* 3 x) :logs (log/log [] "inner log")))

(defn middle [x]
  (bucket/pass (wrap/wrap inner (bucket/grab (inc x)))
               (fn [v] (bucket/grab {:middle v}))))

(defn outer [x]
  (bucket/pass (wrap/wrap middle (bucket/grab (* 2 x)))
               (fn [v] (bucket/grab {:outer v}))))

(deftest wrap-nested-calls-indent
  (testing "wrapped calls made inside a wrapped fn nest beneath it"
    (let [resp (-> (wrap/wrap outer (bucket/grab 5))
                   (update :logs log/log "after"))]
      (is (= {:outer {:middle 33}} (:value resp)))
      (is (= [[4 "--> bucket.wrap.wrap-test/outer"]
              [4 "args: [5]"]
              [8 "--> bucket.wrap.wrap-test/middle"]
              [8 "args: [10]"]
              [12 "--> bucket.wrap.wrap-test/inner"]
              [12 "args: [11]"]
              [12 "inner printing 11"]
              [12 "inner log"]
              [12 "<-- bucket.wrap.wrap-test/inner"]
              [8 "<-- bucket.wrap.wrap-test/middle"]
              [4 "<-- bucket.wrap.wrap-test/outer"]
              [0 "after"]]
             (values+indents resp))))))

(deftest wrap-nested-error-short-circuits-outer
  (testing "an inner failure surfaces as the outer result's error"
    (let [f (fn [x] (bucket/pass (wrap/wrap boom (bucket/grab x))
                                 (fn [_] (bucket/grab :unreachable))))
          resp (wrap/wrap f (bucket/grab 1))]
      (is (nil? (:value resp)))
      (is (= "explode" (ex-message (first (:error resp))))))))

;;; Stdout capture

(deftest wrap-captures-stdout
  (testing "printed output is captured into logs at the trace indent"
    (let [resp (wrap/wrap plain-nested (bucket/grab 5))]
      (is (= 50 (:value resp)))
      (is (= [[4 "--> bucket.wrap.wrap-test/plain-nested"]
              [4 "args: [5]"]
              [4 "Level 1: Begin nested processing"]
              [4 "Level 2: Starting with 5"]
              [4 "Level 3: Processing 5"]
              [4 "Level 2: Got value 15"]
              [4 "Level 1: Intermediate value is 25"]
              [4 "Level 1: Final value is 50"]
              [4 "<-- bucket.wrap.wrap-test/plain-nested"]]
             (values+indents resp))))))

(deftest wrap-nested-depth-aware-indent
  (testing "depth-aware mode indents output by stack depth"
    (let [resp (wrap/wrap plain-nested {:redirect-mode :depth-aware} (bucket/grab 5))]
      (is (= 50 (:value resp)))
      (is (= [4 4 4 8 12 8 4 4 4] (map :indent (:logs resp)))))))

(deftest wrap-nested-stack-exclude-flattened
  (testing "stack exclusions flatten nested stdout indentation"
    (let [resp (wrap/wrap plain-nested
                          {:stack-exclude {:exclude ["bucket.wrap.wrap_test$"] :mode :append}
                           :redirect-mode :depth-aware}
                          (bucket/grab 5))]
      (is (every? #{4} (map :indent (:logs resp)))))))

(deftest wrap-threaded-indent
  (testing "threaded helpers emit depth-aware indentation"
    (let [resp (wrap/wrap plain-threaded-nested {:redirect-mode :depth-aware} (bucket/grab 5))
          values (map :value (:logs resp))]
      (is (= 255 (:value resp)))
      (is (= ["Thread Level 1: start 5"
              "Level 2: Starting with 5"
              "Level 3: Processing 5"
              "Level 2: Got value 15"
              "Level 2: Starting with 25"
              "Level 3: Processing 25"
              "Level 2: Got value 75"
              "Thread Level 1: after helper 85"]
             (subvec (vec values) 2 10)))
      (is (= [4 4 4 8 12 8 8 12 8 4 4] (map :indent (:logs resp)))))))
