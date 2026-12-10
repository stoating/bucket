(ns bucket.wrap.wrap-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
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
      (is (= [] (:errors resp)))
      (is (= [[4 "--> bucket.wrap.wrap-test/add"]
              [4 "args: [1 2]"]
              [4 "returning: 3"]
              [4 "<-- bucket.wrap.wrap-test/add"]]
             (values+indents resp)))
      (is (= 0 (:indent-next (last (:logs resp))))))))

(deftest wrap-returns-fn-without-buckets
  (testing "(wrap f) and (wrap f opts) return a reusable variadic fn"
    (let [plus (wrap/wrap add)
          quiet (wrap/wrap {:log-function? false :log-args? false :log-return? false} add)]
      (is (fn? plus))
      (is (= 7 (:value (plus (bucket/grab 3) (bucket/grab 4)))))
      (is (= [] (:logs (quiet (bucket/grab 3) (bucket/grab 4))))))))

(deftest wrap-with-opts-and-buckets
  (testing "(wrap f opts b1 b2) calls immediately with options"
    (let [resp (wrap/wrap {:log-args? false} add (bucket/grab 1) (bucket/grab 2))]
      (is (= 3 (:value resp)))
      (is (= ["--> bucket.wrap.wrap-test/add" "returning: 3" "<-- bucket.wrap.wrap-test/add"]
             (map :value (:logs resp)))))))

(deftest wrap-single-and-zero-args
  (testing "unary and nullary functions"
    (is (= 6 (:value (wrap/wrap inc (bucket/grab 5)))))
    (let [resp ((wrap/wrap (constantly :hi)))]
      (is (= :hi (:value resp)))
      (is (= "args: []" (:value (second (:logs resp))))))))

(deftest wrap-rejects-plain-values
  (testing "with :grab-args :never, non-bucket arguments raise a helpful error"
    (let [e (try (wrap/wrap {:grab-args :never} add (bucket/grab 1) 2) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (= 1 (:index (ex-data e))))
      (is (str/includes? (ex-message e) "bucket/grab")))))

(deftest wrap-uses-fn-name-metadata
  (testing ":name metadata overrides the class-derived name"
    (let [resp (wrap/wrap (with-meta add {:name 'plus}) (bucket/grab 1) (bucket/grab 2))]
      (is (= "--> plus" (:value (first (:logs resp))))))))

(defn- traced-name [f & args]
  (subs (:value (first (:logs (apply wrap/wrap f args)))) 4))

(defn- make-anon [] (fn [x] x))
(defn- make-local [] (letfn [(price [x] x)] price))

(deftest wrap-names-functions
  (testing "names rebuilt from the compiled class"
    (is (= "clojure.core//" (traced-name / 1 2)))
    (is (= "clojure.core/inc" (traced-name inc 1)))
    (is (= "clojure.core/<=" (traced-name <= 1 2)))
    (is (= "Math/abs" (traced-name Math/abs -1)))
    (is (= "String/.toUpperCase" (traced-name String/.toUpperCase "a")))
    (is (= "StringBuilder/new" (traced-name StringBuilder/new "a")))
    (is (= "clojure.core/comp/fn" (traced-name (comp inc inc) 1)))
    (is (= "clojure.core/partial/fn" (traced-name (partial + 1) 1)))
    (is (= "bucket.wrap.wrap-test/make-anon/fn" (traced-name (make-anon) 1)))
    (is (= "bucket.wrap.wrap-test/price" (traced-name (make-local) 1)))
    (is (= "bucket.wrap.wrap-test/fn" (traced-name (fn [x] (inc x)) 1))))
  (testing ":fn-name overrides it, in trace lines and skip warnings"
    (is (= "abs" (traced-name {:fn-name "abs"} Math/abs -1)))
    (let [failed (bucket/fail (bucket/grab 1) "boom")]
      (is (= "skipped wrap abs: the bucket has 1 error"
             (:value (last (:logs (wrap/wrap {:fn-name "abs"} Math/abs failed))))))
      (is (= "skipped bucketize abs: the bucket has 1 error"
             (:value (last (:logs ((bucket/bucketize Math/abs :fn-name "abs") failed)))))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":fn-name must be a non-blank string"
                          (wrap/wrap {:fn-name :abs} Math/abs -1)))))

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
              [6 "returning: 3"]
              [6 "<-- bucket.wrap.wrap-test/add"]]
             (rest (values+indents resp))))
      (is (= 2 (:indent-next (last (:logs resp))))))))

(deftest wrap-dedupes-shared-log-prefix
  (testing "buckets derived from one another don't duplicate shared logs"
    (let [b1 (wrap/wrap add (bucket/grab 1) (bucket/grab 1))
          b2 (bucket/pass b1 (fn [x] (wrap/wrap add (bucket/grab x) (bucket/grab 10))))
          resp (wrap/wrap add b1 b2)]
      (is (= 14 (:value resp)))
      (is (= ["args: [1 1]" "args: [2 10]" "args: [2 12]"]
             (filter (fn [x] (str/starts-with? x "args")) (map :value (:logs resp)))))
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

(deftest wrap-collects-all-argument-errors
  (testing "every failed argument's errors are returned, tagged with their bucket"
    (let [b1 (bucket/grab 1 :errors [{:message "first failed"}])
          b2 (bucket/grab 2 :errors [{:message "second failed"}])
          resp (wrap/wrap add b1 b2)]
      (is (= ["first failed" "second failed"] (map :message (:errors resp))))
      (is (= [nil (:id b2)] (map :bucket (:errors resp)))
          "the first argument's errors belong to the result; others record their origin")
      (is (= (:id b1) (:id resp))))))

(deftest wrap-rejects-unknown-options
  (testing "a misspelled option throws with a suggestion"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :log-args\?"
                          (wrap/wrap {:log-arg? false} add (bucket/grab 1) (bucket/grab 2))))))

(deftest wrap-meta-strategy
  (testing ":meta controls how argument and returned meta combine"
    (let [b1 (bucket/grab 1 :meta {:a 1})
          b2 (bucket/grab 2 :meta {:b 2})
          f (fn [x y] (bucket/grab (+ x y) :meta {:c 3}))]
      (is (= {:a 1 :b 2 :c 3} (:meta (wrap/wrap f b1 b2))))
      (is (= {:a 1} (:meta (wrap/wrap {:meta :take-first} f b1 b2)))))))

(deftest wrap-short-circuits-on-input-error
  (testing "f is not called when an argument already carries an error"
    (let [called (atom false)
          ex (Exception. "earlier")
          resp (wrap/wrap (fn [& _] (reset! called true))
                          (bucket/grab 1)
                          (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "earlier"}])
                          (bucket/grab 3))]
      (is (false? @called))
      (is (= [{:exception ex :message "earlier"} {:message "earlier"}]
             (map (fn [x] (dissoc x :bucket)) (:errors resp))))
      (is (nil? (:value resp)))
      (is (= [[:warning "skipped wrap bucket.wrap.wrap-test/fn: the bucket has 2 errors"]]
             (map (juxt :level :value) (:logs resp)))
          "no trace logs for a call that never ran, only the skip")))
  (testing ":log-skip? false leaves no log"
    (is (= [] (:logs (wrap/wrap {:log-skip? false} inc (bucket/grab nil :errors ["x"])))))))

(deftest wrap-catches-exceptions
  (testing "exceptions become :error, keeping identity, meta and trace logs"
    (let [b1 (bucket/grab 1 :name "job" :meta {:user "bob"})
          resp (wrap/wrap boom b1 (bucket/grab 2))]
      (is (nil? (:value resp)))
      (is (= "explode" (:message (first (:errors resp)))))
      (is (= (:id b1) (:id resp)))
      (is (= "job" (:name resp)))
      (is (= {:user "bob"} (:meta resp)))
      (is (= ["--> bucket.wrap.wrap-test/boom" "args: [1 2]" "<-- bucket.wrap.wrap-test/boom"]
             (map :value (:logs resp)))))))

(deftest wrap-propagates-returned-error
  (testing "an error bucket returned by f becomes the result's error"
    (let [ex (Exception. "nope")
          resp (wrap/wrap (fn [_] (bucket/grab nil :errors [{:exception ex :message (ex-message ex)} {:message "nope"}])) (bucket/grab 1))]
      (is (= [{:exception ex :message "nope"} {:message "nope"}] (:errors resp))))))

(deftest wrap-redacts-secret-args
  (testing "argument logging redacts password-like values by default"
    (let [resp (wrap/wrap (fn [_ _] :ok) (bucket/grab "user") (bucket/grab "password=hunter2"))]
      (is (= "* log redacted *" (:value (second (:logs resp))))))
    (let [resp (wrap/wrap {:args-check-secrets false} (fn [_ _] :ok)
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
              [12 "returning: 33"]
              [12 "<-- bucket.wrap.wrap-test/inner"]
              [8 "returning: {:middle 33}"]
              [8 "<-- bucket.wrap.wrap-test/middle"]
              [4 "returning: {:outer {:middle 33}}"]
              [4 "<-- bucket.wrap.wrap-test/outer"]
              [0 "after"]]
             (values+indents resp))))))

(deftest wrap-nested-error-short-circuits-outer
  (testing "an inner failure surfaces as the outer result's error"
    (let [f (fn [x] (bucket/pass (wrap/wrap boom (bucket/grab x))
                                 (fn [_] (bucket/grab :unreachable))))
          resp (wrap/wrap f (bucket/grab 1))]
      (is (nil? (:value resp)))
      (is (= ["explode"] (map :message (:errors resp)))))))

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
              [4 "returning: 50"]
              [4 "<-- bucket.wrap.wrap-test/plain-nested"]]
             (values+indents resp))))))

(deftest wrap-nested-depth-aware-indent
  (testing "depth-aware mode indents output by stack depth"
    (let [resp (wrap/wrap {:redirect-mode :depth-aware} plain-nested (bucket/grab 5))]
      (is (= 50 (:value resp)))
      (is (= [4 4 4 8 12 8 4 4 4 4] (map :indent (:logs resp)))))))

(deftest wrap-nested-stack-exclude-flattened
  (testing "stack exclusions flatten nested stdout indentation"
    (let [resp (wrap/wrap {:stack-exclude {:exclude ["bucket.wrap.wrap_test$"] :mode :append}
                           :redirect-mode :depth-aware}
                          plain-nested
                          (bucket/grab 5))]
      (is (every? #{4} (map :indent (:logs resp)))))))

(deftest wrap-threaded-indent
  (testing "threaded helpers emit depth-aware indentation"
    (let [resp (wrap/wrap {:redirect-mode :depth-aware} plain-threaded-nested (bucket/grab 5))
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
      (is (= [4 4 4 8 12 8 8 12 8 4 4 4] (map :indent (:logs resp)))))))

(deftest wrap-log-return
  (testing ":log-return? false turns it off"
    (is (not-any? (fn [x] (re-find #"^returning" (:value x)))
                  (:logs (wrap/wrap {:log-return? false} + (bucket/grab 1) (bucket/grab 2))))))
  (testing "by default the value is logged between args and <--, at the args indent"
    (let [resp (wrap/wrap + (bucket/grab 1) (bucket/grab 2))
          logs (:logs resp)]
      (is (= ["--> clojure.core/+" "args: [1 2]" "returning: 3" "<-- clojure.core/+"]
             (map :value logs)))
      (is (= (:indent (nth logs 1)) (:indent (nth logs 2))))))
  (testing "large values are pretty-printed with continuation lines aligned"
    (let [v (into (sorted-map) (map (fn [i] [(keyword (str "item-" i)) (apply str (repeat 10 i))]) (range 8)))
          line (:value (nth (:logs (wrap/wrap {:log-return? true} identity (bucket/grab v))) 2))]
      (is (re-find #"^returning: \{:item-0 \"0000000000\",\n            :item-1" line))))
  (testing "secrets are redacted"
    (let [line (fn [opts v] (:value (nth (:logs (wrap/wrap (merge {:log-return? true} opts) identity (bucket/grab v))) 2)))]
      (is (= "returning: {:user \"ann\", :pw <redacted>}"
             (line {:secret-keys #{:pw} :args-check-secrets false} {:user "ann" :pw "x"})))
      (is (= "* log redacted *" (line {} {:user "ann" :pw "x"}))
          "the password heuristic hides the whole line, like it does for args")
      (is (= "returning: <redacted>" (line {} (secret/mark "t0k"))))))
  (testing "nothing is logged when the call failed"
    (let [resp ((wrap/wrap {:log-return? true} (fn [] (throw (ex-info "boom" {})))))]
      (is (not-any? (fn [x] (re-find #"^returning" (:value x))) (:logs resp))))))

(deftest wrap-grab-args
  (testing ":auto (default) grabs plain values; buckets pass through"
    (let [b4 (bucket/grab 4 :meta {:from :b4} :logs (log/log [] "four"))
          resp (wrap/wrap / 10 b4)]
      (is (= 5/2 (:value resp)))
      (is (= {:from :b4} (:meta resp)))
      (is (= ["four" "args: [10 4]" "returning: 5/2"]
             (remove (fn [x] (re-find #"^(-->|<--)" x)) (map :value (:logs resp)))))))
  (testing "a reusable function that takes plain values"
    (let [safe-div (wrap/wrap /)]
      (is (= 5/2 (:value (safe-div 10 4))))
      (is (= "Divide by zero" (:message (first (:errors (safe-div 1 0))))))))
  (testing "a map argument is an argument, never options"
    (is (= 1 (:value (wrap/wrap count {:a 1}))))
    (is (= 1 (:value (wrap/wrap {} {:a 1} :a))) "a map as the function needs options in front"))
  (testing "buckets keep their identity"
    (let [b (bucket/grab 1 :name "n")]
      (is (= [(:id b) "n" 2] ((juxt :id :name :value) (wrap/wrap inc b))))))
  (testing "a failed bucket argument still short-circuits"
    (is (bucket/failed? (wrap/wrap inc (bucket/grab nil :errors ["x"])))))
  (testing ":never requires buckets"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: argument 0 is not a bucket"
                          (wrap/wrap {:grab-args :never} inc 1)))
    (is (= 2 (:value (wrap/wrap {:grab-args :never} inc (bucket/grab 1))))))
  (testing ":always grabs buckets too, so f sees the bucket itself"
    (let [b (bucket/grab 1 :name "n")
          resp (wrap/wrap {:grab-args :always} (juxt :name :value) b)]
      (is (= ["n" 1] (:value resp)))
      (is (not= (:id b) (:id resp)))))
  (testing "invalid modes and missing functions throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"invalid :grab-args :sometimes"
                          (wrap/wrap {:grab-args :sometimes} inc 1)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"wrap: expected a function after the options map"
                          (wrap/wrap {:log-args? false} 1 2)))))

(deftest split-options
  (let [split-options @#'wrap/split-options]
    (is (= [{:a 1} inc 2] (split-options [{:a 1} inc 2])))
    (is (= [{} inc 2] (split-options [inc 2])) "no options map: {} is added")
    (let [b (bucket/grab 1)]
      (is (= [{} inc b] (split-options [inc b])))
      (is (= {} (first (split-options [b]))) "a leading bucket is not an options map"))))
