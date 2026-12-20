(ns bucket.wrap.wrap-recording-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.monad :as bucket-monad]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [monad.instrument :as instrument]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed printed-logs]]))

(defn add [x y] (+ x y))

(defn boom [& _] (throw (ex-info "explode" {:code 500})))

(defn values+depths
  "The depth and printed message of each of the bucket's log entries."
  [resp]
  (mapv (juxt :depth :value) (printed-logs resp)))

(deftest wrap-log-return
  (testing "the value is recorded between args and <--, at the args depth"
    (let [resp (wrap/wrap + (bucket/grab 1) (bucket/grab 2))
          logs (:logs resp)]
      (is (= ["--> clojure.core/+" "args: [1 2]" "returning: 3" "<-- clojure.core/+"]
             (printed resp)))
      (is (= (:depth (nth logs 1)) (:depth (nth logs 2))))))
  (testing "large values are pretty-printed with continuation lines aligned"
    (let [v (into (sorted-map) (map (fn [i] [(keyword (str "item-" i)) (apply str (repeat 10 i))]) (range 8)))
          line (nth (printed (wrap/wrap identity (bucket/grab v))) 2)]
      (is (re-find #"^returning: \{:item-0 \"0000000000\",\n            :item-1" line))))
  (testing "secrets are redacted, the rest of the value kept"
    (let [line (fn [v] (nth (printed (wrap/wrap identity (bucket/grab v))) 2))]
      (is (= "returning: {:user \"ann\", :pw <redacted>}" (line {:user "ann" :pw "x"})))
      (binding [secret/*secret-keys* #{:conn}]
        (is (= "returning: {:conn <redacted>}" (line {:conn "postgres://u@h/db"}))))
      (is (= "returning: <redacted>" (line (secret/mark "t0k"))))))
  (testing "nothing is recorded when the call failed"
    (let [resp ((wrap/wrap (fn [] (throw (ex-info "boom" {})))))]
      (is (not-any? (fn [entry] (= :return (:kind entry))) (:logs resp))))))

(deftest wrap-redacts-secret-args
  (testing "what looks like a secret is redacted when recorded, the rest kept"
    (let [resp (wrap/wrap (fn [& _] :ok) "user" "password=hunter2" {:api-key "k" :host "db"} :token "t")]
      (is (= [["user" "password=<redacted>" {:api-key '<redacted> :host "db"} :token '<redacted>]]
             (keep (fn [entry] (when (= :args (:kind entry)) (:value entry))) (:logs resp))))
      (is (not (re-find #"hunter2|\"k\"|\"t\"" (pr-str (:logs resp))))
          "the bucket's own logs never hold them"))))

(deftest wrap-secret-keys
  (let [cfg {:host "db.local" :conn-str "postgres://u@h/db" :opts {:conn-str "again" :retries 3}}
        args-line (fn [resp] (second (printed resp)))]
    (testing "flagged keys are redacted at any depth, the rest of the line kept"
      (binding [secret/*secret-keys* #{:conn-str}]
        (is (= (str "args: [{:host \"db.local\",\n"
                    "        :conn-str <redacted>,\n"
                    "        :opts {:conn-str <redacted>, :retries 3}}\n"
                    "       7]")
               (args-line (wrap/wrap (fn [_ _] :ok) cfg 7))))))
    (testing "flagged once, redacted from then on: printing later can't bring them back"
      (let [recorded (binding [secret/*secret-keys* #{:conn-str}] (wrap/wrap (fn [_] :ok) cfg))]
        (is (not (re-find #"postgres|again" (args-line recorded))))
        (is (re-find #"db\.local" (args-line recorded)))))))

(deftest wrap-records-depths
  (testing "the body is one level deeper than the --> / <-- lines"
    (is (= [[0 "--> clojure.core/inc"] [1 "args: [1]"] [1 "returning: 2"] [0 "<-- clojure.core/inc"]]
           (values+depths (wrap/wrap inc 1)))))
  (testing ":spacing is a print option now, not a wrap option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spacing"
                          (wrap/wrap {:spacing 2} inc 1)))))

(deftest wrap-is-traced
  (testing "wrap is monad.instrument/traced on the Bucket monad: the same lines, in bucket.wrap's layout"
    (let [traced-logs (->> ((instrument/traced bucket-monad/instance add) 1 2)
                           :logs
                           (map :value))
          wrapped-logs (->> (wrap/wrap add 1 2)
                            printed
                            (map str/trim))]
      (is (= traced-logs wrapped-logs)))))

(deftest wrap-marks-calls
  (testing "the --> and <-- entries carry a :call marker; a failed call says why"
    (let [nested (fn [x] (wrap/wrap boom x))
          resp (wrap/wrap {:fn-name "outer"} nested 1)]
      (is (= [{:event :enter :fn "outer"}
              {:event :enter :fn "bucket.wrap.wrap-recording-test/boom"}
              {:event :exit :fn "bucket.wrap.wrap-recording-test/boom" :error "ExceptionInfo: explode"}
              {:event :exit :fn "outer" :error "ExceptionInfo: explode"}]
             (keep :call (:logs resp)))))))

(defn- counted-pair {:bucket/show-return count} [x] [x x])

(deftest wrap-return-views
  (let [returning (fn [lines] (filter (fn [message] (str/starts-with? message "returning: ")) lines))
        inner (wrap/wrap {:fn-name "inner"} (fn [x] [x x]))
        outer (wrap/wrap {:fn-name "outer"} (fn [x] (inner x)))]
    (testing "a call handing up its nested call's value says so"
      (is (= ["returning: [1 1]" "returning: (passing previous result)"] (returning (printed (outer 1))))))
    (testing "the log function can show it again"
      (is (= ["returning: [1 1]" "returning: [1 1]"]
             (->> (:logs (outer 1))
                  ((log/standard :note-passed? false))
                  (map :value)
                  returning))))
    (testing "a var's :bucket/show-return picks what the line shows, as wrap-ns passes it"
      (is (= ["returning: 2"] (returning (printed (wrap/wrap #'counted-pair 1))))))
    (testing "and so does a function's"
      (is (= ["returning: 2"] (returning (printed (wrap/wrap (with-meta (fn [x] [x x]) {:bucket/show-return count}) 1))))))
    (testing "a view that throws: the line says so, the call succeeds"
      (let [result (wrap/wrap (with-meta (fn [x] (inc x)) {:bucket/show-return (fn [_] (throw (ex-info "no" {})))}) 1)]
        (is (= 2 (:value result)))
        (is (empty? (:errors result)))
        (is (= ["returning: <could not be logged: ExceptionInfo>"] (returning (printed result))))))))
