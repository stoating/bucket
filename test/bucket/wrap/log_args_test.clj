(ns bucket.wrap.log-args-test
  (:require [bucket :as bucket]
            [bucket.log.secret :as secret]
            [bucket.wrap.wrapper.log-args :as wrap]
            [clojure.test :refer [deftest is testing]]))

(def demo-fn
  (with-meta
    (fn [b] (assoc b :value :ok))
    {:name 'demo}))

(deftest log-args-adds-log
  (testing "the call bucket's :value (argument vector) is logged"
    (let [f (wrap/log-args demo-fn)
          resp (f (bucket/grab [1 "bar"]))
          [args-log] (:logs resp)]
      (is (= :ok (:value resp)))
      (is (= "args: [1 \"bar\"]" (:value args-log)))
      (is (= 0 (:indent args-log))))))

(deftest log-args-redacts-passwords
  (testing "redacts password-like values by default"
    (let [f (wrap/log-args demo-fn)
          resp (f (bucket/grab ["password=secret"]))
          [arg-log] (:logs resp)]
      (is (= "* log redacted *" (:value arg-log))))))

(deftest log-args-no-redaction-when-disabled
  (testing "can disable password redaction"
    (let [f (wrap/log-args demo-fn :check-secrets? false)
          resp (f (bucket/grab ["password=secret"]))
          [arg-log] (:logs resp)]
      (is (= "args: [\"password=secret\"]" (:value arg-log))))))

(def cfg {:host "db.local"
          :conn-str "postgres://u@h/db"
          :opts {:conn-str "again" :retries 3}})

(deftest log-args-redacts-flagged-keys
  (testing "values under :secret-keys are redacted at any depth, rest of line kept"
    (let [f (wrap/log-args demo-fn :secret-keys #{:conn-str})
          [arg-log] (:logs (f (bucket/grab [cfg 7])))]
      (is (= "args: [{:host \"db.local\", :conn-str <redacted>, :opts {:conn-str <redacted>, :retries 3}} 7]"
             (:value arg-log)))))
  (testing "flagged keys apply even when regex checking is off"
    (let [f (wrap/log-args demo-fn :secret-keys #{:conn-str} :check-secrets? false)
          [arg-log] (:logs (f (bucket/grab [cfg])))]
      (is (not (re-find #"postgres" (:value arg-log)))))))

(deftest log-args-uses-global-flagged-keys
  (testing "keys in bucket.log.secret/*secret-keys* are redacted without options"
    (binding [secret/*secret-keys* #{:conn-str}]
      (let [[arg-log] (:logs ((wrap/log-args demo-fn) (bucket/grab [cfg])))]
        (is (not (re-find #"postgres|again" (:value arg-log))))
        (is (re-find #"db\.local" (:value arg-log)))))))
