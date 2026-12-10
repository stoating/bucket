(ns bucket.log.unmark-test
  (:require [bucket :as bucket]
            [bucket.error.entry :as error-entry]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.error.print :as error-print]
            [bucket.spouts.helpers.transform :as transform]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn check-password [user pw] (and (= user "ann") (= pw "hunter2")))

(defn- texts [b] (mapv :value (:logs b)))
(defn- leaks? [b] (some (fn [x] (str/includes? x "hunter2")) (texts b)))

(deftest wrap-unmarks-arguments
  (testing "an ordinary function gets the real value; the args: line stays redacted"
    (let [b (wrap/wrap check-password "ann" (secret/mark "hunter2"))]
      (is (true? (:value b)))
      (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))))
  (testing "at any depth of maps, vectors, sets and lists"
    (let [b (wrap/wrap (fn [cfg] (check-password (:user cfg) (first (:pws cfg))))
                       {:user "ann" :pws [(secret/mark "hunter2")]})]
      (is (true? (:value b)))))

  (testing "lazy sequences are left alone (not realized, not unwrapped)"
    (let [xs (map identity [(secret/mark "hunter2")])
          b (wrap/wrap (fn [x] (identical? xs x)) xs)]
      (is (true? (:value b)))))
  (testing ":unmark-args :never passes them marked"
    (let [b (wrap/wrap {:unmark-args :never} check-password "ann" (secret/mark "hunter2"))]
      (is (false? (:value b))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unmark-args"
                          (wrap/wrap {:unmark-args :yes} identity 1)))))

(deftest revealed-values-stay-hidden
  (let [pw (secret/mark "hunter2")]
    (testing "printed output"
      (let [b (wrap/wrap (fn [p] (println "logging in with" p "and" (str p "!"))) pw)]
        (is (some #{"logging in with <redacted> and <redacted>!"} (texts b)))
        (is (not (leaks? b)))))
    (testing "the returning: line (the value itself is the function's result)"
      (let [b (wrap/wrap identity pw)]
        (is (some #{"returning: <redacted>"} (texts b)))
        (is (= "hunter2" (:value b)))))
    (testing "long secrets aren't cut before hiding, so no prefix survives"
      (let [long-pw (apply str (repeat 300 "k"))
            b (wrap/wrap (fn [p] {:token p}) (secret/mark long-pw))]
        (is (not-any? (fn [x] (str/includes? x "kkkk")) (texts b)))))
    (testing "nested wrap calls that receive the plain value"
      (let [b (wrap/wrap (fn [p] (wrap/wrap check-password "ann" p)) pw)]
        (is (true? (:value b)))
        (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))
        (is (not (leaks? b)))))
    (testing "errors: message, data, ex-data and stack trace"
      (let [b (wrap/wrap (fn [p] (throw (ex-info (str "bad password " p) {:pw p}))) pw)
            e (first (:errors b))
            printed (with-out-str (bucket/print b :out :stdout))]
        (is (bucket/failed? b))
        (is (= "bad password <redacted>" (:message e)))
        (is (= {:pw '<redacted>} (error-entry/exception-data e (:exception e))))
        (is (not (str/includes? (error-entry/stacktrace e) "hunter2")))
        (is (not (str/includes? (transform/serialize-to-edn b) "hunter2")))
        (is (not (str/includes? (transform/serialize-to-json b) "hunter2")))
        (is (not (str/includes? (error-print/errors-text (:errors b)) "hunter2")))
        (is (not (str/includes? printed "hunter2")))))
    (testing "short secrets are hidden only as whole values"
      (let [b (wrap/wrap (fn [p] (println "pin" p "in about") p) (secret/mark "ab"))]
        (is (some #{"pin ab in about"} (texts b)))
        (is (some #{"returning: <redacted>"} (texts b)))))
    (testing "nothing is hidden after the call"
      (wrap/wrap identity pw)
      (is (= ["hunter2"] (texts (log/log (bucket/grab 1) "hunter2")))))))

(deftest bucketize-unmarks-arguments
  (let [check (bucket/bucketize check-password)]
    (is (true? (:value (check "ann" (secret/mark "hunter2")))))
    (let [b ((bucket/bucketize (fn [p] (throw (ex-info (str "bad " p) {})))) (secret/mark "hunter2"))]
      (is (= "bad <redacted>" (:message (first (:errors b))))))
    (is (false? (:value ((bucket/bucketize check-password :unmark-args :never) "ann" (secret/mark "hunter2")))))))
