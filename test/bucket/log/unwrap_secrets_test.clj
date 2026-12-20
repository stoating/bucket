(ns bucket.log.unwrap-secrets-test
  (:require [bucket :as bucket]
            [bucket.error.entry :as error-entry]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.error.print :as error-print]
            [bucket.spouts.serialize :as serialize]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]
            [test-helpers :refer [printed]]))

(defn check-password [user pw] (and (= user "ann") (= pw "hunter2")))

(defn- texts [b] (printed b))
(defn- leaks? [b] (some (fn [x] (str/includes? x "hunter2")) (texts b)))

(defn- wrap-unwrapping
  "wrap with :unwrap-secrets? true: marked arguments reach f unwrapped."
  [f & args]
  (apply wrap/wrap {:unwrap-secrets? true} f args))

(deftest wrap-leaves-arguments-marked-by-default
  (testing "by default f gets the marked value: nothing to leak"
    (let [b (wrap/wrap check-password "ann" (secret/mark "hunter2"))]
      (is (false? (:value b)))
      (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))))
  (testing "a function returning or keeping it keeps it marked"
    (let [b (wrap/wrap (fn [p] {:token p}) (secret/mark "hunter2"))]
      (is (secret/secret? (:token (:value b))))
      (is (not (str/includes? (pr-str (:value b)) "hunter2")))))
  (testing "secret/reveal gets the text where it is used"
    (is (true? (:value (wrap/wrap (fn [user pw] (check-password user (secret/reveal pw)))
                                  "ann" (secret/mark "hunter2"))))))
  (testing ":unwrap-secrets? is checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":unwrap-secrets\? must be true or false, got :yes"
                          (misusing (fn [] (wrap/wrap {:unwrap-secrets? :yes} identity 1)))))))

(deftest wrap-unmarks-arguments-when-asked
  (testing "an ordinary function gets the real value; the args: line stays redacted"
    (let [b (wrap-unwrapping check-password "ann" (secret/mark "hunter2"))]
      (is (true? (:value b)))
      (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))))
  (testing "at any depth of maps, vectors, sets and lists"
    (let [b (wrap-unwrapping (fn [cfg] (check-password (:user cfg) (first (:pws cfg))))
                            {:user "ann" :pws [(secret/mark "hunter2")]})]
      (is (true? (:value b)))))
  (testing "lazy sequences are left alone (not realized, not unwrapped)"
    (let [xs (map identity [(secret/mark "hunter2")])
          b (wrap-unwrapping (fn [x] (identical? xs x)) xs)]
      (is (true? (:value b))))))

(deftest revealed-values-stay-hidden
  ;; with :unwrap-secrets? true, the text is hidden from what is recorded during the call
  (let [pw (secret/mark "hunter2")]
    (testing "printed output"
      (let [b (wrap-unwrapping (fn [p] (println "logging in with" p "and" (str p "!"))) pw)]
        (is (some #{"logging in with <redacted> and <redacted>!"} (texts b)))
        (is (not (leaks? b)))))
    (testing "the returning: line (the value itself is the function's result)"
      (let [b (wrap-unwrapping identity pw)]
        (is (some #{"returning: <redacted>"} (texts b)))
        (is (= "hunter2" (:value b)))))
    (testing "long secrets aren't cut before hiding, so no prefix survives"
      (let [long-pw (apply str (repeat 300 "k"))
            b (wrap/wrap (fn [p] {:token p}) (secret/mark long-pw))]
        (is (not-any? (fn [x] (str/includes? x "kkkk")) (texts b)))))
    (testing "nested wrap calls that receive the plain value"
      (let [b (wrap-unwrapping (fn [p] (wrap/wrap check-password "ann" p)) pw)]
        (is (true? (:value b)))
        (is (some #{"args: [\"ann\" <redacted>]"} (texts b)))
        (is (not (leaks? b)))))
    (testing "errors: message, data, ex-data and stack trace"
      (let [b (wrap-unwrapping (fn [p] (throw (ex-info (str "bad password " p) {:pw p}))) pw)
            e (first (:errors b))
            printed (with-out-str (bucket/print b :out :stdout))]
        (is (bucket/failed? b))
        (is (= "bad password <redacted>" (:message e)))
        (is (= {:pw '<redacted>} (error-entry/exception-data e (:exception e))))
        (is (not (str/includes? (error-entry/stacktrace e) "hunter2")))
        (is (not (str/includes? (serialize/serialize-to-edn b) "hunter2")))
        (is (not (str/includes? (serialize/serialize-to-json b) "hunter2")))
        (is (not (str/includes? (error-print/errors-text (:errors b)) "hunter2")))
        (is (not (str/includes? printed "hunter2")))))
    (testing "short secrets are hidden only as whole values"
      (let [b (wrap-unwrapping (fn [p] (println "pin" p "in about") p) (secret/mark "ab"))]
        (is (some #{"pin ab in about"} (texts b)))
        (is (some #{"returning: <redacted>"} (texts b)))))
    (testing "nothing is hidden after the call"
      (wrap-unwrapping identity pw)
      (is (= ["hunter2"] (texts (log/log (bucket/grab 1) "hunter2")))))))

(deftest bucketize-leaves-arguments-marked
  (testing "bucketize is the bare lift: marked arguments reach f marked"
    (is (false? (:value ((bucket/bucketize check-password) "ann" (secret/mark "hunter2"))))))
  (testing "lifting a step that unmarks unwraps them, and hides them from its errors"
    (is (true? (:value ((bucket/bucketize (bucket/step check-password :unwrap-secrets? true)) "ann" (secret/mark "hunter2")))))
    (let [b ((bucket/bucketize (bucket/step (fn [p] (throw (ex-info (str "bad " p) {}))) :unwrap-secrets? true)) (secret/mark "hunter2"))]
      (is (= "bad <redacted>" (:message (first (:errors b))))))))
