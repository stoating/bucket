(ns bucket.wrap.wrap-step-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [bucket.record :as record]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]))

(defn- boom-thunk [] (throw (ex-info "boom" {})))

(deftest step
  (testing "the value, the printed lines as logs, no trace"
    (let [made ((wrap/step (fn [x] (println "working on" x) (inc x))) 1)]
      (is (= 2 (:value made)))
      (is (= ["working on 1"] (map :value (:logs made))))
      (is (= [:output] (map :kind (:logs made))))))
  (testing "a throw becomes the error, as thrown"
    (let [made ((wrap/step (fn [] (throw (ex-info "boom" {})))))]
      (is (nil? (:value made)))
      (is (= [[:thrown "boom"]] (map (juxt :kind :message) (:errors made))))))
  (testing "a bucket returned is joined"
    (let [made ((wrap/step (fn [x] (log/info (bucket/grab x) "logged"))) 1)]
      (is (= 1 (:value made)))
      (is (= ["logged"] (map :value (:logs made))))))
  (testing ":capture-stdout? false lets the output through"
    (is (= "out\n" (with-out-str ((wrap/step (fn [] (println "out")) :capture-stdout? false))))))
  (testing ":throw-if lets through what pred accepts, catches the rest"
    (let [let-through (fn [e] (= :fatal (:kind (ex-data e))))
          made (wrap/step (fn [kind] (throw (ex-info "boom" {:kind kind}))) :throw-if let-through)]
      (is (thrown? clojure.lang.ExceptionInfo (made :fatal)))
      (is (bucket/failed? (made :minor)))))
  (testing "a throw-if pred that throws catches the original failure"
    (is (bucket/failed? ((wrap/step boom-thunk :throw-if (fn [_] (throw (ex-info "pred" {}))))))))
  (testing ":throw-if must be a function"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step: :throw-if must be a function"
                          (wrap/step inc :throw-if :fatal?))))
  (testing ":throw-if any? lets the exception through"
    (is (thrown? clojure.lang.ExceptionInfo ((wrap/step (fn [] (throw (ex-info "boom" {}))) :throw-if any?)))))
  (testing ":record-fn keeps what it keeps of the printed lines"
    (is (empty? (:logs ((wrap/step (fn [] (println "out")) :record-fn (record/standard :output? false)))))))
  (testing "printed secrets are redacted"
    (is (not (str/includes? (pr-str (:logs ((wrap/step (fn [] (println "Bearer abc.def.ghi"))))))
                            "abc.def.ghi"))))
  (testing "by default marked arguments reach f still marked"
    (is (true? (:value ((wrap/step secret/secret?) (secret/mark "hunter22"))))))
  (testing ":unwrap-secrets? true unwraps them, hidden from what f prints and throws"
    (let [made ((wrap/step (fn [pw] (println "using" pw) (throw (ex-info (str "bad " pw) {}))) :unwrap-secrets? true)
                (secret/mark "hunter22"))]
      (is (false? (secret/secret? (:value ((wrap/step identity :unwrap-secrets? true) (secret/mark "hunter22"))))))
      (is (not (str/includes? (pr-str (:logs made)) "hunter22")))
      (is (= "bad <redacted>" (:message (first (:errors made)))))))
  (testing "options are checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step: unknown option :capture"
                          (misusing (fn [] (wrap/step inc :capture true)))))))
