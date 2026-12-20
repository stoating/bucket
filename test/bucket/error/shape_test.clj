(ns bucket.error.shape-test
  (:require [bucket :as bucket]
            [bucket.error :as error]
            [bucket.error.entry :as entry]
            [bucket.error.shape :as shape]
            [bucket.log.secret :as secret]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]
            [bucket.util.entries :as entries]))

(def ^:private errors
  [{:kind :thrown :exception (RuntimeException. "boom") :message "boom"}
   {:kind :misuse :message "misused"}])

(deftest pipeline-and-each
  (is (= ["misused"] (map :message ((entries/pipeline (entries/each (fn [e] (when (:message e) e)))
                                                    (shape/without :thrown))
                                    errors)))))

(deftest without
  (is (= [:thrown] (map :kind ((error/without :misuse) errors))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/without: invalid :kind :oops"
                        (misusing (fn [] (error/without :oops))))))

(deftest frames
  (is (= [3 3] (map ::entry/max-frames ((error/frames 3) errors))))
  (is (= [nil nil] (map ::entry/max-frames ((error/frames :all) errors)))))

(deftest standard
  (testing "5 frames by default"
    (is (= [5 5] (map ::entry/max-frames ((error/standard) errors)))))
  (testing ":max-frames, or :all"
    (is (= [1 1] (map ::entry/max-frames ((error/standard :max-frames 1) errors))))
    (is (= [nil nil] (map ::entry/max-frames ((error/standard :max-frames :all) errors)))))
  (testing "checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/standard: :max-frames must be a whole number"
                          (misusing (fn [] (error/standard :max-frames "5")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/standard: unknown option :frames"
                          (misusing (fn [] (error/standard :frames 5)))))))

(deftest check-error-fn!
  (is (nil? (shape/check-error-fn! "spill" nil)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :error-fn must be a function of the error entries"
                        (shape/check-error-fn! "spill" 1))))

(defn- each-message
  "An error function setting each error's message to `message`."
  [message]
  (entries/each (fn [error] (assoc error :message message))))

(deftest shown
  (testing "a bucket or a vector, as the error function shows it"
    (is (= [:misuse] (map :kind (:errors (shape/shown (error/without :thrown) (bucket/grab nil :errors errors))))))
    (is (= [:misuse] (map :kind (shape/shown (error/without :thrown) errors)))))
  (testing "the standard error function by default"
    (is (= [5 5] (map ::entry/max-frames (shape/shown nil errors)))))
  (testing "secret-looking text in a message is redacted, whatever the function returns"
    (is (= "token=<redacted>" (:message (first (shape/shown (constantly [{:message "token=abc"}]) errors))))))
  (testing "strings the errors hid stay hidden, even put back by the function"
    (let [hiding (assoc (entry/make (ex-info "pw hunter22 failed" {}))
                        ::entry/scrub (secret/mark #{"hunter22"}))
          shown (shape/shown (each-message "leaked hunter22") [hiding])]
      (is (= "leaked <redacted>" (:message (first shown))))
      (is (not (str/includes? (entry/stacktrace (first shown)) "hunter22"))))))
