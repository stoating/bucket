(ns bucket.error.shape-test
  "Tests of bucket.error.shape, the error functions (what of a bucket's
   errors is printed), one deftest per function: the standard calls first,
   then the edge cases."
  (:require [bucket :as bucket]
            [bucket.error.entry :as entry]
            [bucket.error.shape :as shape]
            [bucket.log.secret :as secret]
            [bucket.util.entries :as entries]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(def ^:private errors
  [{:kind :thrown :exception (RuntimeException. "boom") :message "boom"}
   {:kind :misuse :message "misused"}])

(deftest without
  (testing "standard: the errors of the kinds given left out"
    (is (= [:thrown] (map :kind ((shape/without :misuse) errors)))))
  (testing "standard: in a pipeline"
    (is (= ["misused"] (map :message ((entries/pipeline (entries/each (fn [e] (when (:message e) e)))
                                                        (shape/without :thrown))
                                      errors)))))
  (testing "edge: every kind leaves nothing"
    (is (= [] ((shape/without :reported :thrown :invalid :misuse) errors))))
  (testing "edge: an unknown kind throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/without: invalid :kind :oops"
                          (misusing (fn [] (shape/without :oops)))))))

(deftest frames-of
  (testing "standard: the error function, checked under the name given"
    (is (= [2 2] (map ::entry/max-frames ((@#'shape/frames-of "op" 2) errors))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"op: :max-frames"
                          (@#'shape/frames-of "op" -1)))))

(deftest frames
  (testing "standard: at most n frames of each, or all"
    (is (= [3 3] (map ::entry/max-frames ((shape/frames 3) errors))))
    (is (= [nil nil] (map ::entry/max-frames ((shape/frames :all) errors)))))
  (testing "edge: checked when made"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/frames: :max-frames must be a whole number"
                          (misusing (fn [] (shape/frames "3")))))))

(deftest default-max-frames
  (testing "standard: 5"
    (is (= 5 shape/default-max-frames))))

(deftest standard
  (testing "standard: 5 frames by default"
    (is (= [5 5] (map ::entry/max-frames ((shape/standard) errors)))))
  (testing "standard: :max-frames, or :all"
    (is (= [1 1] (map ::entry/max-frames ((shape/standard :max-frames 1) errors))))
    (is (= [nil nil] (map ::entry/max-frames ((shape/standard :max-frames :all) errors)))))
  (testing "edge: checked"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/standard: :max-frames must be a whole number"
                          (misusing (fn [] (shape/standard :max-frames "5")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/standard: unknown option :frames"
                          (misusing (fn [] (shape/standard :frames 5)))))))

(deftest default-error-fn
  (testing "standard: (standard)"
    (is (= [5 5] (map ::entry/max-frames (shape/default-error-fn errors))))))

(deftest kept-hidden
  (let [kept-hidden @#'shape/kept-hidden]
    (testing "standard: hidden strings hidden again, likely secrets redacted"
      (is (= "<redacted> token=<redacted>" (:message (kept-hidden #{"hunter2"} {:message "hunter2 token=abc"})))))
    (testing "edge: what the function returned is made an entry again"
      (is (= {:kind :reported :message "m"} (kept-hidden #{} "m"))))))

(defn- each-message
  "An error function setting each error's message to `message`."
  [message]
  (entries/each (fn [error] (assoc error :message message))))

(deftest shown
  (testing "standard: a bucket or a vector, as the error function shows it"
    (is (= [:misuse] (map :kind (:errors (shape/shown (shape/without :thrown) (bucket/grab nil :errors errors))))))
    (is (= [:misuse] (map :kind (shape/shown (shape/without :thrown) errors)))))
  (testing "standard: the standard error function by default"
    (is (= [5 5] (map ::entry/max-frames (shape/shown nil errors)))))
  (testing "edge: secret-looking text in a message is redacted, whatever the function returns"
    (is (= "token=<redacted>" (:message (first (shape/shown (constantly [{:message "token=abc"}]) errors))))))
  (testing "edge: strings the errors hid stay hidden, even put back by the function"
    (let [hiding (assoc (entry/make (ex-info "pw hunter22 failed" {}))
                        ::entry/scrub (secret/mark #{"hunter22"}))
          shown (shape/shown (each-message "leaked hunter22") [hiding])]
      (is (= "leaked <redacted>" (:message (first shown))))
      (is (not (str/includes? (entry/stacktrace (first shown)) "hunter22"))))))
