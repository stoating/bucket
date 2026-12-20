(ns bucket.opts-test
  (:require [clojure.test :refer [deftest is testing]]
            [bucket.opts :as opts]))

(deftest distance
  (let [distance @#'opts/distance]
    (is (= 0 (distance "name" "name")))
    (is (= 1 (distance "nme" "name")) "one insertion")
    (is (= 2 (distance "nmae" "name")) "a swap is two edits")
    (is (= 3 (distance "kitten" "sitting")))
    (is (= 4 (distance "" "name")))))

(deftest likely-typo?
  (let [likely-typo? @#'opts/likely-typo?]
    (is (likely-typo? "nmae" 2) "short names: up to 2 edits")
    (is (not (likely-typo? "nmae" 3)))
    (is (likely-typo? "max-string-length" 5) "long names: a third of the length")))

(deftest check!
  (testing "the message names the unknown keys, a suggestion and the allowed keys"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: unknown options :nmae, :zzz \(:nmae -> did you mean :name\?\)\. Allowed: :meta, :name$"
                          (opts/check! "f" #{:name :meta} {:nmae 1 :zzz 2}))))
  (testing "no hint when nothing is close"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: unknown option :zzz\. Allowed: :name$"
                          (opts/check! "f" #{:name} {:zzz 1}))))
  (is (= {:name 1} (opts/check! "f" #{:name} {:name 1}))))

(deftest lone-map?
  (let [lone-map? opts/lone-map?]
    (is (lone-map? [{:b 2}]))
    (is (not (lone-map? [:a 1 {:b 2}])))
    (is (not (lone-map? [:a])))))

(deftest shown-arg
  (let [shown-arg @#'bucket.opts/shown-arg]
    (is (= ":meta" (shown-arg :meta)))
    (is (= "<value>" (shown-arg "hunter2")))
    (is (= "<value>" (shown-arg {:a 1})))))

(deftest unpaired-options-message
  (let [message @#'bucket.opts/unpaired-options-message]
    (is (= "f: options must come in key/value pairs, got 1 argument: :meta. Is a key or a value missing?"
           (message "f" [:meta] nil)))
    (is (= "f: options must come in key/value pairs, got 3 arguments: :a <value> :b. Is a key or a value missing? Try this."
           (message "f" [:a 1 :b] "Try this.")))))

(deftest keyword-args
  (testing "pairs and a lone map become one map"
    (is (= {} (opts/keyword-args "f" [])))
    (is (= {:a 1 :b 2} (opts/keyword-args "f" [:a 1 :b 2])))
    (is (= {:b 2} (opts/keyword-args "f" [{:b 2}]))))
  (testing "pairs followed by a map are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got 3 arguments: :a <value> <value>"
                          (opts/keyword-args "f" [:a 1 {:b 2}]))))
  (testing "unpaired arguments throw a clear error that hides values"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: options must come in key/value pairs, got 3 arguments: :out <value> :name\. Is a key or a value missing\?$"
                          (opts/keyword-args "f" [:out "secret" :name])))))

(deftest type-name
  (is (= "nil" (opts/type-name nil)))
  (is (= "java.lang.Long" (opts/type-name 3))))

(deftest shown-value
  (is (= ":sorted" (opts/shown-value :sorted)))
  (is (= "3" (opts/shown-value 3)))
  (is (= "nil" (opts/shown-value nil)))
  (is (= "java.lang.String" (opts/shown-value "hunter2")) "a string could be a secret")
  (is (= "clojure.lang.PersistentArrayMap" (opts/shown-value {:a 1}))))

(deftest check-fn!
  (testing "a function or a var passes, and is returned"
    (is (= identity (opts/check-fn! "spill" :log-fn "the log entries" identity)))
    (is (= #'concat (opts/check-fn! "gather" :errors-fn "the error vectors" #'concat))))
  (testing "anything else throws, a keyword too"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :log-fn must be a function of the log entries, got 3"
                          (opts/check-fn! "spill" :log-fn "the log entries" 3)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :meta-fn must be a function of the metas, got :merge"
                          (opts/check-fn! "gather" :meta-fn "the metas" :merge)))
    (is (= {:fn "check" :option :explain :value "why"}
           (ex-data (try (opts/check-fn! "check" :explain "the value" "why")
                         (catch clojure.lang.ExceptionInfo e e)))))))

(deftest check-booleans!
  (testing "true, false and absent options pass"
    (is (nil? (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? true})))
    (is (nil? (opts/check-booleans! "gather" [:fail-fast?] {}))))
  (testing "anything else throws, naming the option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :fail-fast\? must be true or false, got :yes"
                          (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? :yes})))))

