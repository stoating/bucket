(ns bucket.opts-test
  "Tests of bucket.opts, reading and checking keyword options, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket.opts :as opts]
            [clojure.test :refer [deftest is testing]]))

(deftest next-row
  (testing "standard: one row of the Levenshtein table"
    (is (= [1 0 1] (@#'opts/next-row (vec "ab") (vec "ab") [0 1 2] 0)) "a matches a")
    (is (= [1 1 2] (@#'opts/next-row (vec "xb") (vec "ab") [0 1 2] 0)) "x is substituted")))

(deftest distance
  (let [distance @#'opts/distance]
    (testing "standard: the number of edits between two strings"
      (is (= 0 (distance "name" "name")))
      (is (= 1 (distance "nme" "name")) "one insertion")
      (is (= 3 (distance "kitten" "sitting"))))
    (testing "edge: a swap is two edits"
      (is (= 2 (distance "nmae" "name"))))
    (testing "edge: an empty string is as far as the other's length"
      (is (= 4 (distance "" "name")))
      (is (= 4 (distance "name" ""))))))

(deftest likely-typo?
  (let [likely-typo? @#'opts/likely-typo?]
    (testing "standard: short names, up to 2 edits"
      (is (likely-typo? "nmae" 2))
      (is (not (likely-typo? "nmae" 3))))
    (testing "edge: long names, up to a third of the length"
      (is (likely-typo? "max-string-length" 5))
      (is (not (likely-typo? "max-string-length" 6))))))

(deftest suggestion
  (let [suggestion @#'opts/suggestion]
    (testing "standard: the closest allowed key"
      (is (= :name (suggestion :nmae #{:name :meta}))))
    (testing "edge: nothing when no key is close, or none is allowed"
      (is (nil? (suggestion :zzz #{:name})))
      (is (nil? (suggestion :x #{}))))
    (testing "edge: an unknown key that isn't a keyword is compared by its text"
      (is (= :name (suggestion "nmae" #{:name}))))))

(deftest hint
  (testing "standard: names the key and the suggestion"
    (is (= ":nmae -> did you mean :name?" (@#'opts/hint #{:name} :nmae))))
  (testing "edge: nil when nothing is close"
    (is (nil? (@#'opts/hint #{:name} :zzz)))))

(deftest join-keys
  (testing "standard: keys as written, comma-separated"
    (is (= ":a, :b" (@#'opts/join-keys [:a :b]))))
  (testing "edge: none"
    (is (= "" (@#'opts/join-keys [])))))

(deftest unknown-options-message
  (testing "standard: the unknown keys, hints, and the allowed keys sorted"
    (is (= "f: unknown option :nmae (:nmae -> did you mean :name?). Allowed: :meta, :name"
           (@#'opts/unknown-options-message "f" [:nmae] #{:name :meta}))))
  (testing "edge: several unknown keys: the plural, and one hint for each close one"
    (is (= "f: unknown options :nmae, :mtea (:nmae -> did you mean :name?; :mtea -> did you mean :meta?). Allowed: :meta, :name"
           (@#'opts/unknown-options-message "f" [:nmae :mtea] #{:name :meta})))))

(deftest check!
  (testing "standard: allowed options pass and are returned"
    (is (= {:name 1} (opts/check! "f" #{:name} {:name 1}))))
  (testing "standard: the message names the unknown keys, a suggestion and the allowed keys"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: unknown options :nmae, :zzz \(:nmae -> did you mean :name\?\)\. Allowed: :meta, :name$"
                          (opts/check! "f" #{:name :meta} {:nmae 1 :zzz 2}))))
  (testing "edge: no hint when nothing is close"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: unknown option :zzz\. Allowed: :name$"
                          (opts/check! "f" #{:name} {:zzz 1}))))
  (testing "edge: nil and empty options pass; allowed may be any collection"
    (is (nil? (opts/check! "f" [:a] nil)))
    (is (= {} (opts/check! "f" [:a] {}))))
  (testing "edge: a string key is unknown, with the keyword it looks like suggested"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown option \"a\" \(\"a\" -> did you mean :a\?\)"
                          (opts/check! "f" #{:a} {"a" 1}))))
  (testing "edge: the data names the function and the keys, not the values"
    (is (= {:fn "f" :unknown [:zzz] :allowed #{:name}}
           (ex-data (try (opts/check! "f" #{:name} {:zzz "secret"})
                         (catch clojure.lang.ExceptionInfo e e)))))))

(deftest type-name
  (testing "standard: the class name"
    (is (= "java.lang.Long" (opts/type-name 3))))
  (testing "edge: nil"
    (is (= "nil" (opts/type-name nil)))))

(deftest shown-value
  (testing "standard: keywords, numbers, nil and booleans as written"
    (is (= ":sorted" (opts/shown-value :sorted)))
    (is (= "3" (opts/shown-value 3)))
    (is (= "nil" (opts/shown-value nil)))
    (is (= "false" (opts/shown-value false)))
    (is (= "a-sym" (opts/shown-value 'a-sym))))
  (testing "edge: anything else by its class, since it could be a secret"
    (is (= "java.lang.String" (opts/shown-value "hunter2")))
    (is (= "clojure.lang.PersistentArrayMap" (opts/shown-value {:a 1})))))

(deftest shown-values
  (testing "standard: each value of a vector as shown-value shows it"
    (is (= "[:gte java.lang.String]" (opts/shown-values [:gte "yesterday"]))))
  (testing "edge: anything else as shown-value shows it"
    (is (= "java.lang.String" (opts/shown-values "x")))
    (is (= "3" (opts/shown-values 3)))))

(deftest check-fn!
  (testing "standard: a function or a var passes, and is returned"
    (is (= identity (opts/check-fn! "spill" :log-fn "the log entries" identity)))
    (is (= #'concat (opts/check-fn! "gather" :errors-fn "the error vectors" #'concat))))
  (testing "standard: anything else throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: :log-fn must be a function of the log entries, got 3"
                          (opts/check-fn! "spill" :log-fn "the log entries" 3))))
  (testing "edge: a keyword is refused, though callable"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :meta-fn must be a function of the metas, got :merge"
                          (opts/check-fn! "gather" :meta-fn "the metas" :merge))))
  (testing "edge: a string value is shown by its class, never as text"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got java.lang.String$"
                          (opts/check-fn! "check" :explain "the value" "why")))
    (is (= {:fn "check" :option :explain :value "why"}
           (ex-data (try (opts/check-fn! "check" :explain "the value" "why")
                         (catch clojure.lang.ExceptionInfo e e)))))))

(deftest check-booleans!
  (testing "standard: true, false and absent options pass"
    (is (nil? (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? true})))
    (is (nil? (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? false})))
    (is (nil? (opts/check-booleans! "gather" [:fail-fast?] {}))))
  (testing "standard: anything else throws, naming the option"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"gather: :fail-fast\? must be true or false, got :yes"
                          (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? :yes}))))
  (testing "edge: nil given is not absent"
    (is (thrown? clojure.lang.ExceptionInfo (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? nil}))))
  (testing "edge: options not listed aren't checked"
    (is (nil? (opts/check-booleans! "gather" [:fail-fast?] {:other 1}))))
  (testing "edge: the rejected value is not printed, nor kept in the ex-data (it may be a secret)"
    (try (opts/check-booleans! "gather" [:fail-fast?] {:fail-fast? "hunter2"})
         (is false "should throw")
         (catch clojure.lang.ExceptionInfo e
           (is (= "gather: :fail-fast? must be true or false, got java.lang.String" (ex-message e)))
           (is (= "java.lang.String" (:value (ex-data e))))))))

(deftest check-choice!
  (testing "standard: one of the choices passes and is returned"
    (is (= :edn (opts/check-choice! "spill" :format [:edn :json] :edn))))
  (testing "standard: anything else throws, listing the choices"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"spill: invalid :format :yaml\. Expected one of :edn, :json$"
                          (opts/check-choice! "spill" :format [:edn :json] :yaml))))
  (testing "standard: also-ok? accepts other forms, described in the message"
    (is (= inc (opts/check-choice! "spill" :format [:edn :json] inc fn? "a function")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Expected one of :edn, :json, or a function$"
                          (opts/check-choice! "spill" :format [:edn :json] 3 fn? "a function"))))
  (testing "edge: nil is a choice only when listed"
    (is (nil? (opts/check-choice! "f" :o [nil :a] nil)))
    (is (thrown? clojure.lang.ExceptionInfo (opts/check-choice! "f" :o [:a] nil))))
  (testing "edge: the rejected value is not printed, nor kept in the ex-data (it may be a secret)"
    (try (opts/check-choice! "spill" :format [:text :ecs] "hunter2")
         (is false "should throw")
         (catch clojure.lang.ExceptionInfo e
           (is (not (re-find #"hunter2" (ex-message e))))
           (is (re-find #"invalid :format java.lang.String" (ex-message e)))
           (is (= "java.lang.String" (:value (ex-data e))))))))

(deftest lone-map?
  (testing "standard: a single map"
    (is (true? (opts/lone-map? [{:b 2}]))))
  (testing "edge: pairs, a lone keyword, nothing"
    (is (false? (opts/lone-map? [:a 1 {:b 2}])))
    (is (false? (opts/lone-map? [:a])))
    (is (false? (opts/lone-map? nil)))))

(deftest shown-arg
  (let [shown-arg @#'opts/shown-arg]
    (testing "standard: keywords as written"
      (is (= ":meta" (shown-arg :meta))))
    (testing "edge: any other value hidden"
      (is (= "<value>" (shown-arg "hunter2")))
      (is (= "<value>" (shown-arg {:a 1})))
      (is (= "<value>" (shown-arg nil))))))

(deftest unpaired-options-message
  (let [message @#'opts/unpaired-options-message]
    (testing "standard: counts the arguments, shows keys, hides values"
      (is (= "f: options must come in key/value pairs, got 1 argument: :meta. Is a key or a value missing?"
             (message "f" [:meta] nil))))
    (testing "edge: the plural, and a hint appended"
      (is (= "f: options must come in key/value pairs, got 3 arguments: :a <value> :b. Is a key or a value missing? Try this."
             (message "f" [:a 1 :b] "Try this."))))))

(deftest keyword-args
  (testing "standard: pairs and a lone map become one map"
    (is (= {:a 1 :b 2} (opts/keyword-args "f" [:a 1 :b 2])))
    (is (= {:b 2} (opts/keyword-args "f" [{:b 2}]))))
  (testing "standard: none is an empty map"
    (is (= {} (opts/keyword-args "f" [])))
    (is (= {} (opts/keyword-args "f" nil))))
  (testing "standard: unpaired arguments throw a clear error that hides values"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"^f: options must come in key/value pairs, got 3 arguments: :out <value> :name\. Is a key or a value missing\?$"
                          (opts/keyword-args "f" [:out "secret" :name]))))
  (testing "edge: pairs followed by a map are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got 3 arguments: :a <value> <value>"
                          (opts/keyword-args "f" [:a 1 {:b 2}]))))
  (testing "edge: a lone nil is not a map"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got 1 argument: <value>"
                          (opts/keyword-args "f" [nil]))))
  (testing "edge: a key given twice: the last wins, as with Clojure's own keyword arguments"
    (is (= {:a 2} (opts/keyword-args "f" [:a 1 :a 2]))))
  (testing "edge: the hint is appended"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Is a key or a value missing\? See the docs\.$"
                          (opts/keyword-args "f" [:a] "See the docs.")))))
