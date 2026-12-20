(ns types-sync-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [types-sync :as sync]))

(def ^:private types-source
  "(ns bucket.types)

(def Meta
  \"A bucket's metadata.\"
  :map)

(def Strategy
  \"How metas combine.\"
  [:or
   [:enum :merge]
   [:=> [:cat Meta] Meta]])

(def Options
  \"The options.\"
  [:map
   [:meta {:optional true} Strategy]
   [:check {:optional true} [:fn {:error/message \"no\"} ifn?]]])

(defn bucket-of
  \"A bucket of `value`.\"
  {:malli/schema [:=> [:cat :any] [:vector :any]]}
  [value]
  [:map [:meta Meta] [:value value]])
")

(def ^:private types (sync/types-of types-source))

(deftest dedent
  (is (= "[:map\n [:a 1]]" (sync/dedent "[:map\n    [:a 1]]" 4))))

(deftest types-of
  (is (= {:text "[:or\n [:enum :merge]\n [:=> [:cat Meta] Meta]]" :uses '[Meta]} (types 'Strategy)))
  (is (= '#{Meta Strategy Options} (set (keys types))) "functions are not types"))

(deftest where
  (is (= '[Strategy Meta] (sync/where 'Options types)) "breadth first, each once, all the way down")
  (is (= [] (sync/where 'Meta types))))

(deftest docstring-source
  (let [block (sync/type-block 'Strategy types)]
    (testing "the block follows the text, indented"
      (is (= (str "\"How metas combine.\n\n   Type:\n   ```clojure\n   [:or\n    [:enum :merge]\n    [:=> [:cat Meta] Meta]]\n\n"
                  "   ;; Meta\n   :map\n   ```\"")
             (sync/docstring-source "\"How metas combine.\"" block))))
    (testing "an old block is replaced, the text above kept"
      (is (= (sync/docstring-source "\"How metas combine.\"" block)
             (sync/docstring-source (sync/docstring-source "\"How metas combine.\"" "Type:\nold") block))))))

(deftest sync-text
  (let [synced (sync/sync-text types-source)]
    (is (str/includes? synced "\"The options.\n\n   Type:\n   ```clojure\n   [:map\n    [:meta {:optional true} Strategy]\n"))
    (is (str/includes? synced "{:error/message \\\"no\\\"}") "quotes in a schema are escaped")
    (is (str/includes? synced "   ;; Strategy\n") "used types follow")
    (is (str/includes? synced "\"A bucket of `value`.\"\n") "functions are left alone")
    (is (= synced (sync/sync-text synced)) "running it again changes nothing")))

(deftest ifn-types
  (is (= {:args [:ifn {:op :keys :req {:fn :string}}] :ret :ifn}
         (sync/ifn-types {:args [:fn {:op :keys :req {:fn :string}}] :ret :fn}))
      "function types become :ifn; an entry's :fn key stays"))

(deftest kondo-arity
  (is (= {:args [:ifn {:op :rest :spec :any}] :min-arity 1}
         (sync/kondo-arity :varargs {:args [:ifn :any] :min-arity 1}))
      "a varargs arity takes any arguments after its fixed ones")
  (is (= {:args [:map :ifn]} (sync/kondo-arity 2 {:args [:map :ifn]}))))

(deftest kondo-args
  (is (= [:ifn {:op :rest :spec :any}] (sync/kondo-args [:ifn {:op :rest :spec [:any]} :map])))
  (is (= [:map :ifn] (sync/kondo-args [:map :ifn]))))
