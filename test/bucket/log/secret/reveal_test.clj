(ns bucket.log.secret.reveal-test
  "Tests of bucket.log.secret.reveal, replacing marked values with what they
   hold, one deftest per function: the standard calls first, then the edge
   cases."
  (:require [bucket.log.secret :as secret]
            [bucket.log.secret.marked :as marked]
            [bucket.log.secret.reveal :as reveal]
            [clojure.test :refer [deftest is testing]]))

(deftest lazy-seq-value?
  (let [lazy-seq-value? @#'reveal/lazy-seq-value?]
    (testing "standard: a lazy seq, realized or not"
      (is (true? (lazy-seq-value? (map inc [1])))))
    (testing "edge: a list or a vector is not"
      (is (false? (lazy-seq-value? '(1))))
      (is (false? (lazy-seq-value? [1]))))))

(deftest realized-coll?
  (let [realized-coll? @#'reveal/realized-coll?]
    (testing "standard: maps, vectors, sets, lists"
      (is (true? (realized-coll? {:a 1})))
      (is (true? (realized-coll? '(1)))))
    (testing "edge: a lazy seq, a string"
      (is (false? (realized-coll? (map inc [1]))))
      (is (false? (realized-coll? "s"))))))

(deftest strings-in
  (testing "standard: every string, at any depth, in keys and values"
    (is (= #{"k" "v" "w"} (set (reveal/strings-in {"k" ["v" #{"w"}]})))))
  (testing "standard: inside a Secret too"
    (is (= ["hunter2"] (reveal/strings-in (secret/mark "hunter2")))))
  (testing "edge: lazy seqs are not entered; no strings is nil or empty"
    (is (empty? (reveal/strings-in (map str [1]))))
    (is (empty? (reveal/strings-in 42)))))

(deftest update-changed-entries
  (let [update-changed-entries @#'reveal/update-changed-entries
        v [1 2 3]]
    (testing "standard: only the entries f changed are replaced"
      (is (= [1 20 3] (update-changed-entries v (fn [x] (if (= x 2) 20 x)))))
      (is (= {:a 10 :b 2} (update-changed-entries {:a 1 :b 2} (fn [x] (if (= x 1) 10 x))))))
    (testing "edge: nothing changed: the very same collection"
      (is (identical? v (update-changed-entries v identity))))))

(deftest rebuild-if-changed
  (let [rebuild-if-changed @#'reveal/rebuild-if-changed
        xs (with-meta '(1 2) {:m 1})
        as-list (fn [items] (apply list items))]
    (testing "standard: rebuilt from the changed items, keeping metadata"
      (let [ys (rebuild-if-changed xs [1 3] as-list)]
        (is (= '(1 3) ys))
        (is (= {:m 1} (meta ys)))))
    (testing "edge: nothing changed: the very same collection"
      (is (identical? xs (rebuild-if-changed xs (vec xs) as-list))))))

(deftest reveal-walk
  (testing "standard: each Secret replaced by its value, collected"
    (let [found (volatile! [])]
      (is (= {:pw "hunter2" :xs ["s"]} (reveal/reveal-walk {:pw (secret/mark "hunter2") :xs [(secret/mark "s")]} found)))
      (is (= #{"hunter2" "s"} (set @found)))))
  (testing "edge: a Secret holding a Secret is revealed one level"
    (let [found (volatile! [])
          inner (secret/mark "x")]
      (is (= inner (reveal/reveal-walk (marked/->Secret inner) found)))))
  (testing "edge: lazy seqs are returned as they are"
    (let [xs (map identity [(secret/mark "s")])]
      (is (identical? xs (reveal/reveal-walk xs (volatile! [])))))))
