(ns bucket.log.limit.cut-test
  "Tests of bucket.log.limit.cut, cutting one value down kind by kind, one
   deftest per function: the standard calls first, then the edge cases."
  (:require [bucket.log.limit :as limit]
            [bucket.log.limit.cut :as cut]
            [bucket.log.secret :as secret]
            [clojure.test :refer [deftest is testing]]))

(defrecord Pair [a b])

(def ^:private lim {:max-items 3 :max-depth 2 :max-string 5})

(defn- counting
  "A lazy seq of `xs` counting into `calls` each item it realizes."
  [calls xs]
  (map (fn [x] (swap! calls inc) x) xs))

(deftest own-limits
  (testing "standard: limits attached to the value are layered on"
    (is (= {:max-items 1 :max-depth 2} (cut/own-limits limit/layer (limit/with-limits [1] {:max-items 1}) {:max-items 3 :max-depth 2}))))
  (testing "edge: a value with none, or one that takes no metadata, keeps the limits given"
    (is (= lim (cut/own-limits limit/layer [1] lim)))
    (is (= lim (cut/own-limits limit/layer "text" lim)))))

(deftest cap-chars
  (testing "standard: cut, saying how many more there were"
    (is (= "abc...+3 chars" (cut/cap-chars "abcdef" 3))))
  (testing "edge: within the cap, exactly at it, or no cap"
    (is (= "abc" (cut/cap-chars "abc" 5)))
    (is (= "abc" (cut/cap-chars "abc" 3)))
    (is (= "abcdef" (cut/cap-chars "abcdef" nil))))
  (testing "edge: counts characters, not UTF-16 units: an emoji is never cut in half"
    (is (= "\uD83D\uDE00...+2 chars" (cut/cap-chars "\uD83D\uDE00\uD83D\uDE00\uD83D\uDE00" 1)))
    (is (= "\uD83D\uDE00\uD83D\uDE00" (cut/cap-chars "\uD83D\uDE00\uD83D\uDE00" 2)))))

(deftest cap-lines
  (testing "standard: the first lines, then a ...+N lines line"
    (is (= ["a" "b" "...+2 lines"] (cut/cap-lines ["a" "b" "c" "d"] 2))))
  (testing "edge: exactly at the cap, or no cap"
    (is (= ["a" "b"] (cut/cap-lines ["a" "b"] 2)))
    (is (= ["a" "b"] (cut/cap-lines ["a" "b"] nil)))))

(deftest depth-marker
  (testing "standard: printed as #"
    (is (= "#" (pr-str cut/depth-marker)))))

(deftest marker
  (let [marker @#'cut/marker]
    (testing "standard: how many more, for a counted collection"
      (is (= '...+7 (marker (vec (range 10)) 3))))
    (testing "edge: ... when the size is unknown"
      (is (= '... (marker (range) 3))))))

(deftest shown
  (let [shown @#'cut/shown]
    (testing "standard: the items to show and the marker"
      (is (= [[0 1 2] '...+7] (update (shown (vec (range 10)) 3) 0 vec))))
    (testing "edge: everything fits: no marker"
      (is (= [[0 1] nil] (update (shown [0 1] 3) 0 vec))))
    (testing "edge: no limit shows everything"
      (is (= [[0 1] nil] (update (shown [0 1] nil) 0 vec))))
    (testing "edge: an infinite seq is only read one past the limit"
      (is (= [[0 1] '...] (update (shown (range) 2) 0 vec))))))

(deftest pending?
  (let [pending? @#'cut/pending?]
    (testing "standard: a lazy seq not realized yet"
      (is (true? (pending? (map inc [1])))))
    (testing "edge: realized, or not lazy at all"
      (let [xs (map inc [1])]
        (is (= 2 (first xs)))
        (is (false? (pending? xs))))
      (is (false? (pending? [1]))))))

(deftest shown-realized
  (let [shown-realized @#'cut/shown-realized]
    (testing "standard: the realized part, then <unrealized>"
      (let [ys (iterate inc 0)]
        (is (= 1 (second ys)) "realizes the first two items")
        (is (= "[[0 1] <unrealized>]" (pr-str (shown-realized ys 5))))))
    (testing "edge: nil when none of it is realized"
      (is (nil? (shown-realized (map inc [1 2]) 5))))
    (testing "edge: cut at the limit like `shown`"
      (is (= [[0 1] '...+3] (shown-realized (doall (range 5)) 2))))))

(deftest realize-all
  (testing "standard: realizes lazy seqs at any depth and returns the value"
    (let [calls (atom 0)
          x {:a [(counting calls [1 2])]}]
      (is (identical? x (cut/realize-all x)))
      (is (= 2 @calls))))
  (testing "edge: reference types are never forced"
    (let [d (delay (throw (Exception. "forced!")))]
      (is (= 2 (count (cut/realize-all [d (promise)]))))
      (is (not (realized? d))))))

(deftest collection?
  (testing "standard: collections and seqs"
    (is (true? (cut/collection? [1])))
    (is (true? (cut/collection? (map inc [1])))))
  (testing "edge: strings and scalars are not"
    (is (false? (cut/collection? "abc")))
    (is (false? (cut/collection? 1)))))

(deftest too-deep?
  (testing "standard: at or past :max-depth"
    (is (true? (cut/too-deep? 2 {:max-depth 2})))
    (is (false? (cut/too-deep? 1 {:max-depth 2}))))
  (testing "edge: no :max-depth is never too deep"
    (is (not (cut/too-deep? 100 {:max-depth nil})))))

(deftest keep-unrealized?
  (testing "standard: a seq with :realize :never, or none given"
    (is (true? (cut/keep-unrealized? (map inc [1]) {:realize :never})))
    (is (true? (cut/keep-unrealized? (map inc [1]) {}))))
  (testing "edge: other :realize choices, or not a seq"
    (is (false? (cut/keep-unrealized? (map inc [1]) {:realize :shown})))
    (is (false? (cut/keep-unrealized? [1] {:realize :never})))))

(deftest with-marker
  (testing "standard: the marker appended"
    (is (= [1 '...+2] (@#'cut/with-marker [1] '...+2))))
  (testing "edge: no marker, nothing appended"
    (is (= [1] (@#'cut/with-marker [1] nil)))))

(deftest map-marker-entry
  (testing "standard: ...+3 as the entry ... +3"
    (is (= ['... (symbol "+3")] (@#'cut/map-marker-entry '...+3)))))

(deftest limit-string
  (testing "standard: cut to :max-string characters"
    (is (= "abcde...+3 chars" (cut/limit-string "abcdefgh" lim))))
  (testing "edge: within the limit, or no limit"
    (is (= "abc" (cut/limit-string "abc" lim)))
    (is (= "abcdefgh" (cut/limit-string "abcdefgh" {}))))
  (testing "edge: revealed secrets are hidden before cutting, so no prefix of one survives"
    (secret/with-revealed ["hunter2-long"]
      (fn []
        (is (= "pw=<r...+8 chars" (cut/limit-string "pw=hunter2-long" lim)))
        (is (= secret/redacted (cut/limit-string "hunter2-long" lim)) "the whole secret becomes the placeholder, uncut")))))

(deftest limit-record
  (testing "standard: every field kept, each value cut"
    (let [r (cut/limit-record (->Pair "abcdefgh" 1) (fn [v] (if (string? v) (cut/limit-string v lim) v)))]
      (is (instance? Pair r))
      (is (= ["abcde...+3 chars" 1] [(:a r) (:b r)])))))

(deftest limit-map
  (testing "standard: cut to :max-items entries, the marker as a last entry, in order"
    (is (= "{:a 1, :b 2, :c 3, ... +2}"
           (pr-str (cut/limit-map (array-map :a 1 :b 2 :c 3 :d 4 :e 5) identity lim)))))
  (testing "standard: keys and values cut by sub"
    (is (= {"k" 2} (cut/limit-map {"k" 1} (fn [x] (if (number? x) (inc x) x)) lim))))
  (testing "edge: within the limit: no marker"
    (is (= {:a 1} (cut/limit-map {:a 1} identity lim)))))

(deftest limit-set
  (testing "standard: cut to :max-items elements, with the marker"
    (let [s (cut/limit-set (set (range 10)) identity lim)]
      (is (contains? s '...+7))
      (is (= 3 (count (disj s '...+7))))))
  (testing "edge: within the limit: no marker"
    (is (= #{1 2} (cut/limit-set #{1 2} identity lim)))))

(deftest limit-vector
  (testing "standard: cut to :max-items elements, with the marker"
    (is (= [0 1 2 '...+7] (cut/limit-vector (vec (range 10)) identity lim))))
  (testing "edge: each element cut by sub"
    (is (= [1 2] (cut/limit-vector [0 1] inc lim)))))

(deftest limit-seq
  (testing "standard: realized as far as :max-items needs"
    (let [calls (atom 0)]
      (is (= '(0 1 2 ...) (cut/limit-seq (counting calls (range)) identity lim)))
      (is (<= 4 @calls 32))))
  (testing "edge: a list keeps its count in the marker"
    (is (= '(0 1 2 ...+2) (cut/limit-seq '(0 1 2 3 4) identity lim)))))

(deftest limit-realized-part
  (testing "standard: as far as it is realized, nothing more"
    (let [calls (atom 0)
          xs (counting calls [1 2 3])]
      (is (= "<lazy, unrealized>" (pr-str (cut/limit-realized-part xs identity lim))))
      (is (= 0 @calls))))
  (testing "edge: a fully realized seq, cut at :max-items"
    (is (= '(0 1 2 ...+7) (cut/limit-realized-part (doall (range 10)) identity lim)))))

(deftest limit-tagged
  (testing "standard: the form cut, the tag kept"
    (is (= "#atom [0 1 ...+8]"
           (pr-str (cut/limit-tagged (tagged-literal 'atom (vec (range 10))) (fn [form] (limit/limit form {:max-items 2}))))))))
