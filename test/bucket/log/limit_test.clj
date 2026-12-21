(ns bucket.log.limit-test
  "Tests of bucket.log.limit, the size limits of logged values, one deftest
   per function: the standard calls first (including how wrap and printing
   use them), then the edge cases. How each kind of value is cut is tested
   in limit/cut_test."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.limit :as limit]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [schema-check :refer [misusing]]))

(defrecord Pair [a b])

(def ^:private lim {:max-items 3 :max-depth 2 :max-string 5})

(defn- line
  "The printed line of `resp`'s logs that starts with `prefix`, as `log-fn`
   (default bucket.log/standard) prints them."
  ([resp prefix] (line resp prefix (log/standard)))
  ([resp prefix log-fn]
   (some (fn [x] (when (str/starts-with? (:value x) prefix) (:value x))) (log-fn (:logs resp)))))

(deftest default-limits
  (testing "standard: what *limits* starts with"
    (is (= {:max-items 25 :max-depth 6 :max-string 200 :max-lines 40 :max-chars 4000 :realize :never}
           limit/default-limits))
    (is (= limit/default-limits limit/*limits*))
    (is (= (set (keys limit/default-limits)) limit/limit-keys))
    (is (= (disj limit/limit-keys :realize) limit/size-keys))))

(deftest check!
  (testing "standard: a map of limits, or false, passes and is returned"
    (is (= {:max-items 3 :realize :shown} (limit/check! "f" :limits {:max-items 3 :realize :shown})))
    (is (false? (limit/check! "f" :limits false))))
  (testing "standard: nil turns one limit off"
    (is (= {:max-items nil} (limit/check! "f" :limits {:max-items nil}))))
  (testing "standard: in use, the log functions check their limits when made"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"log/standard :limits: unknown option :max-item"
                          (log/standard :limits {:max-item 3})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a positive integer or nil"
                          (log/standard :limits {:args {:max-items 0}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a map of limits or false"
                          (misusing (fn [] (log/limited :return true))))))
  (testing "edge: an unknown key suggests the right one"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f :limits: unknown option :max-item \(:max-item -> did you mean :max-items\?\)"
                          (limit/check! "f" :limits {:max-item 3}))))
  (testing "edge: zero, negative or text limits throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :limits :max-items must be a positive integer or nil, got 0"
                          (limit/check! "f" :limits {:max-items 0})))
    (is (thrown? clojure.lang.ExceptionInfo (limit/check! "f" :limits {:max-depth "2"}))))
  (testing "edge: an unknown :realize"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f :limits: invalid :realize :some"
                          (limit/check! "f" :limits {:realize :some}))))
  (testing "edge: true, nil and other values are neither a map nor false"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :limits must be a map of limits or false, got true"
                          (limit/check! "f" :limits true)))
    (is (thrown? clojure.lang.ExceptionInfo (limit/check! "f" :limits nil))))
  (testing "edge: a rejected value is shown by its type, not printed"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a map of limits or false, got java.lang.String"
                          (misusing (fn [] (limit/check! "spill" :limits "hunter2")))))))

(deftest per-kind?
  (testing "standard: limits keyed by the kinds given"
    (is (true? (limit/per-kind? [:args :return] {:args {:max-items 2}}))))
  (testing "edge: limits for every kind, empty, false, or another kind"
    (is (false? (limit/per-kind? [:args :return] {:max-items 2})))
    (is (false? (limit/per-kind? [:args :return] {})))
    (is (false? (limit/per-kind? [:args :return] false)))
    (is (false? (limit/per-kind? [:args] {:output {:max-items 2}})))))

(deftest check-per-kind!
  (testing "standard: limits per kind, or for all, pass"
    (is (nil? (limit/check-per-kind! "f" [:args] {:limits {:args {:max-items 1}}})))
    (is (nil? (limit/check-per-kind! "f" [:args] {:limits {:max-items 1}}))))
  (testing "edge: no :limits, nothing to check"
    (is (nil? (limit/check-per-kind! "f" [:args] {}))))
  (testing "edge: a kind's limits are checked as limits"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :args must be a map of limits or false"
                          (limit/check-per-kind! "f" [:args] {:limits {:args 3}})))))

(deftest for-kind
  (testing "standard: limits for every kind are the same for each"
    (is (= {:max-items 1} (limit/for-kind [:args :return] {:max-items 1} :args))))
  (testing "standard: per kind, the kind's own"
    (is (= {:max-items 1} (limit/for-kind [:args :return] {:return {:max-items 1}} :return))))
  (testing "edge: a kind not given has none"
    (is (nil? (limit/for-kind [:args :return] {:return {:max-items 1}} :args)))))

(deftest layer
  (testing "standard: a map overrides the keys it gives"
    (is (= {:max-items 1 :max-depth 2} (limit/layer {:max-items 3 :max-depth 2} {:max-items 1}))))
  (testing "edge: nil changes nothing"
    (is (= lim (limit/layer lim nil))))
  (testing "edge: false turns every size limit off but keeps :realize"
    (is (= {:max-items nil :max-depth nil :max-string nil :max-lines nil :max-chars nil :realize :shown}
           (limit/layer {:max-items 3 :realize :shown} false)))
    (is (= :never (:realize (limit/layer {:max-items 3} false))))))

(deftest resolve-limits
  (testing "standard: *limits* with each override layered on, in order"
    (is (= 1 (:max-items (limit/resolve-limits {:max-items 5} {:max-items 1}))))
    (is (= 6 (:max-depth (limit/resolve-limits {:max-items 5})))))
  (testing "standard: *limits* as bound"
    (binding [limit/*limits* (assoc limit/default-limits :max-items 2)]
      (is (= 2 (:max-items (limit/resolve-limits))))))
  (testing "edge: nil overrides are skipped"
    (is (= limit/default-limits (limit/resolve-limits nil nil)))))

(deftest with-limits
  (testing "standard: limits attached to a value apply to it and everything inside"
    (is (= [0 1 2 3 4 '...+5] (limit/limit (limit/with-limits (vec (range 10)) {:max-items 5}) lim)))
    (is (= [[[0 '...+9]]] (limit/limit [(limit/with-limits [(vec (range 10))] {:max-items 1 :max-depth nil})] lim))))
  (testing "standard: in use, a wrapped call's argument printed with its own limits"
    (is (= "args: [[0 ...+29]]" (line (wrap/wrap identity (limit/with-limits (vec (range 30)) {:max-items 1})) "args:"))))
  (testing "edge: the value itself is unchanged"
    (is (= [1 2] (limit/with-limits [1 2] {:max-items 1})))))

(deftest unlimited
  (testing "standard: logged in full, however large"
    (is (= [(vec (range 10)) [0 1 2 '...+7]]
           (limit/limit [(limit/unlimited (vec (range 10))) (vec (range 10))] lim))))
  (testing "standard: in use with wrap"
    (is (not (str/includes? (line (wrap/wrap identity (limit/unlimited (vec (range 30)))) "args:") "...")))))

(deftest limit
  (testing "standard: collections keep their kind and show how much was cut"
    (is (= [0 1 2 '...+7] (limit/limit (vec (range 10)) lim)))
    (is (= '(0 1 2 ...+7) (limit/limit (range 10) lim)))
    (is (= "{:a 1, :b 2, :c 3, ... +2}" (pr-str (limit/limit (array-map :a 1 :b 2 :c 3 :d 4 :e 5) lim))))
    (is (= 4 (count (limit/limit (set (range 10)) lim)))))
  (testing "standard: depth and strings"
    (is (= "[[1 #]]" (pr-str (limit/limit [[1 [2 [3]]]] lim))))
    (is (= "abcde...+3 chars" (limit/limit "abcdefgh" lim))))
  (testing "standard: children are limited one level deeper"
    (is (= {:k [0 1 2 '...+7]} (limit/limit {:k (vec (range 10))} lim)))
    (is (= #{"abcde...+3 chars"} (limit/limit #{"abcdefgh"} lim))))
  (testing "standard: in use, wrap's printed lines are cut; the value and what is recorded are not"
    (let [resp (wrap/wrap identity (vec (range 100)))]
      (is (str/ends-with? (str/replace (line resp "args:") #"\s+" " ") "22 23 24 ...+75]]"))
      (is (str/includes? (line resp "returning:") "...+75"))
      (is (= (vec (range 100)) (:value resp)))
      (is (= 100 (count (first (:value (second (:logs resp)))))))))
  (testing "standard: in use, the log function's limits, per line or for both"
    (let [resp (wrap/wrap identity (vec (range 30)))
          per-line (log/standard :limits {:args {:max-items 2} :return false})]
      (is (= "args: [[0 1 ...+28]]" (line resp "args:" per-line)))
      (is (not (str/includes? (line resp "returning:" per-line) "...")))
      (is (= "args: [[0 1 2 ...+27]]" (line resp "args:" (log/standard :limits {:max-items 3}))))))
  (testing "standard: in use, *limits* bound around the printing"
    (binding [limit/*limits* (assoc limit/default-limits :max-items 1)]
      (is (= "args: [[0 ...+9]]" (line (wrap/wrap identity (vec (range 10))) "args:")))))
  (testing "edge: records keep their type; their fields are limited"
    (let [r (limit/limit (->Pair "abcdefgh" (vec (range 10))) lim)]
      (is (instance? Pair r))
      (is (= ["abcde...+3 chars" [0 1 2 '...+7]] [(:a r) (:b r)]))))
  (testing "edge: values that aren't strings or collections pass through"
    (is (= 42 (limit/limit 42 lim)))
    (is (= :k (limit/limit :k lim)))
    (is (nil? (limit/limit nil lim))))
  (testing "edge: collections within the limit get no marker"
    (is (= [1 2 3] (limit/limit [1 2 3] lim)))
    (is (= '(1 2) (limit/limit '(1 2) lim))))
  (testing "edge: nil turns one limit off; no limits at all leaves the value alone"
    (is (= (vec (range 10)) (limit/limit (vec (range 10)) (assoc lim :max-items nil))))
    (is (= "abcdefgh" (limit/limit "abcdefgh" nil))))
  (testing "edge: a tagged value is cut like what it tags, at the same depth"
    (is (= "#atom [0 1 ...+8]" (pr-str (limit/limit (tagged-literal 'atom (vec (range 10))) {:max-items 2}))))
    (is (= "[#atom #]" (pr-str (limit/limit [(tagged-literal 'atom [1])] {:max-depth 1})))))
  (testing "edge: :never (the default) realizes nothing, at any depth"
    (let [calls (atom 0)
          xs (map (fn [x] (swap! calls inc) x) [1 2 3])]
      (is (= "<lazy, unrealized>" (pr-str (limit/limit xs limit/default-limits))))
      (is (= "[<lazy, unrealized>]" (pr-str (limit/limit [xs] limit/default-limits))))
      (is (= 0 @calls))))
  (testing "edge: the part that already exists is shown"
    (let [xs (map inc (range 100))]
      (is (= 1 (first xs)) "realizes one chunk of 32")
      (is (= (concat (range 1 26) ['...]) (limit/limit xs limit/default-limits))))
    (let [ys (iterate inc 0)]
      (is (= 1 (second ys)) "realizes the first two items")
      (is (= "(0 1 <unrealized>)" (pr-str (limit/limit ys limit/default-limits))))))
  (testing "edge: :shown realizes as much as is shown, also of an infinite seq"
    (let [calls (atom 0)
          xs (map (fn [x] (swap! calls inc) x) (vec (range 100)))]
      (is (= (concat (range 25) ['...]) (limit/limit xs (assoc limit/default-limits :realize :shown))))
      (is (<= 26 @calls 32) "only the chunks needed"))
    (is (= '(0 1 2 ...) (limit/limit (range) (assoc lim :realize :shown)))))
  (testing "edge: an infinite value passed to a wrapped call doesn't hang"
    (let [resp (wrap/wrap identity (range))]
      (is (= "args: [(0 <unrealized>)]" (line resp "args:")))
      (is (= "returning: (0 <unrealized>)" (line resp "returning:")))))
  (testing "edge: reference types are never forced"
    (let [d (delay (throw (Exception. "forced!")))]
      (is (string? (pr-str (limit/limit [d (promise)] (assoc limit/default-limits :realize :all)))))
      (is (not (realized? d)))))
  (testing "edge: revealed secrets are hidden before a string is cut"
    (secret/with-revealed ["hunter2-long"]
      (fn []
        (is (= "pw=<r...+8 chars" (limit/limit "pw=hunter2-long" lim))))))
  (testing "edge: secrets are still redacted in the cut lines"
    (is (= "args: [{:user \"ann\", :pw <redacted>, :id <redacted>}]"
           (line (wrap/wrap identity {:user "ann" :pw "hunter2" :id (secret/mark "t")}) "args:")))))

(deftest entry-limits
  (let [entry-limits @#'limit/entry-limits]
    (testing "standard: the value's own limits over the entry's"
      (is (= {:max-lines nil :max-chars 9} (entry-limits (limit/with-limits [1] {:max-lines nil}) {:max-lines 2 :max-chars 9}))))
    (testing "edge: a value with none"
      (is (= {:max-lines 2} (entry-limits [1] {:max-lines 2}))))
    (testing "edge: no limits stay none"
      (is (nil? (entry-limits (limit/unlimited [1]) nil))))))

(deftest render
  (testing "standard: lines and characters capped"
    (is (= "a\nb\n...+2 lines" (limit/render "a\nb\nc\nd" {:max-lines 2} identity str)))
    (is (= "abc...+3 chars" (limit/render "abcdef" {:max-chars 3} identity str))))
  (testing "standard: in use, the default line cap of wrap's returning: line"
    (let [resp ((wrap/wrap (fn [] (zipmap (range 60) (repeat (str/join (repeat 40 "x")))))))
          no-item-cap (log/standard :limits {:return {:max-items nil}})]
      (is (str/ends-with? (line resp "returning:" no-item-cap) "lines"))
      (is (= 41 (count (str/split-lines (line resp "returning:" no-item-cap)))))))
  (testing "edge: a value's own limits apply to the whole entry too"
    (let [four-lines (fn [x] (str/join "\n" x))]
      (is (= "a\nb\nc\nd" (limit/render (limit/with-limits ["a" "b" "c" "d"] {:max-lines nil}) {:max-lines 2} identity four-lines)))
      (is (= "a\nb\nc\nd" (limit/render (limit/unlimited ["a" "b" "c" "d"]) {:max-lines 2} identity four-lines)))))
  (testing "edge: no limits: printed whole"
    (is (= "[0 1 2 3]" (limit/render [0 1 2 3] nil identity pr-str)))))

(deftest printable
  (testing "standard: no size limits, for a full printout"
    (is (= (vec (range 100)) (limit/printable (vec (range 100))))))
  (testing "standard: in use, printing a bucket doesn't realize its lazy value, and doesn't cut anything else"
    (let [calls (atom 0)
          b (bucket/grab (map (fn [x] (swap! calls inc) x) (range 10))
                         :meta {:rows (vec (range 100))})
          out (with-out-str (bucket/print b :out :stdout))]
      (is (str/includes? out "<lazy, unrealized>"))
      (is (str/includes? out " 99]"))
      (is (= 0 @calls))))
  (testing "edge: an infinite value prints without hanging"
    (is (str/includes? (with-out-str (bucket/print (bucket/grab (range)) :out :stdout)) "(0 <unrealized>)")))
  (testing "edge: false limits keep :realize, so lazy seqs stay unrealized"
    (is (= "<lazy, unrealized>" (pr-str (limit/printable (map inc [1])))))))

(deftest kept
  (testing "standard: no size limits"
    (is (= (vec (range 100)) (limit/kept (vec (range 100)) limit/default-limits))))
  (testing "standard: lazy parts as :realize allows"
    (is (= "<lazy, unrealized>" (pr-str (limit/kept (map inc [1 2]) limit/default-limits))))
    (is (= "(2 3)" (pr-str (limit/kept (map inc [1 2]) (assoc limit/default-limits :realize :all))))))
  (testing "standard: a value's own limits are kept, to apply when it is printed"
    (is (= [0 1 '...+8] (limit/limit (limit/kept (limit/with-limits (vec (range 10)) {:max-items 2}) limit/default-limits)
                                     limit/default-limits))))
  (testing "edge: an infinite sequence with :shown is realized only as far as :max-items"
    (is (= "(0 1 ...)" (pr-str (limit/kept (range) (assoc limit/default-limits :realize :shown :max-items 2))))))
  (testing "edge: in use, by default wrap doesn't realize a lazy result: the bucket succeeds, the error comes later"
    (let [resp (wrap/wrap (fn [xs] (map (fn [x] (/ 10 x)) xs)) [1 0 2])]
      (is (not (bucket/failed? resp)))
      (is (= "returning: <lazy, unrealized>" (line resp "returning:")))
      (is (thrown? ArithmeticException (doall (:value resp))))))
  (testing "edge: in use, :realize :all or :shown catches the error in the bucket"
    (let [bad (fn [xs] (map (fn [x] (/ 10 x)) xs))
          all (binding [limit/*limits* (assoc limit/default-limits :realize :all)] (wrap/wrap bad [1 0 2]))
          shown (binding [limit/*limits* (assoc limit/default-limits :realize :shown)] (wrap/wrap bad [1 0 2]))]
      (is (instance? ArithmeticException (:exception (first (:errors all)))))
      (is (nil? (line all "returning:")))
      (is (bucket/failed? shown))))
  (testing "edge: in use, :realize :all on a lazy argument fails the call before f runs"
    (let [called (atom false)
          resp (binding [limit/*limits* (assoc limit/default-limits :realize :all)]
                 (wrap/wrap (fn [_] (reset! called true)) (map (fn [x] (/ 10 x)) [0])))]
      (is (bucket/failed? resp))
      (is (false? @called))))
  (testing "edge: the value itself is returned as-is: realizing is shared, not copied"
    (let [resp (binding [limit/*limits* (assoc limit/default-limits :realize :all)]
                 ((wrap/wrap (fn [] (map inc [1 2 3])))))]
      (is (= [2 3 4] (:value resp)))
      (is (= "returning: (2 3 4)" (line resp "returning:"))))))
