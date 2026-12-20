(ns bucket.log.limit-test
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.limit :as limit]
            [bucket.log.limit.cut :as cut]
            [bucket.log.secret :as secret]
            [bucket.wrap :as wrap]
            [clojure.string :as str]
            [schema-check :refer [misusing]]
            [clojure.test :refer [deftest is testing]]))

(defrecord Pair [a b])

(defn- line
  "The printed line of `resp`'s logs that starts with `prefix`, as `log-fn`
   (default bucket.log/standard) prints them."
  ([resp prefix] (line resp prefix (log/standard)))
  ([resp prefix log-fn]
   (some (fn [x] (when (str/starts-with? (:value x) prefix) (:value x))) (log-fn (:logs resp)))))

(deftest limit-values
  (let [lim {:max-items 3 :max-depth 2 :max-string 5}]
    (testing "collections keep their kind and show how much was cut"
      (is (= [0 1 2 '...+7] (limit/limit (vec (range 10)) lim)))
      (is (= '(0 1 2 ...+7) (limit/limit (range 10) lim)))
      (is (= '(0 1 2 ...) (limit/limit (range) (assoc lim :realize :shown)))
          "infinite with :shown: only the shown part is realized")
      (is (= "{:a 1, :b 2, :c 3, ... +2}" (pr-str (limit/limit (array-map :a 1 :b 2 :c 3 :d 4 :e 5) lim))))
      (is (= 4 (count (limit/limit (set (range 10)) lim)))))
    (testing "depth and strings"
      (is (= "[[1 #]]" (pr-str (limit/limit [[1 [2 [3]]]] lim))))
      (is (= "abcde...+3 chars" (limit/limit "abcdefgh" lim))))
    (testing "records keep their type; their fields are limited"
      (let [r (limit/limit (->Pair "abcdefgh" (vec (range 10))) lim)]
        (is (instance? Pair r))
        (is (= ["abcde...+3 chars" [0 1 2 '...+7]] [(:a r) (:b r)]))))
    (testing "nil turns one limit off; no limits at all leaves the value alone"
      (is (= (vec (range 10)) (limit/limit (vec (range 10)) (assoc lim :max-items nil))))
      (is (= "abcdefgh" (limit/limit "abcdefgh" nil))))
    (testing "per-element metadata overrides, and applies inside"
      (is (= [(vec (range 10)) [0 1 2 '...+7]]
             (limit/limit [(limit/unlimited (vec (range 10))) (vec (range 10))] lim)))
      (is (= [[[0 '...+9]]]
             (limit/limit [(limit/with-limits [(vec (range 10))] {:max-items 1 :max-depth nil})] lim)))
      (is (= [0 1 2 3 4 '...+5] (limit/limit (limit/with-limits (vec (range 10)) {:max-items 5}) lim))))))

(deftest limit-each-kind-of-value
  (let [lim {:max-items 3 :max-depth 2 :max-string 5}]
    (testing "values that aren't strings or collections pass through"
      (is (= 42 (limit/limit 42 lim)))
      (is (= :k (limit/limit :k lim)))
      (is (nil? (limit/limit nil lim))))
    (testing "collections within the limit get no marker"
      (is (= [1 2 3] (limit/limit [1 2 3] lim)))
      (is (= #{1 2} (limit/limit #{1 2} lim)))
      (is (= {:a 1} (limit/limit {:a 1} lim)))
      (is (= '(1 2) (limit/limit '(1 2) lim))))
    (testing "a cut set holds its kept items and the marker"
      (let [s (limit/limit (set (range 10)) lim)]
        (is (contains? s '...+7))
        (is (= 3 (count (disj s '...+7))))))
    (testing "children are limited one level deeper"
      (is (= {:k [0 1 2 '...+7]} (limit/limit {:k (vec (range 10))} lim)))
      (is (= #{"abcde...+3 chars"} (limit/limit #{"abcdefgh"} lim))))
    (testing "revealed secrets are hidden before a string is cut"
      (secret/with-revealed ["hunter2-long"]
        (fn []
          (is (= "pw=<r...+8 chars" (limit/limit "pw=hunter2-long" lim))
              "no prefix of the secret survives the cut")
          (is (= secret/redacted (limit/limit "hunter2-long" lim))
              "a string that is the secret becomes the placeholder, uncut"))))))

(deftest render-caps
  (testing "lines and characters"
    (is (= "a\nb\n...+2 lines" (limit/render "a\nb\nc\nd" {:max-lines 2} identity str)))
    (is (= "abc...+3 chars" (limit/render "abcdef" {:max-chars 3} identity str))))
  (testing "a value's own limits apply to the whole entry too"
    (let [four-lines (fn [x] (str/join "\n" x))]
      (is (= "a\nb\nc\nd" (limit/render (limit/with-limits ["a" "b" "c" "d"] {:max-lines nil})
                                          {:max-lines 2} identity four-lines)))
      (is (= "a\nb\nc\nd" (limit/render (limit/unlimited ["a" "b" "c" "d"])
                                          {:max-lines 2} identity four-lines))))))

(deftest entry-limits
  (is (= {:max-lines nil :max-chars 9} (@#'limit/entry-limits (limit/with-limits [1] {:max-lines nil}) {:max-lines 2 :max-chars 9})))
  (is (= {:max-lines 2} (@#'limit/entry-limits [1] {:max-lines 2})))
  (is (nil? (@#'limit/entry-limits (limit/unlimited [1]) nil)) "no limits stay none"))

(deftest wrap-applies-limits
  (testing "defaults cut large args and return values"
    (let [resp (wrap/wrap identity (vec (range 100)))]
      (is (str/ends-with? (str/replace (line resp "args:") #"\s+" " ")
                          "22 23 24 ...+75]]")
          "pretty-printed over several lines, cut after 25 items")
      (is (str/includes? (line resp "returning:") "...+75"))
      (is (= (vec (range 100)) (:value resp)) "the value itself is untouched")))
  (testing "the default line cap"
    (let [resp ((wrap/wrap (fn [] (zipmap (range 60) (repeat (str/join (repeat 40 "x")))))))
          no-item-cap (log/standard :limits {:return {:max-items nil}})]
      (is (str/ends-with? (line resp "returning:" no-item-cap) "lines"))
      (is (= 41 (count (str/split-lines (line resp "returning:" no-item-cap)))))))
  (testing "infinite values no longer hang"
    (let [resp (wrap/wrap identity (range))]
      (is (= "args: [(0 <unrealized>)]" (line resp "args:")))
      (is (= "returning: (0 <unrealized>)" (line resp "returning:")))))
  (testing "the log function's limits, per line or for both"
    (let [resp (wrap/wrap identity (vec (range 30)))
          per-line (log/standard :limits {:args {:max-items 2} :return false})]
      (is (= "args: [[0 1 ...+28]]" (line resp "args:" per-line)))
      (is (not (str/includes? (line resp "returning:" per-line) "...")))
      (is (= "args: [[0 1 2 ...+27]]" (line resp "args:" (log/standard :limits {:max-items 3}))))))
  (testing "recorded whole: only the printing cuts"
    (is (= 30 (count (first (:value (second (:logs (wrap/wrap identity (vec (range 30)))))))))))
  (testing "global defaults"
    (binding [limit/*limits* (assoc limit/default-limits :max-items 1)]
      (is (= "args: [[0 ...+9]]" (line (wrap/wrap identity (vec (range 10))) "args:")))))
  (testing "per element options"
    (let [resp (wrap/wrap identity (limit/unlimited (vec (range 30))))]
      (is (not (str/includes? (line resp "args:") "...")))))
  (testing "secrets are still redacted after cutting"
    (let [resp (wrap/wrap identity {:user "ann" :pw "hunter2" :id (secret/mark "t")})]
      (is (= "args: [{:user \"ann\", :pw <redacted>, :id <redacted>}]" (line resp "args:")))))
  (testing "invalid limits throw"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"did you mean :max-items"
                          (log/standard :limits {:max-item 3})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a positive integer or nil"
                          (log/standard :limits {:args {:max-items 0}})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a map of limits or false"
                          (misusing (fn [] (log/limited :return true)))))))

(deftest laziness
  (let [lim limit/default-limits]
    (testing ":never (default) realizes nothing"
      (let [calls (atom 0)
            xs (map (fn [x] (swap! calls inc) x) [1 2 3])]
        (is (= "<lazy, unrealized>" (pr-str (limit/limit xs lim))))
        (is (= 0 @calls))
        (is (= "[<lazy, unrealized>]" (pr-str (limit/limit [xs] lim))) "at any depth")))
    (testing "the part that already exists is shown"
      (let [xs (map inc (range 100))]
        (is (= 1 (first xs)) "realizes one chunk of 32")
        (is (= (concat (range 1 26) ['...]) (limit/limit xs lim)))
        (let [ys (iterate inc 0)]
          (is (= 1 (second ys)) "realizes the first two items")
          (is (= "(0 1 <unrealized>)" (pr-str (limit/limit ys lim)))))))
    (testing ":shown realizes as much as is shown"
      (let [calls (atom 0)
            xs (map (fn [x] (swap! calls inc) x) (vec (range 100)))]
        (is (= (concat (range 25) ['...]) (limit/limit xs (assoc lim :realize :shown))))
        (is (<= 26 @calls 32) "only the chunks needed")))
    (testing "reference types are never forced"
      (let [d (delay (throw (Exception. "forced!")))
            p (promise)]
        (is (string? (pr-str (limit/limit [d p] (assoc lim :realize :all)))))
        (cut/realize-all [d p])
        (is (not (realized? d)))))
    (testing "false turns size limits off but keeps :realize"
      (is (= :never (:realize (limit/layer lim false))))
      (is (= "<lazy, unrealized>" (pr-str (limit/limit (map inc [1]) (limit/layer lim false))))))))

(deftest wrap-laziness
  (let [bad (fn [xs] (map (fn [x] (/ 10 x)) xs))]
    (testing "by default a lazy result is not realized: the bucket succeeds, the error comes later"
      (let [resp (wrap/wrap bad [1 0 2])]
        (is (not (bucket/failed? resp)))
        (is (= "returning: <lazy, unrealized>" (line resp "returning:")))
        (is (thrown? ArithmeticException (doall (:value resp))))))
    (testing ":realize :all catches the error in the bucket"
      (let [resp (binding [limit/*limits* (assoc limit/default-limits :realize :all)]
                   (wrap/wrap bad [1 0 2]))]
        (is (bucket/failed? resp))
        (is (instance? ArithmeticException (:exception (first (:errors resp)))))
        (is (nil? (line resp "returning:")))))
    (testing ":realize :shown catches errors in the shown part"
      (let [resp (binding [limit/*limits* (assoc limit/default-limits :realize :shown)]
                   (wrap/wrap bad [1 0 2]))]
        (is (bucket/failed? resp))))
    (testing ":realize :all on a lazy argument fails the call before f runs"
      (let [called (atom false)
            resp (binding [limit/*limits* (assoc limit/default-limits :realize :all)]
                   (wrap/wrap (fn [_] (reset! called true))
                              (map (fn [x] (/ 10 x)) [0])))]
        (is (bucket/failed? resp))
        (is (false? @called))))
    (testing "the value itself is returned as-is: realizing is shared, not copied"
      (let [resp (binding [limit/*limits* (assoc limit/default-limits :realize :all)]
                   ((wrap/wrap (fn [] (map inc [1 2 3])))))]
        (is (= [2 3 4] (:value resp)))
        (is (= "returning: (2 3 4)" (line resp "returning:")))))))

(deftest printing-buckets-is-lazy-safe
  (testing "printing a bucket doesn't realize its lazy value, and doesn't cut anything else"
    (let [calls (atom 0)
          b (bucket/grab (map (fn [x] (swap! calls inc) x) (range 10))
                         :meta {:rows (vec (range 100))})
          out (with-out-str (bucket/print b :out :stdout))]
      (is (str/includes? out "<lazy, unrealized>"))
      (is (str/includes? out " 99]") "no size limits in a full printout")
      (is (= 0 @calls))))
  (testing "an infinite value prints without hanging"
    (is (str/includes? (with-out-str (bucket/print (bucket/grab (range)) :out :stdout)) "(0 <unrealized>)"))))

(deftest limit-tagged
  (is (= "#atom [0 1 ...+8]"
         (pr-str (limit/limit (tagged-literal 'atom (vec (range 10))) {:max-items 2}))))
  (is (= "[#atom #]" (pr-str (limit/limit [(tagged-literal 'atom [1])] {:max-depth 1})))
      "a tagged value at the depth limit is cut like what it tags"))

(deftest kept
  (testing "no size limits"
    (is (= (vec (range 100)) (limit/kept (vec (range 100)) limit/default-limits))))
  (testing "lazy parts as :realize allows"
    (is (= "<lazy, unrealized>" (pr-str (limit/kept (map inc [1 2]) limit/default-limits))))
    (is (= "(2 3)" (pr-str (limit/kept (map inc [1 2]) (assoc limit/default-limits :realize :all)))))
    (is (= "(0 1 ...)" (pr-str (limit/kept (range) (assoc limit/default-limits :realize :shown :max-items 2))))
        "an infinite sequence is realized only as far as :max-items"))
  (testing "a value's own limits are kept, to apply when it is printed"
    (is (= [0 1 '...+8] (limit/limit (limit/kept (limit/with-limits (vec (range 10)) {:max-items 2}) limit/default-limits)
                                     limit/default-limits)))))

(deftest per-kind?
  (is (true? (limit/per-kind? [:args :return] {:args {:max-items 2}})))
  (is (false? (limit/per-kind? [:args :return] {:max-items 2})))
  (is (false? (limit/per-kind? [:args :return] {})))
  (is (false? (limit/per-kind? [:args :return] false)))
  (is (false? (limit/per-kind? [:args] {:output {:max-items 2}})) "only the kinds given"))

(deftest check-per-kind!
  (is (nil? (limit/check-per-kind! "f" [:args] {:limits {:args {:max-items 1}}})))
  (is (nil? (limit/check-per-kind! "f" [:args] {:limits {:max-items 1}})))
  (is (nil? (limit/check-per-kind! "f" [:args] {})) "no :limits, nothing to check")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"f: :args must be a map of limits or false"
                        (limit/check-per-kind! "f" [:args] {:limits {:args 3}}))))

(deftest for-kind
  (is (= {:max-items 1} (limit/for-kind [:args :return] {:max-items 1} :args)) "the same for every kind")
  (is (= {:max-items 1} (limit/for-kind [:args :return] {:return {:max-items 1}} :return)))
  (is (nil? (limit/for-kind [:args :return] {:return {:max-items 1}} :args))))

