(ns bucket.log.secret-test
  "Tests of bucket.log.secret, keeping secrets out of logs and printed
   output, one deftest per function: the standard calls first, then the
   edge cases. How wrap unwraps marked arguments is tested with wrap."
  (:require [bucket :as bucket]
            [bucket.log :as log]
            [bucket.log.secret :as secret]
            [bucket.spouts.extra :as extra]
            [bucket.wrap :as wrap]
            [clojure.pprint :as pp]
            [clojure.test :refer [are deftest is testing]]
            [test-helpers :refer [printed]]))

(defrecord Conn [host password-ish])

(deftest redacted
  (testing "standard: a symbol, so it prints without quotes"
    (is (= "{:db-url <redacted>}" (pr-str {:db-url secret/redacted})))))

(deftest mark
  (testing "standard: prints as <redacted> everywhere and derefs to the value"
    (let [pw (secret/mark "hunter2")]
      (is (= "<redacted>" (pr-str pw) (str pw)))
      (is (= "{:pw <redacted>}\n" (with-out-str (pp/pprint {:pw pw}))))
      (is (= "hunter2" @pw))))
  (testing "standard: in use, wrap passes it on marked and logs it as <redacted>"
    (let [resp (wrap/wrap (fn [user pw] (str user ":" (secret/secret? pw) ":" (count (secret/reveal pw))))
                          "ann" (secret/mark "correct horse"))]
      (is (= "ann:true:13" (:value resp)))
      (is (= "args: [\"ann\" <redacted>]" (second (printed resp))))))
  (testing "standard: printed inside a wrapped function, it stays hidden"
    (let [resp (wrap/wrap (fn [pw] (println "using" pw) :ok) (bucket/grab (secret/mark "s3cret")))]
      (is (some (fn [x] (= "using <redacted>" (:value x))) (:logs resp)))))
  (testing "edge: marking a Secret again returns it unchanged"
    (let [pw (secret/mark "hunter2")]
      (is (identical? pw (secret/mark pw)))))
  (testing "edge: two marks of the same value are equal"
    (is (= (secret/mark "hunter2") (secret/mark "hunter2")))
    (is (= 1 (count (set [(secret/mark "x") (secret/mark "x")])))))
  (testing "edge: any value can be marked, nil too"
    (is (nil? @(secret/mark nil)))
    (is (= {:k 1} @(secret/mark {:k 1})))))

(deftest secret?
  (testing "standard: true for a marked value"
    (is (true? (secret/secret? (secret/mark "x")))))
  (testing "edge: the <redacted> placeholder and plain values are not"
    (is (false? (secret/secret? secret/redacted)))
    (is (false? (secret/secret? "x")))))

(deftest reveal
  (testing "standard: the value inside"
    (is (= "hunter2" (secret/reveal (secret/mark "hunter2")))))
  (testing "edge: any other value unchanged"
    (is (= "plain" (secret/reveal "plain")))
    (is (nil? (secret/reveal nil)))))

(deftest reveal-all
  (testing "standard: secrets replaced at any depth of maps, vectors, sets and lists, and collected"
    (let [[x found] (secret/reveal-all {:a [1 (secret/mark "s1")]
                                        :b #{(secret/mark "s2")}
                                        :c (list (secret/mark "s3"))})]
      (is (= {:a [1 "s1"] :b #{"s2"} :c '("s3")} x))
      (is (= #{"s1" "s2" "s3"} (set found)))))
  (testing "edge: data without secrets comes back as the very same object"
    (is (some? (secret/mark "anything")) "so the walk runs at all")
    (let [data {:a [1 2] :b #{3} :c '(4)}]
      (is (identical? data (first (secret/reveal-all data))))))
  (testing "edge: rebuilt sets and lists keep their metadata"
    (let [[x _] (secret/reveal-all (with-meta #{(secret/mark "s")} {:m 1}))]
      (is (= {:m 1} (meta x)))))
  (testing "edge: lazy sequences are not entered"
    (let [calls (atom 0)
          xs (map (fn [x] (swap! calls inc) x) [1 2])]
      (is (= [[xs] []] (secret/reveal-all [xs])))
      (is (= 0 @calls)))))

(deftest revealed-strings
  (testing "standard: every string in the revealed values"
    (is (= #{"hunter2" "ann" "pw"} (secret/revealed-strings ["hunter2" {"pw" ["ann"]}]))))
  (testing "edge: values that hold no string"
    (is (= #{} (secret/revealed-strings [42 :k nil])))))

(deftest with-revealed
  (testing "standard: the strings are in *revealed* while the thunk runs, and hidden from logs"
    (secret/with-revealed ["hunter2"]
      (fn []
        (is (contains? secret/*revealed* "hunter2"))
        (is (= ["token <redacted>"] (map :value (log/log [] "token hunter2")))))))
  (testing "edge: nothing is hidden after the call"
    (is (= (secret/with-revealed ["hunter2"] (fn [] :done)) :done))
    (is (= #{} secret/*revealed*))
    (is (= ["hunter2"] (map :value (log/log [] "hunter2")))))
  (testing "edge: nested calls add up"
    (secret/with-revealed ["outer1"]
      (fn []
        (secret/with-revealed ["inner1"]
          (fn [] (is (= #{"outer1" "inner1"} secret/*revealed*))))))))

(deftest min-scrub-length
  (testing "standard: strings shorter than it are hidden only as whole values"
    (is (= 4 secret/min-scrub-length))
    (is (= "pin ab" (secret/scrub-with #{"ab"} "pin ab")))))

(deftest scrub-with
  (testing "standard: every occurrence replaced"
    (is (= "a <redacted> and <redacted>" (secret/scrub-with #{"hunter2"} "a hunter2 and hunter2"))))
  (testing "edge: the longest first, so a secret inside another leaves nothing behind"
    (is (= "<redacted>" (secret/scrub-with #{"hunter" "hunter2"} "hunter2"))))
  (testing "edge: not a string, or nothing to hide: unchanged"
    (is (= 42 (secret/scrub-with #{"hunter2"} 42)))
    (is (= "hunter2" (secret/scrub-with #{} "hunter2"))))
  (testing "edge: regex characters in a secret are taken literally"
    (is (= "pw <redacted>" (secret/scrub-with #{"a.b*c"} "pw a.b*c")))
    (is (= "pw axbc" (secret/scrub-with #{"a.b*c"} "pw axbc")))))

(deftest scrub
  (testing "standard: scrub-with the strings in *revealed*"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= "pw=<redacted>" (secret/scrub "pw=hunter2")))))
  (testing "edge: nothing revealed, nothing changed"
    (is (= "pw=hunter2" (secret/scrub "pw=hunter2")))))

(deftest scrub-value
  (testing "standard: a value that is a revealed string becomes the placeholder (a symbol)"
    (is (= secret/redacted (secret/scrub-value #{"hunter2"} "hunter2"))))
  (testing "standard: inside text, replaced"
    (is (= "pw=<redacted>" (secret/scrub-value #{"hunter2"} "pw=hunter2"))))
  (testing "edge: a short secret is hidden as a whole value only"
    (is (= secret/redacted (secret/scrub-value #{"ab"} "ab")))
    (is (= "ab cd" (secret/scrub-value #{"ab"} "ab cd"))))
  (testing "edge: with one argument, the strings in *revealed*"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= secret/redacted (secret/scrub-value "hunter2"))))))

(deftest scrub-data
  (testing "standard: strings hidden at any depth"
    (is (= {:a [secret/redacted "x <redacted>"]} (secret/scrub-data #{"hunter2"} {:a ["hunter2" "x hunter2"]}))))
  (testing "edge: keys too"
    (is (= {secret/redacted 1} (secret/scrub-data #{"hunter2"} {"hunter2" 1}))))
  (testing "edge: nothing revealed returns the data itself"
    (let [data {:a "hunter2"}]
      (is (identical? data (secret/scrub-data data))))))

(deftest flag-keys!
  (testing "standard: flagged keys are redacted wherever bucket logs data, until unflagged"
    (let [before secret/*secret-keys*]
      (try
        (is (contains? (secret/flag-keys! ::token ::other) ::token))
        (let [resp (wrap/wrap (fn [m] (count m)) (bucket/grab {::token "abc" :n 1}))]
          (is (= 2 (:value resp)))
          (is (not (re-find #"abc" (second (printed resp))))))
        (is (= before (secret/unflag-keys! ::token ::other)))
        (finally
          (alter-var-root #'secret/*secret-keys* (constantly before))))))
  (testing "standard: or scoped with binding"
    (let [resp (binding [secret/*secret-keys* #{:conn}]
                 (wrap/wrap (fn [m] (:n m)) (bucket/grab {:conn "db://x" :n 5})))]
      (is (= 5 (:value resp)))
      (is (= [{:conn '<redacted> :n 5}] (:value (second (:logs resp))))))))

(deftest unflag-keys!
  (testing "standard: removes keys, returning what is still flagged"
    (let [before secret/*secret-keys*]
      (try
        (secret/flag-keys! ::a ::b)
        (is (= (conj before ::b) (secret/unflag-keys! ::a)))
        (finally
          (alter-var-root #'secret/*secret-keys* (constantly before))))))
  (testing "edge: unflagging a key that isn't flagged changes nothing"
    (is (= secret/*secret-keys* (secret/unflag-keys! ::never-flagged)))))

(deftest redact
  (testing "standard: flagged keys and marked values replaced by the placeholder"
    (binding [secret/*secret-keys* #{:conn}]
      (is (= {:conn secret/redacted :token secret/redacted :host "h"}
             (secret/redact {:conn "db://x" :token (secret/mark "t0k") :host "h"})))))
  (testing "standard: extra keys, at any depth, in records too"
    (is (= [{:s secret/redacted}] (secret/redact [{:s "x"}] #{:s})))
    (let [r (secret/redact (->Conn "h" "p") #{:password-ish})]
      (is (instance? Conn r))
      (is (= secret/redacted (:password-ish r)))))
  (testing "standard: in use, nothing flagged or marked reaches printing and serialization"
    (binding [secret/*secret-keys* #{:conn}]
      (let [b (bucket/grab {:conn "db://x" :token (secret/mark "t0k") :host "h"} :meta {:conn "m"})
            printed (with-out-str (bucket/print b :out :stdout))
            edn (extra/serialize-bucket b :out :none)
            json (extra/serialize-bucket b :format :json :out :none)]
        (doseq [s [printed edn json]]
          (is (not (re-find #"db://x|t0k|\"m\"" s)))
          (is (re-find #"\"h\"" s))))))
  (testing "standard: likely secrets too: the value of a secret-named key (the key stays), secrets in text"
    (is (= {:password secret/redacted :host "h"} (secret/redact {:password "pw" :host "h"})))
    (is (= ["https://ann:<redacted>@x.com" [:token secret/redacted]]
           (secret/redact ["https://ann:pw@x.com" [:token "t"]]))))
  (testing "edge: revealed strings are hidden too"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= {:a secret/redacted} (secret/redact {:a "hunter2"})))))
  (testing "edge: a key that only describes a secret is kept"
    (is (= {:token-count 3} (secret/redact {:token-count 3})))))

(deftest redact-checked
  (testing "standard: what looks secret in data redacted, its shape kept"
    (is (= {:password secret/redacted :user "ann" :note secret/redacted}
           (secret/redact-checked {:password "pw" :user "ann" :note "my token"} :strict))))
  (testing "standard: marked values and flagged keys too, as redact does"
    (binding [secret/*secret-keys* #{:conn}]
      (is (= {:conn secret/redacted :v secret/redacted}
             (secret/redact-checked {:conn "db://x" :v (secret/mark "x")} :lenient)))))
  (testing "edge: data with nothing secret is kept as it is"
    (is (= {:order 7 :items [1 2]} (secret/redact-checked {:order 7 :items [1 2]} :strict)))))

(deftest likely-secret?
  (testing "standard: :lenient only counts whole secret words"
    (is (false? (secret/likely-secret? "monkey business" :lenient)))
    (is (true? (secret/likely-secret? "rotate the api key" :lenient))))
  (testing "standard: secret-like words and URLs with credentials"
    (are [input] (true? (secret/likely-secret? input))
      "password=hunter2" "api_key_value" "auth_token" "bearer_token" "SECRET_KEY"
      "certificate" "credentials" "sha256" "digital_signature" "cipher_text"
      "https://user:password@example.com" "http://admin:secret@localhost:8080"))
  (testing "standard: ordinary text"
    (are [input] (false? (secret/likely-secret? input))
      "regular message" "user@example.com" "processing data" "hello world"
      "count: 42" "status: success" "https://example.com" "http://example.com/path"))
  (testing "edge: exact words, whole text only, any case"
    (are [input expected] (= expected (secret/likely-secret? input))
      "confidential" true "CONFIDENTIAL" true "encrypted" true "hash" true
      "nonconfidential" false "confidence" false "hashing done" false))
  (testing "edge: pin, sec and sig only as whole words"
    (are [input expected] (= expected (secret/likely-secret? input))
      "pin_code" true "PIN_NUMBER" true "my pin" true "spinning" false
      "sec" true "sec-value" true "sec_value" true "second" false "insecure" false "section" false
      "sig" true "sig-value" true "signal" false "design" false))
  (testing "edge: the other words match anywhere, inside longer words too"
    (are [input] (true? (secret/likely-secret? input))
      "my_api_endpoint" "authenticate" "decipher" "keystore" "bypass" "passport" "pwned" "secretary"))
  (testing "edge: compound patterns"
    (are [input] (true? (secret/likely-secret? input))
      "api.key" "api key" "api-val" "key = val")))

(deftest hide-secret-text
  (testing "standard: passwords in URLs, values given to secret names, HTTP credentials"
    (is (= "login with password=<redacted> now" (secret/hide-secret-text "login with password=hunter2 now")))
    (is (= "\"api_key\": \"<redacted>\"" (secret/hide-secret-text "\"api_key\": \"k-1\"")))
    (is (= "Authorization: Bearer <redacted>" (secret/hide-secret-text "Authorization: Bearer abc.def")))
    (is (= "postgres://u:<redacted>@db/x" (secret/hide-secret-text "postgres://u:pw@db/x"))))
  (testing "edge: nothing secret, nothing changed"
    (is (= "nothing secret here" (secret/hide-secret-text "nothing secret here"))))
  (testing "edge: several in one text"
    (is (= "token=<redacted>&pw=<redacted>" (secret/hide-secret-text "token=abc&pw=def")))))

(deftest redact-likely
  (testing "standard: secret-named keys and secrets in text, at any depth"
    (is (= {:a [{:password secret/redacted}] :url "https://u:<redacted>@h" :n 1 :credential-source "env:X"}
           (secret/redact-likely {:a [{:password "p"}] :url "https://u:p@h" :n 1 :credential-source "env:X"}))))
  (testing "standard: keyword arguments named like a secret"
    (is (= [:password secret/redacted :user "ann"] (secret/redact-likely [:password "hunter2" :user "ann"]))))
  (testing "edge: data with nothing secret is equal to what it was"
    (is (= {:user "ann" :ids [1 2]} (secret/redact-likely {:user "ann" :ids [1 2]})))))
