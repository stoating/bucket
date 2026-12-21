(ns bucket.error.entry-test
  "Tests of bucket.error.entry, the error entries of a bucket, one deftest
   per function: the standard calls first, then the edge cases."
  (:require [bucket.error.entry :as entry]
            [bucket.log.secret :as secret]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- thrown-here []
  (try
    (throw (ex-info "boom" {}))
    (catch Exception exception exception)))

(defn- frame-lines [text]
  (->> text
       str/split-lines
       (filter (fn [line] (re-find #"^ +(at )?\S+ \(" line)))))

(deftest hiding
  (testing "standard: the strings hidden from :message and :data, kept marked for the exception"
    (let [e (ex-info "pw hunter2" {})
          hidden (entry/hiding {:kind :thrown :exception e :message "pw hunter2" :data ["hunter2"]} #{"hunter2"})]
      (is (= "pw <redacted>" (:message hidden)))
      (is (= [secret/redacted] (:data hidden)))
      (is (secret/secret? (::entry/scrub hidden)))
      (is (= #{"hunter2"} (entry/hidden-strings hidden)))))
  (testing "edge: no strings: the same entry"
    (let [e {:kind :reported :message "m"}]
      (is (identical? e (entry/hiding e #{})))))
  (testing "edge: no exception, nothing kept for one"
    (is (not (contains? (entry/hiding {:kind :reported :message "hunter2"} #{"hunter2"}) ::entry/scrub)))))

(deftest scrubbed
  (testing "standard: the secrets revealed now are hidden"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= "x <redacted>" (:message (@#'entry/scrubbed {:kind :reported :message "x hunter2"}))))))
  (testing "edge: nothing revealed, nothing changed"
    (is (= {:kind :reported :message "x hunter2"} (@#'entry/scrubbed {:kind :reported :message "x hunter2"})))))

(deftest kinds
  (testing "standard: the four kinds"
    (is (= #{:reported :thrown :invalid :misuse} entry/kinds))))

(deftest unknown-kind-error
  (testing "standard: names the kinds and the one given"
    (let [e (@#'entry/unknown-kind-error :x)]
      (is (= "error entry: :kind must be one of :reported, :thrown, :invalid or :misuse, got :x" (ex-message e)))
      (is (= {:kind :x} (ex-data e))))))

(deftest with-kind
  (let [with-kind @#'entry/with-kind
        e (ex-info "e" {})]
    (testing "standard: :reported when there is none"
      (is (= {:kind :reported :message "m"} (with-kind {:message "m"})))
      (is (= {:kind :reported :exception e} (with-kind {:exception e}))))
    (testing "standard: a known kind is kept"
      (is (= {:kind :thrown :exception e} (with-kind {:kind :thrown :exception e})))
      (is (= {:kind :misuse} (with-kind {:kind :misuse})))
      (is (= {:kind :invalid :message "m"} (with-kind {:kind :invalid :message "m"}))))
    (testing "edge: an unknown kind throws; so does :kind nil"
      (is (thrown? clojure.lang.ExceptionInfo (with-kind {:kind :other})))
      (is (thrown? clojure.lang.ExceptionInfo (with-kind {:kind nil}))))))

(deftest make
  (testing "standard: each kind of error value as an entry map"
    (let [ex (RuntimeException. "Test error")]
      (is (= {:kind :reported :exception ex :message "Test error"} (entry/make ex))
          "an exception your code gives is reported: only bucket's catches are :thrown")
      (is (= {:kind :reported :message "bad input"} (entry/make "bad input")))
      (is (= {:kind :reported :message "m" :code 7} (entry/make {:message "m" :code 7})))
      (is (= {:kind :reported} (entry/make nil)) "nil is still an error, just without details")
      (is (= {:kind :reported :data :not-found} (entry/make :not-found)))))
  (testing "standard: a map keeps its :kind"
    (is (= {:kind :misuse :message "m"} (entry/make {:kind :misuse :message "m"}))))
  (testing "edge: making an entry twice changes nothing"
    (let [e (entry/make "x")]
      (is (= e (entry/make e)))))
  (testing "edge: an exception without a message"
    (is (= {:kind :reported :message nil} (dissoc (entry/make (ex-info nil {})) :exception)))
    (is (nil? (:message (entry/make (RuntimeException.))))))
  (testing "edge: false and an empty map"
    (is (= {:kind :reported :data false} (entry/make false)))
    (is (= {:kind :reported} (entry/make {}))))
  (testing "edge: an unknown :kind throws, naming the kinds"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          #"error entry: :kind must be one of :reported, :thrown, :invalid or :misuse, got :oops"
                          (entry/make {:kind :oops}))))
  (testing "edge: revealed secrets are hidden from what is made"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= "bad <redacted>" (:message (entry/make "bad hunter2")))))))

(deftest invalid-key
  (testing "standard: the ex-data key"
    (is (= :bucket.error/invalid entry/invalid-key))))

(deftest cause-chain
  (let [cause-chain @#'entry/cause-chain
        inner (ex-info "inner" {})
        outer (ex-info "outer" {} inner)]
    (testing "standard: outermost first"
      (is (= [outer inner] (cause-chain outer))))
    (testing "edge: no cause"
      (is (= [inner] (cause-chain inner))))))

(deftest marked?
  (let [marked? @#'entry/marked?]
    (testing "standard: ex-data with :bucket.error/invalid true"
      (is (true? (marked? (ex-info "x" {:bucket.error/invalid true})))))
    (testing "edge: only true marks it; no ex-data; a marked cause doesn't count here"
      (is (false? (marked? (ex-info "x" {:bucket.error/invalid "yes"}))))
      (is (false? (marked? (ex-info "x" {}))))
      (is (false? (marked? (RuntimeException. "no ex-data"))))
      (is (false? (marked? (ex-info "outer" {} (ex-info "inner" {:bucket.error/invalid true}))))))))

(deftest marked-invalid?
  (testing "standard: marked itself"
    (is (true? (entry/marked-invalid? (ex-info "x" {entry/invalid-key true})))))
  (testing "standard: a marked exception rethrown wrapped still counts"
    (is (true? (entry/marked-invalid? (ex-info "while saving" {} (ex-info "bad plan" {:bucket.error/invalid true}))))))
  (testing "edge: unmarked"
    (is (false? (entry/marked-invalid? (ex-info "boom" {}))))
    (is (false? (entry/marked-invalid? (ArithmeticException. "Divide by zero"))))))

(deftest caught
  (testing "standard: a caught exception is :thrown"
    (let [ex (ex-info "boom" {})]
      (is (= {:kind :thrown :exception ex :message "boom"} (entry/caught ex)))))
  (testing "standard: unless it is marked as invalid data"
    (let [ex (ex-info "no plan called platinum" {:bucket.error/invalid true :plan "platinum"})]
      (is (= {:kind :invalid :exception ex :message "no plan called platinum"} (entry/caught ex)))))
  (testing "edge: a validation library's own exceptions aren't recognised: they are often a caller's bug"
    (is (= :thrown (:kind (entry/caught (ex-info ":malli.core/invalid-input" {:type :malli.core/invalid-input})))))
    (is (= :thrown (:kind (entry/caught (ex-info "did not conform" {:clojure.spec.alpha/problems []}))))))
  (testing "edge: unlike make, it doesn't hide revealed secrets (wrap's throw-error does)"
    (binding [secret/*revealed* #{"hunter2"}]
      (is (= "bad hunter2" (:message (entry/caught (ex-info "bad hunter2" {}))))))))

(deftest invalid
  (testing "standard: a message and why"
    (is (= {:kind :invalid :message "too young" :data {:age 15}} (entry/invalid "too young" {:age 15}))))
  (testing "edge: nil data is none; false is an explanation too"
    (is (= {:kind :invalid :message "too young"} (entry/invalid "too young" nil)))
    (is (= {:kind :invalid :message "m" :data false} (entry/invalid "m" false))))
  (testing "edge: no message"
    (is (= {:kind :invalid :message nil :data 1} (entry/invalid nil 1)))))

(deftest misuse
  (testing "standard: the message"
    (is (= {:kind :misuse :message "wrong"} (entry/misuse "wrong")))))

(def ^:private by-kind
  [(entry/make "no email")
   (entry/caught (ex-info "boom" {}))
   (entry/invalid "too young" nil)
   (entry/misuse "not a bucket")])

(deftest reported?
  (testing "standard: one kind only"
    (is (= [true false false false] (map entry/reported? by-kind)))))

(deftest entry-thrown?
  (testing "standard: one kind only"
    (is (= [false true false false] (map entry/thrown? by-kind)))))

(deftest invalid?
  (testing "standard: one kind only"
    (is (= [false false true false] (map entry/invalid? by-kind)))))

(deftest misuse?
  (testing "standard: one kind only"
    (is (= [false false false true] (map entry/misuse? by-kind)))))

(deftest hidden-strings
  (testing "standard: the strings under ::scrub"
    (is (= #{"a1b2"} (entry/hidden-strings {:kind :reported ::entry/scrub (secret/mark #{"a1b2"})}))))
  (testing "edge: none; an unmarked ::scrub is ignored"
    (is (= #{} (entry/hidden-strings {:kind :reported})))
    (is (= #{} (entry/hidden-strings {:kind :reported ::entry/scrub #{"a1b2"}})))))

(deftest scrub-text
  (let [e {:kind :reported ::entry/scrub (secret/mark #{"hunter2"})}]
    (testing "standard: hidden strings and likely secrets redacted"
      (is (= "pw <redacted> token=<redacted>" (entry/scrub-text e "pw hunter2 token=abc"))))
    (testing "edge: nil text"
      (is (nil? (entry/scrub-text e nil))))))

(deftest printable
  (testing "standard: an entry hiding strings shows its exception as class and message"
    (let [hidden (entry/hiding (entry/make (ex-info "pw hunter2" {})) #{"hunter2"})]
      (is (= {:kind :reported :message "pw <redacted>"
              :exception {:class "clojure.lang.ExceptionInfo" :message "pw <redacted>"}}
             (entry/printable hidden)))))
  (testing "standard: otherwise the entry, without bucket's own keys"
    (let [e (entry/make (ex-info "boom" {}))]
      (is (= e (entry/printable (entry/limit-frames 2 e))))))
  (testing "edge: ::scrub without an exception is simply dropped"
    (is (= {:kind :reported} (entry/printable {:kind :reported ::entry/scrub (secret/mark #{"x"})})))))

(deftest exception-message
  (testing "standard: the message of the exception or a cause, hidden strings replaced"
    (let [cause (ex-info "inner hunter2" {})
          e (entry/hiding (entry/make (ex-info "outer" {} cause)) #{"hunter2"})]
      (is (= "inner <redacted>" (entry/exception-message e cause)))))
  (testing "edge: an exception with no message"
    (is (nil? (entry/exception-message {:kind :reported} (RuntimeException.))))))

(deftest exception-data
  (testing "standard: the ex-data, hidden strings replaced"
    (let [ex (ex-info "x" {:pw "hunter2"})
          e (entry/hiding (entry/make ex) #{"hunter2"})]
      (is (= {:pw secret/redacted} (entry/exception-data e ex)))))
  (testing "edge: no ex-data"
    (is (nil? (entry/exception-data {:kind :reported} (RuntimeException. "x"))))))

(deftest not-a-vector-error
  (testing "standard: names the type given and how to fix it"
    (let [error (entry/not-a-vector-error (Exception. "bare"))]
      (is (= ":errors must be a vector of errors, got java.lang.Exception; wrap a single error in a vector: [x]"
             (ex-message error)))))
  (testing "standard: names the function when given"
    (is (= "grab: :errors must be a vector of errors, got java.lang.String; wrap a single error in a vector: [x]"
           (ex-message (entry/not-a-vector-error "grab" "pw")))))
  (testing "edge: the ex-data holds the type, never the value (it may be a secret)"
    (is (= {:errors "java.lang.String"} (ex-data (entry/not-a-vector-error "grab" "hunter2"))))))

(deftest normalize
  (testing "standard: a vector of errors as entries"
    (is (= [] (entry/normalize nil)))
    (is (= [{:kind :reported} {:kind :reported :message "x"}] (entry/normalize [nil "x"]))))
  (testing "edge: any sequential, even a list"
    (is (= [{:kind :reported :message "x"}] (entry/normalize '("x")))))
  (testing "edge: a bare error instead of a vector is rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector" (entry/normalize (Exception. "x"))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector" (entry/normalize "x")))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a vector" (entry/normalize #{"x"})))))

(deftest errors-of
  (testing "standard: of a bucket or a vector"
    (is (= [{:kind :reported :message "x"}] (entry/errors-of {:id "i" :name "n" :meta {} :value nil :logs [] :errors [{:kind :reported :message "x"}]})))
    (is (= [{:kind :reported :message "x"}] (entry/errors-of ["x"]))))
  (testing "edge: nil has none"
    (is (= [] (entry/errors-of nil)))))

(deftest check-max-frames!
  (testing "standard: a whole number or :all"
    (is (nil? (entry/check-max-frames! "error/standard" :all)))
    (is (nil? (entry/check-max-frames! "error/standard" 0))))
  (testing "edge: negative, nil or text throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"error/standard: :max-frames must be a whole number, or :all"
                          (entry/check-max-frames! "error/standard" -1)))
    (is (thrown? clojure.lang.ExceptionInfo (entry/check-max-frames! "error/standard" nil)))
    (is (thrown? clojure.lang.ExceptionInfo (entry/check-max-frames! "error/standard" "5"))))
  (testing "edge: the rejected value is shown by its type"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"got java.lang.String$"
                          (entry/check-max-frames! "spill" "hunter2")))))

(deftest limit-frames
  (let [exception (thrown-here)
        frames (count (.getStackTrace ^Throwable exception))
        limited (entry/limit-frames 2 (entry/make exception))
        text (entry/stacktrace limited)]
    (testing "standard: two frames, then how many more"
      (is (= 2 (count (frame-lines text))))
      (is (str/includes? text (str "... " (- frames 2) " more frames"))))
    (testing "standard: the exception itself is unchanged"
      (is (= frames (count (.getStackTrace ^Throwable exception)))))
    (testing "edge: nil prints every frame"
      (is (= frames (count (frame-lines (entry/stacktrace (entry/limit-frames nil limited)))))))
    (testing "edge: a trace already short enough is printed whole"
      (is (not (str/includes? (entry/stacktrace (entry/limit-frames (inc frames) limited)) "more frames"))))
    (testing "edge: zero frames: every frame counted as left out"
      (is (str/includes? (entry/stacktrace (entry/limit-frames 0 limited)) (str "... " frames " more frames"))))))

(deftest frames-cut?
  (let [frames-cut? @#'entry/frames-cut?]
    (testing "standard: fewer allowed than there are"
      (is (true? (frames-cut? 2 5))))
    (testing "edge: exactly as many; no limit"
      (is (false? (frames-cut? 5 5)))
      (is (false? (frames-cut? nil 5))))))

(deftest stack-text
  (let [stack-text @#'entry/stack-text
        exception (thrown-here)]
    (testing "standard: the whole trace"
      (is (str/starts-with? (stack-text exception nil) "clojure.lang.ExceptionInfo: boom")))
    (testing "standard: cut, with a count of the rest"
      (is (str/ends-with? (stack-text exception 1) " more frames\n")))))

(deftest stacktrace
  (testing "standard: rendered from the exception"
    (let [st (entry/stacktrace {:kind :reported :exception (RuntimeException. "Boom")})]
      (is (str/includes? st "RuntimeException"))
      (is (str/includes? st "Boom"))))
  (testing "edge: no exception"
    (is (nil? (entry/stacktrace {:kind :reported :message "no exception"}))))
  (testing "edge: hidden strings and likely secrets are redacted"
    (let [e (entry/hiding (entry/make (ex-info "pw hunter2 token=abc" {})) #{"hunter2"})
          st (entry/stacktrace e)]
      (is (not (str/includes? st "hunter2")))
      (is (not (str/includes? st "abc"))))))

(deftest describe
  (testing "standard: a one-line summary"
    (is (= "RuntimeException: Boom" (entry/describe (entry/make (RuntimeException. "Boom")))))
    (is (= "bad input" (entry/describe {:kind :reported :message "bad input"}))))
  (testing "edge: data, or nothing at all"
    (is (= ":not-found" (entry/describe {:kind :reported :data :not-found})))
    (is (= "false" (entry/describe {:kind :reported :data false})))
    (is (= "(no details)" (entry/describe {:kind :reported}))))
  (testing "edge: an exception without a message"
    (is (= "RuntimeException: (no details)" (entry/describe (entry/make (RuntimeException.)))))))

(deftest describe-all
  (testing "standard: each described, joined with ; "
    (is (= "bad; ExceptionInfo: worse"
           (entry/describe-all ["bad" {:exception (ex-info "worse" {}) :message "worse"}]))))
  (testing "edge: none"
    (is (= "" (entry/describe-all [])))))
