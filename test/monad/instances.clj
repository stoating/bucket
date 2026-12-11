(ns monad.instances
  "Small monads for the tests of monad.error, monad.writer and
   monad.instrument: Either can fail, Writer carries a log, Logged does
   both."
  (:require [monad :as m]
            [monad.error :as error]
            [monad.writer :as writer]))

;; Either: [:right x] or [:left error]
(def either
  (reify
    m/Monad
    (pure [_ v] [:right v])
    (bind [_ mv f] (if (= :right (first mv)) (f (second mv)) mv))
    error/MonadError
    (throw-error [_ error] [:left error])
    (catch-error [_ mv handler] (if (= :left (first mv)) (handler (second mv)) mv))))

;; Writer: [value log-entries]
(def writer-monad
  (reify
    m/Monad
    (pure [_ v] [v []])
    (bind [_ [v logs] f]
      (let [[result more-logs] (f v)]
        [result (into logs more-logs)]))
    writer/MonadWriter
    (tell [_ entry] [nil [entry]])))

;; Logged, a Writer that can fail: {:value v :logs [...]} or {:error e :logs [...]}
(defn- prepend-logs
  "`mv` with `logs` in front of its own."
  [logs mv]
  (update mv :logs (fn [own] (into logs own))))

(def logged
  (reify
    m/Monad
    (pure [_ v] {:value v :logs []})
    (bind [_ mv f]
      (if (contains? mv :error)
        mv
        (prepend-logs (:logs mv) (f (:value mv)))))
    error/MonadError
    (throw-error [_ error] {:error error :logs []})
    (catch-error [_ mv handler]
      (if (contains? mv :error)
        (prepend-logs (:logs mv) (handler (:error mv)))
        mv))
    writer/MonadWriter
    (tell [_ entry] {:value nil :logs [entry]})))
