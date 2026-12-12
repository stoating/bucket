(ns invoicer.main
  (:require [invoicer.csv :as csv]
            [invoicer.billing :as billing]
            [invoicer.notify :as notify]))

(defn run [path token]
  (doseq [line (csv/read-rows path)]
    (let [row (csv/parse-row line)
          inv (billing/invoice row)]
      (notify/send-invoice! token inv)))
  (println "import done"))

(defn -main [& [path]]
  (try
    (run (or path "resources/sample.csv") (or (System/getenv "MAIL_TOKEN") "tok_live_5f3a9c"))
    (catch Exception e
      (println "import failed:" (ex-message e))
      (System/exit 1))))
