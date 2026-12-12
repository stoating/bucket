(ns invoicer.notify)

(defn send-invoice!
  "Send an invoice through the mail API. Pretend HTTP call."
  [api-token {:keys [id total] :as invoice}]
  (println "POST https://mail.example.com/v1/send token=" api-token "invoice" id)
  (when (> total 10000)
    (throw (ex-info "rejected by mail api: amount needs manual approval" {:id id :total total})))
  {:sent id})
