(ns invoicer.billing
  (:require [invoicer.rates :as rates]))

(defn vat [country net]
  (* net (rates/vat-rate country)))

(defn invoice
  "Turn a parsed row into an invoice."
  [{:keys [id customer country net]}]
  (let [tax (vat country net)]
    (println "invoicing" id customer)
    {:id id :customer customer :net net :vat tax :total (+ net tax)}))
