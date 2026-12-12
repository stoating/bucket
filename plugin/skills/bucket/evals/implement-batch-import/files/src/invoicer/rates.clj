(ns invoicer.rates)

(def vat-rates {"DE" 0.19 "FR" 0.20 "NL" 0.21 "AT" 0.20})

(defn vat-rate
  "VAT rate for a country code; 0 outside the EU list."
  [country]
  (get vat-rates country 0))
