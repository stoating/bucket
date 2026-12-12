(ns invoicer.billing-test
  (:require [clojure.test :refer [deftest is]]
            [invoicer.billing :as billing]))

(deftest invoice-adds-vat
  (is (= 119.0 (:total (billing/invoice {:id 1 :customer "Acme" :country "DE" :net 100.0})))))
