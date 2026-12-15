;;; cartone-shop.el --- The shop of the book, in two versions  -*- lexical-binding: t; -*-

(require 'cartone)

(defconst shop-payments
  (cartone-box*
   'payments
   :requires '((db postgres))
   :provides '((api http))
   :parts (list (cartone-unit* 'api :image "pay/api:2.1" :replicas 2
                               :provides '((http http 8080))
                               :requires '((db postgres (DB_HOST :host) (DB_PORT :port))))
                (cartone-unit* 'worker :image "pay/worker:2.1"
                               :requires '((db postgres (DB_HOST :host) (DB_PORT :port)))))
   :wires '(((self db) (api db))
            ((self db) (worker db))
            ((api http) (self api))))
  "Payments: an api and a worker on one database, which it does not own.
Only the api is seen from outside.")

(defconst shop-v1
  (cartone-box*
   'shop
   :provides '((www http :hosts ("shop.example")))
   :parts (list (cartone-unit* 'pg :image "postgres:16"
                               :provides '((sql postgres 5432)))
                (cartone-unit* 'web :image "shop/web:1.4" :replicas 3
                               :provides '((http http 8080))
                               :requires '((pay http (PAY_URL (:text "http://" :host ":" :port)))))
                shop-payments)
   :wires '(((pg sql) (payments db))
            ((payments api) (web pay))
            ((web http) (self www))))
  "The shop: a web front, payments behind it, one postgres.")

(defconst shop-v2
  (cartone-box*
   'shop
   :provides '((www http :hosts ("shop.example")))
   :parts (list (cartone-unit* 'pg :image "postgres:16"
                               :provides '((sql postgres 5432)))
                (cartone-unit* 'pgpay :image "postgres:16"
                               :provides '((sql postgres 5432)))
                (cartone-unit* 'web :image "shop/web:1.4" :replicas 3
                               :provides '((http http 8080))
                               :requires '((pay http (PAY_URL (:text "http://" :host ":" :port)))))
                shop-payments)
   :wires '(((pgpay sql) (payments db))
            ((payments api) (web pay))
            ((web http) (self www))))
  "The shop, with payments moved to a database of its own.
The box of payments is the same value: only one wire changed.")

(provide 'cartone-shop)
;;; cartone-shop.el ends here
