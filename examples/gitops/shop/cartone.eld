;; The shop, as it is in a GitOps repository: data, that Cartone reads and does not evaluate.

(define common
  (:grace 30 :resources ((cpu "100m") (memory "128Mi"))))

(define (service name version)
  (unit ,name
        :image ,(text "registry.example/shop/" name ":" version)
        :provides ((http http 8080))
        :requires ((db postgres))
        :probes ((readiness http "/ready"))
        ,@common))

(system (env version)
  (box shop
       :provides ((www http :by public :hosts (,(case env ("prod" "shop.example") (else (text env ".shop.example"))))))
       :parts ((raw cloud :provides ((sql postgres 5432 ,(text "db." env ".example"))))
               ,(service 'web version))
       :wires (((cloud sql) (web db))
               ((web http) (self www)))))
