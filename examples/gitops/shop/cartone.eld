;; The shop, as it is in a GitOps repository: data, that Cartone reads and does not evaluate.
;; Its version is beside it, in given.eld, which the pipeline writes; env and registry are of
;; the cluster, which defines them.

(define common
  (:grace 30 :resources ((cpu "100m") (memory "128Mi"))))

(define (service name version)
  (unit ,name
        :image ,(text registry "/shop/" name ":" version)
        :provides ((http http 8080))
        :requires ((db postgres (DB_HOST :host) (DB_PORT :port)))
        :probes ((readiness http "/ready"))
        ,@common))

(system (version)
  (box shop
       :provides ((www http :by public :hosts (,(case env ("prod" "shop.example") (else (text env ".shop.example"))))))
       :parts ((raw cloud :provides ((sql postgres 5432 ,(text "db." env ".example"))))
               ,(service 'web version))
       :wires (((cloud sql) (web db))
               ((web http) (self www)))))
