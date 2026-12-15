;; This cluster, as who runs it says it. It is not of the systems: they are the same on a
;; cluster that is not like this one.

;; What the systems on it see, and need not write again.
(define env "prod")
(define registry "registry.example")

;; How the world comes in.
(wall
 (public :namespace "ingress" :class "public" :tls t
         :annotations ((cert-manager.io/cluster-issuer "acme")))
 (private :namespace "ingress" :class "private"))
