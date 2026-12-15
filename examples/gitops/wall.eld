;; How the world comes into this cluster. It is of the cluster, and not of the systems.
(wall
 (public :namespace "ingress" :class "public" :tls t
         :annotations ((cert-manager.io/cluster-issuer "acme")))
 (private :namespace "ingress" :class "private"))
