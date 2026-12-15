# Cartone

Sistemi per cablaggio, e Kubernetes come spolvero. Si scrive un sistema come parti con porte e
fili fra le porte; le risorse di Kubernetes sono ciò in cui lo si abbassa, un linguaggio
intermedio, e ciò che non va si dice nelle parole di ciò che si è scritto. È scritto in Emacs
Lisp sopra [Sinopia](https://github.com/avit-io/sinopia).

Il cartone è il disegno a grandezza naturale di un affresco; lo spolvero lo porta sul muro per
puntini, e il pittore li unisce. Qui i puntini sono le risorse, e chi li unisce sono i
controller.

```elisp
(cartone-box* 'shop
  :provides '((www http :hosts ("shop.example")))
  :parts (list (cartone-unit* 'pg :image "postgres:16"
                 :provides '((sql postgres 5432)))
               (cartone-unit* 'web :image "shop/web:1.4" :replicas 3
                 :provides '((http http 8080))
                 :requires '((pay http (PAY_URL (:text "http://" :host ":" :port)))))
               shop-payments)                       ; una scatola: api e worker, nascosti
  :wires '(((pg sql) (payments db))
           ((payments api) (web pay))
           ((web http) (self www))))
```

Un filo sbagliato si dice nel termine, con il rimedio:

```
-- no such part --------------------------------------------------- shop

In shop, this wire names a part that is not there:

    ((pgg sql) (payments db))

shop has no part pgg. Its parts are pg, web and payments.

Did you mean pg?

Mended, the wire is:

    ((pg sql) (payments db))
```

E anche ciò che risponde il cluster:

```
-- a unit that does not start ------------------------ shop/payments/api

The pods of Deployment/shop-payments/api, the unit shop/payments/api,
wait: CrashLoopBackOff.

The container starts and exits, again and again. What it reads at the
start, from its wires, is where to look first:

    DB_HOST, DB_PORT         from shop/pg, port sql (ConfigMap shop-payments/api-db)
```

## L'idea

Un sistema è un diagramma di cablaggio, e tutto il resto ne è una lettura.

1. **Metà delle risorse sono fili.** Service, NetworkPolicy, la ConfigMap che dice a chi chiede
   dove sta chi offre: nascono dai fili e dai bordi. Chi può parlare con chi non si configura, è
   il cablaggio, e una legge lo prova sulle NetworkPolicy generate.
2. **Ciò che non va si dice nel termine.** Un problema è un valore: dice dove, che cosa ha
   trovato e che cosa c'è invece; una causa dà un problema solo; quando il rimedio è uno, lo dà,
   e applicarlo ripara. Gli errori del cluster tornano al termine per la stessa strada: ogni
   risorsa nasce da un elemento solo.
3. **L'uscita è un piano.** Da un sistema all'altro si passa per strati fissi (confini,
   indirizzi, fili, carichi), e il piano dice chi riavviare perché un suo filo è cambiato.

Il disegno è in [docs/design.org](docs/design.org). Che cosa manca per sostituire un chart Helm è in
[docs/todo.org](docs/todo.org). Il libro, *Dal cartone al muro*, con gli
esempi valutati, è in [libro/](libro/README.org) e sul sito <https://avit-io.github.io/cartone/>;
che cosa scrivere, caso per caso, lo dice [la guida](libro/guida.org).

## I moduli

| modulo              | che cosa                                                           |
|---------------------|--------------------------------------------------------------------|
| `cartone`           | i termini, l'interfaccia, il fold, `cartone-inline`, `cartone-source` |
| `cartone-setting`   | ciò che un'unità vuole per sé, a schede: ambiente, risorse, probe, identità |
| `cartone-check`     | i problemi come valori, il loro testo, il rimedio                  |
| `cartone-world`     | come entra il mondo: gli host del sistema, gli ingressi del cluster |
| `cartone-graph`     | il grafo di un sistema                                             |
| `cartone-spolvero`  | le risorse per elementi, i limiti di Kubernetes, lift, raggiungibilità, YAML, Mermaid |
| `cartone-plan`      | il piano da un grafo a un altro                                    |
| `cartone-explain`   | ciò che dice il cluster, nelle parole del termine                  |
| `cartone-read`      | il file `cartone.eld`: un dato, letto e mai valutato               |
| `cartone-export`    | le risorse per chi le applica senza un piano                       |
| `cartone-command`   | il comando: `cartone render`, `cartone plan`                       |

## Provarlo

Serve Emacs 30.1 o più recente, e Sinopia clonato accanto. La CI lo prova su Emacs 31.1
(nixos-26.11).

```
make test       # le leggi, come test di ERT, e il libro aggiornato
make compile    # nessun avviso passa
make libro      # rivaluta gli esempi del libro
make site       # il libro come sito, in _build/cartone (i colori sono di ../ocra)
nix flake check # tutto, da zero
```

Con Nix, il flake dà un overlay che aggiunge `cartone` ai pacchetti di ogni Emacs:

```nix
inputs.cartone.url = "github:avit-io/cartone";
# nixpkgs.overlays = [ cartone.overlays.default ];
emacs.pkgs.withPackages (epkgs: [ epkgs.cartone ])
```

## In Argo CD

Nel repository GitOps si scrive un `cartone.eld`, e Argo CD chiama Cartone, che è un suo plugin: un
sidecar senza credenziali. Accanto stanno `given.eld`, la versione, che scrive la pipeline, e il file
del cluster, con ciò che è suo: gli ingressi, il registry, ciò che i sistemi hanno in comune. Come si
installa è in [docs/argocd.org](docs/argocd.org), un esempio in [examples/gitops](examples/gitops).

## Che cosa non c'è ancora

Cartone non parla con nessun cluster: con Argo CD non serve. Chi applica il piano, e porta indietro ciò che
il cluster risponde, è al bordo, e sarà un oggetto di [Concione](https://github.com/avit-io/concione).
Un'unità è un Deployment: dati e segreti sono fuori, come dice il disegno.

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): le somme e le leggi, su cui Cartone poggia.
- [Concione](https://github.com/avit-io/concione): messaggi a repository; il bordo di Cartone.
- [Ocra](https://github.com/avit-io/ocra): i colori del sito.
