# Capitolato

Leggi scritte una volta, come `claim`, e provate nel linguaggio di chi le deve rispettare.

Il capitolato è il documento in cui chi commissiona un'opera dice che cosa deve essere, non come si
fa. Qui chi commissiona sei tu, e chi fa l'opera è sempre più spesso un agente.

```racket
(claim Scorta Type)
(claim Nome Type)

(claim metti  (→ Scorta Nome Nat Scorta))
(claim quanto (→ Scorta Nome Nat))

(claim mettere-lascia-gli-altri
  (Π ((scorta Scorta) (nome Nome) (altro Nome) (quantità Nat))
    (→ (¬ (≡ nome altro))
       (≡ (quanto (metti scorta nome quantità) altro)
          (quanto scorta altro)))))
```

- **Si legge**: ogni nome ha un `claim`, o lo lega un `Π` o un `Σ` con il tipo accanto.
- **Si dice con le parole di Bottega**: per ogni, esiste, se, non, e, o.
- **Si controlla**: [Bottega](https://github.com/avit-io/bottega) dice se la legge ha senso, alla riga giusta.
- **Si prova**: un traduttore ne fa test per il framework che usi già, e quelli cercano un caso che la
  smentisca. Non è una dimostrazione: è non essere riusciti a falsificarla.
- **Non tocca il dominio**: `Scorta` e `Nome` sono i tipi del tuo modello, fatti come vuoi tu.

La specifica può stare in un file suo, o **dentro il disegno del progetto**, scritto in Org: la frase, e
sotto il `claim`, in un blocco `capitolato`.

Per scrivere la prima: [Cominciare](https://avit-io.github.io/capitolato/01-cominciare.html), da lobby
boy a Palladio in sette passi. Il [sito](https://avit-io.github.io/capitolato/) ha anche le regole, come
si traduce, dove sta rispetto a user story e Gherkin, e su quali principi regge. Il disegno è in [docs/design.org](docs/design.org).

## Provarlo

```sh
nix run github:avit-io/capitolato -- campione/scorta.capitolato     # la specifica, come JSON
nix run github:avit-io/capitolato -- sito/01-cominciare.org         # quella dentro un file Org
```

Con `nix run github:avit-io/capitolato#elisp -- disegno.org mie-leggi mie` escono i test in Emacs Lisp.

Senza Nix servono Emacs e un clone di Bottega accanto a questo: `bin/capitolato campione/scorta.capitolato`.

## Che cosa c'è

| | |
|---|---|
| `lisp/` | legge una specifica, la fa controllare a Bottega, e la dà come JSON |
| `traduttori/` | dal JSON ai test: Go con rapid, Haskell con Hedgehog, Emacs Lisp con [Sinopia](https://github.com/avit-io/sinopia) |
| `campione/` | una specifica, e in ogni linguaggio un programma giusto e altri rotti apposta |
| `sito/`, `docs/` | il sito, e il disegno |
| `.agents/skills/capitolato/` | la skill per un agente: come propone i `claim`, e come scrive codice che li rispetta |

Un altro repository prende la skill con [Taccuino](https://github.com/avit-io/taccuino):
`from.capitolato = capitolato.lib.skills.capitolato;`.

Un traduttore è del progetto che lo usa: quelli qui si prendono e si cambiano. Un progetto ne scrive uno
in qualunque linguaggio, perché da questa parte c'è solo JSON.

`make` prova tutto, `nix flake check` lo fa alle revisioni fissate.
