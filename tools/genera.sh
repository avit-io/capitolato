#!/bin/sh
# genera.sh DOVE [SPECIFICA]: from a specification, by default that of the sample, its data and the
# tests of every translator, in DOVE/{go/leggi,haskell,elisp}.
set -eu
cd "$(dirname "$0")/.."
to="$1"
spec="${2:-campione/scorta.capitolato}"
mkdir -p "$to/go/leggi" "$to/haskell" "$to/elisp" _build
bin/capitolato "$spec" > "$to/scorta.json"
(cd traduttori/go && go build -o ../../_build/capitolato-go .)
ghc -v0 -outputdir _build/hs -o _build/capitolato-haskell traduttori/haskell/Main.hs
_build/capitolato-go -package leggi < "$to/scorta.json" > "$to/go/leggi/scorta.go"
_build/capitolato-haskell Leggi < "$to/scorta.json" > "$to/haskell/Leggi.hs"
"$EMACS" --batch -Q -l traduttori/elisp/capitolato-elisp.el -f capitolato-elisp-main scorta-leggi scorta \
  < "$to/scorta.json" > "$to/elisp/scorta-leggi.el"
