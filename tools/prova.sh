#!/bin/sh
# Is what is generated in campione/ what the translators write today?  Does the right program pass,
# and does each of the broken ones fail, in every language, by the law that is about it?
set -eu
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8 GOFLAGS=-mod=mod GOPROXY=off GOTOOLCHAIN=local
work="$(pwd)/_build/prova"
rm -rf "$work"

tools/genera.sh "$work/campione"
for file in scorta.json go/leggi/scorta.go haskell/Leggi.hs elisp/scorta-leggi.el; do
  diff -u "campione/$file" "$work/campione/$file" || { echo "campione/$file is not what is written today: make campione"; exit 1; }
done
# Whatever the language of who runs it.
LC_ALL=C bin/capitolato campione/scorta.capitolato | cmp - campione/scorta.json
LC_ALL=C "$EMACS" --batch -Q -l traduttori/elisp/capitolato-elisp.el -f capitolato-elisp-main scorta-leggi scorta \
  < campione/scorta.json | cmp - campione/elisp/scorta-leggi.el
BOTTEGA="${BOTTEGA:-../bottega}" bin/capitolato-elisp campione/scorta.capitolato scorta-leggi scorta | cmp - campione/elisp/scorta-leggi.el
echo "campione: what is generated is current"

# A program of each language, that leaves with 0 if every law holds.
rm -rf "$work/campione"
cp -r campione "$work/"
(cd "$work/campione/go" && go mod edit -replace "pgregory.net/rapid=$RAPID" && go vet ./... && go test -c -o "$work/go.bin" .)
printf '#!/bin/sh\nexec "%s" -rapid.nofailfile\n' "$work/go.bin" > "$work/go.test"
chmod +x "$work/go.test"
ghc -v0 -Wall -Werror=missing-fields -i"$work/campione/haskell" -outputdir "$work/hs" -o "$work/haskell.test" "$work/campione/haskell/Magazzino.hs"
cat > "$work/elisp.test" <<EOF
#!/bin/sh
exec "$EMACS" --batch -Q -L "$SINOPIA/lisp" -L "$work/campione/elisp" -l magazzino-test -f ert-run-tests-batch-and-exit
EOF
chmod +x "$work/elisp.test"

try() { # LANGUAGE BROKEN LAW: without BROKEN it passes; with it, it fails, and says LAW.
  if ROTTO="$2" "$work/$1.test" > "$work/out" 2>&1; then said=0; else said=1; fi
  if [ -z "$2" ]; then
    [ $said = 0 ] || { cat "$work/out"; echo "$1: the right program does not pass"; exit 1; }
  else
    [ $said = 1 ] || { echo "$1: $2 passes"; exit 1; }
    # The laws that hold are printed too: this one is among those that do not, or that gave up.
    grep -Eq "(--- FAIL|✗|⚐|FAILED).*$3" "$work/out" || { cat "$work/out"; echo "$1: $2 does not fail by $3"; exit 1; }
  fi
}
for language in go haskell elisp; do
  try $language ""
  try $language dimentica    mettere-lascia-gli-altri
  try $language non-toglie   tolto-è-zero
  try $language toglie-tutto togliere-lascia-gli-altri
  try $language sostituisce  caricare-somma
  try $language mai          messo-è-presente
  # What a law says that there is, the project gives: it does not help a program that is broken.
  try $language mai          se-non-è-vuota-qualcosa-c-è
  try $language mai          una-con-due-cose/2
  try $language sempre       in-una-nuova-non-c-è-niente
  try $language mai-vuota    se-niente-c-è-è-vuota
  # Of two things in one law, it says which.
  try $language non-toglie   togliere-toglie-solo-quello/1
  try $language toglie-tutto togliere-toglie-solo-quello/2
  # Lists: the order of what is to be done, what is in one, and how long it is.
  try $language al-contrario  se-manca-si-avvisa-e-poi-si-ordina
  try $language salta-uno     chi-c-è-è-in-elenco
  try $language salta-uno     un-nome-nuovo-allunga-l-elenco
  try $language solo-il-primo in-due-volte-è-lo-stesso
  # The program is right, and what is given is not; or no case is one of which the law speaks.
  try $language nome-sbagliato se-non-è-vuota-qualcosa-c-è
  try $language casi-poveri    tolto-è-zero
  try $language casi-poveri    togliere-toglie-solo-quello/2
  echo "$language: the right program passes, and what is broken on purpose does not"
done

# Names that a language wants for itself, laws without types, values of the model compared, every
# word that a law is said with, lists: what is written is at least a program.
# And so are the specifications of the site, read out of their pages.
for file in test/nomi.capitolato test/uguali.capitolato test/parole.capitolato \
  test/liste.capitolato \
  sito/01-cominciare.org sito/02-regole.org; do
  spec="$(basename "${file%.*}")"
  there="$work/$spec"
  tools/genera.sh "$there" "$file"
  cp campione/go/go.mod "$there/go/"
  (cd "$there/go" && go mod edit -replace "pgregory.net/rapid=$RAPID" && go vet ./...)
  ghc -v0 -Wall -fno-code "$there/haskell/Leggi.hs"
  "$EMACS" --batch -Q -L "$SINOPIA/lisp" --eval '(setq byte-compile-error-on-warn t)' \
    -f batch-byte-compile "$there/elisp/scorta-leggi.el"
  echo "$spec: a program in every language"
done
