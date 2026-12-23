# Commands for working on the repository without Nix. With Nix: `nix flake check`.
#
#   make            the tests of Capitolato, the sample written again, and every translator tried
#   make campione   what is generated in campione/, written again
#   make site       the site, in _build/capitolato

EMACS   ?= emacs
# Each is a clone beside this one, or its folder: avit-io/bottega, avit-io/sinopia, avit-io/ocra,
# and flyingmutant/rapid at v1.2.0.
BOTTEGA ?= $(abspath ../bottega)
SINOPIA ?= $(abspath ../sinopia)
OCRA    ?= $(abspath ../ocra)
RAPID   ?= $(abspath ../rapid)
export EMACS BOTTEGA SINOPIA RAPID

all: compile test traduttori

# No warning is let through, and what is written is in the good parts.
compile:
	$(EMACS) --batch -Q -L $(BOTTEGA)/lisp -L $(SINOPIA)/lisp -L lisp -L campione/elisp \
	  --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile \
	  lisp/*.el traduttori/elisp/*.el campione/elisp/*.el; \
	  status=$$?; rm -f lisp/*.elc traduttori/elisp/*.elc campione/elisp/*.elc; exit $$status
	$(EMACS) --batch -Q -l $(SINOPIA)/tools/good-parts.el --eval \
	  '(let ((found (seq-mapcat (function sinopia-good-parts-check-file) command-line-args-left))) (princ (string-join found "\n")) (kill-emacs (if found 1 0)))' \
	  lisp/*.el traduttori/elisp/*.el campione/elisp/*.el

test:
	$(EMACS) --batch -Q -L $(BOTTEGA)/lisp -L lisp -l test/capitolato-test.el -l test/verita-test.el -f ert-run-tests-batch-and-exit

campione:
	tools/genera.sh campione

# The sample is what the translators write today, and each of them lets through the right program
# and none of the broken ones.
traduttori:
	tools/prova.sh

site:
	$(EMACS) --batch -Q -L $(OCRA)/lisp -l ocra-libro -f ocra-libro-batch sito _build/capitolato
	@echo "Open _build/capitolato/index.html"

.PHONY: all compile test campione traduttori site
