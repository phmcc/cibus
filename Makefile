# Makefile for Cibus
#
# Tabularium is needed to compile and to test the package; TABULARIUM
# names its lisp/ directory, as in make test TABULARIUM=~/src/tabularium/lisp.

EMACS ?= emacs
MAKEINFO ?= makeinfo
TABULARIUM ?= ../tabularium/lisp

BATCH = $(EMACS) -Q --batch -L lisp -L $(TABULARIUM)

.PHONY: all compile test docs texi info html clean

all: compile test docs

compile:
	$(BATCH) --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile lisp/*.el

test:
	$(BATCH) -l test/cibus-ert.el -f ert-run-tests-batch-and-exit

docs: info html

texi: doc/cibus.texi

doc/cibus.texi: doc/manual.org
	$(EMACS) -Q --batch --eval "(progn (require (quote ox-texinfo)) (find-file \"doc/manual.org\") (with-current-buffer (find-file-noselect (org-texinfo-export-to-texinfo)) (delete-trailing-whitespace) (save-buffer)))"

info: doc/cibus.info

doc/cibus.info: doc/cibus.texi
	$(MAKEINFO) --no-split -o $@ $<

html: doc/cibus.texi
	$(MAKEINFO) --html -o doc/html $<

clean:
	rm -f lisp/*.elc doc/cibus.info
	rm -rf doc/html
