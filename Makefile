## Makefile

EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .
ELISP = ox-zenn.el ox-zenn-tests.el

.PHONY: all help build test lint clean

all: help

help:
	@printf '%s\n' \
	  'make build  Compile the exporter and tests' \
	  'make test   Compile and run the ERT suite' \
	  'make lint   Check Emacs Lisp documentation' \
	  'make clean  Remove compiled files'

build:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(ELISP)

test: build
	$(BATCH) -l ox-zenn-tests -f ert-run-tests-batch-and-exit

LINT_FORM = (let (failed) \
  (advice-add (quote checkdoc-error) :before (lambda (&rest _) (setq failed t))) \
  (mapc (function checkdoc-file) (list $(foreach file,$(ELISP),"$(file)"))) \
  (when failed (kill-emacs 1)))

lint:
	$(BATCH) -l checkdoc --eval '$(LINT_FORM)'

clean:
	$(RM) $(ELISP:.el=.elc)
