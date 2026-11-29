EMACS ?= emacs
BATCH := $(EMACS) -Q --batch -L .

SRCS := git-proofread.el
TESTS := $(wildcard test/*-test.el)

.PHONY: all compile checkdoc test clean

all: compile checkdoc test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRCS)

checkdoc:
	$(BATCH) -l scripts/checkdoc.el $(SRCS)

test:
	$(BATCH) --eval '(setq load-prefer-newer t)' \
	  $(addprefix -l ,$(TESTS)) -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
