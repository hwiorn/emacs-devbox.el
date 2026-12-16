EMACS ?= emacs
FILES = devbox-backend.el devbox-env.el devbox-ui.el devbox-integrations.el devbox.el

.PHONY: all compile test clean

all: compile test

compile:
	$(EMACS) --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(FILES)

test:
	$(EMACS) --batch -L . -l test/devbox-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc
