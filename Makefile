EMACS ?= emacs
SOURCES = tlog-mavlink.el tlog-mode.el

.PHONY: compile test clean

compile:
	$(EMACS) --batch -L . -f batch-byte-compile $(SOURCES)
	$(EMACS) --batch -L . --eval '(mapc (function native-compile) (list $(foreach f,$(SOURCES),"$(f)")))'

test:
	$(EMACS) --batch -L . -L test -l test/tlog-mavlink-test.el -l test/tlog-mode-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
