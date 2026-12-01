EMACS ?= emacs
ELISP = xkb-mode.el
TEST = test/xkb-mode-tests.el

.PHONY: compile test lint package-lint clean

compile:
	$(EMACS) -Q --batch -L . -f batch-byte-compile $(ELISP)

test:
	$(EMACS) -Q --batch -L . -L test -l ert -l $(TEST) -f ert-run-tests-batch-and-exit

lint:
	$(EMACS) -Q --batch -L . --eval '(progn (require (quote checkdoc)) (checkdoc-file "$(ELISP)"))'

package-lint:
	$(EMACS) -Q --batch --eval '(progn (require (quote package)) (package-initialize))' -L . -l package-lint -f package-lint-batch-and-exit $(ELISP)

clean:
	rm -f *.elc test/*.elc
