EMACS ?= emacs
ELPA_DIR ?= $(HOME)/.emacs.d/elpa
export ELPA_DIR

.PHONY: test compile lint coverage
test:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-test
compile:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-compile
lint:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-lint
coverage:
	$(EMACS) -Q --batch -l tools/check.el -l tools/coverage.el -f package-coverage-run
