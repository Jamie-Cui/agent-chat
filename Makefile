EMACS ?= emacs
ELPA_DIR ?= $(HOME)/.emacs.d/elpa
export ELPA_DIR

.PHONY: test compile lint coverage rebuild
test:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-test
compile:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-compile
lint:
	$(EMACS) -Q --batch -l tools/check.el -f package-check-lint
coverage:
	$(EMACS) -Q --batch -l tools/check.el -l tools/coverage.el -f package-coverage-run
rebuild:
	$(EMACS) -Q --batch -l tools/agent-chat-vc.el -f agent-chat-vc-rebuild
