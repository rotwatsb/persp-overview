EMACS ?= emacs
STRAIGHT_BUILD ?= $(HOME)/lib/emacs.d/straight/build
LOAD_PATH = -L . $(foreach dir,$(wildcard $(STRAIGHT_BUILD)/*),-L $(dir))
FILES = persp-overview.el persp-overview-agent-shell.el persp-overview-vterm.el persp-overview-rexel.el

.PHONY: test compile checkdoc clean

test:
	$(EMACS) --batch -Q $(LOAD_PATH) \
		$(foreach file,$(wildcard tests/*-tests.el),--load $(file)) \
		-f ert-run-tests-batch-and-exit

compile:
	$(EMACS) --batch -Q $(LOAD_PATH) \
		--eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(FILES)

checkdoc:
	$(EMACS) --batch -Q $(LOAD_PATH) \
		--eval '(progn $(foreach file,$(FILES),(checkdoc-file "$(file)")))'

clean:
	rm -f *.elc
