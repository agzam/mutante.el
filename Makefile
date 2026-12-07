# Every emacs invocation sandboxes user-emacs-directory: neither -Q nor
# --batch relocates it, so stray runs would write into the real ~/.emacs.d
SANDBOX = $(CURDIR)/.sandbox
ELPA_DIR = $(CURDIR)/.elpa
MELPAZOID ?= $(HOME)/GitHub/riscy/melpazoid/melpazoid/melpazoid.el

SRCS = el-mutante.el el-mutante-mutate.el el-mutante-worker.el
TESTS = $(wildcard test/*-tests.el)
JOBS ?= 4

EMACS_BATCH = emacs -Q --batch --init-directory $(SANDBOX) \
	--eval "(when (and (featurep 'native-compile) (fboundp 'startup-redirect-eln-cache)) (startup-redirect-eln-cache \"$(SANDBOX)/eln-cache/\"))" \
	--eval "(setq load-prefer-newer t)" \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(require 'package)" \
	--eval "(add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\"))" \
	--eval "(package-initialize)"

.PHONY: help deps test mutate lint check-autoloads check-compile compile melpazoid clean

help:
	@echo "Available commands:"
	@echo "  make deps              Install dependencies (package-lint, pkg-info, buttercup)"
	@echo "  make test              Run the ERT suite"
	@echo "  make mutate            Run el-mutante on its own mutant maker"
	@echo "  make lint              package-lint and checkdoc the package files"
	@echo "  make compile           Byte-compile the package"
	@echo "  make check-autoloads   Generate and load autoloads"
	@echo "  make check-compile     Check for clean byte-compilation"
	@echo "  make melpazoid         Run melpazoid, the checks a MELPA reviewer runs"
	@echo "  make clean             Remove compiled files and the sandbox"

$(SANDBOX):
	@mkdir -p $(SANDBOX)

# Order-only: every batch run touches the sandbox, which must not make .elpa stale.
$(ELPA_DIR): | $(SANDBOX)
	@echo "Installing dependencies..."
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(package-install 'package-lint)" \
	--eval "(package-install 'pkg-info)" \
	--eval "(package-install 'buttercup)"

deps: $(ELPA_DIR)

test: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test --directory test/fixtures \
	$(foreach t,$(TESTS),-l $(t)) \
	-f ert-run-tests-batch-and-exit

mutate: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test --directory test/fixtures \
	-l el-mutante -f el-mutante-batch-and-exit --jobs $(JOBS) \
	--defuns 'el-mutante--\(walk\|path<\|update-in\|body-start\)' el-mutante-mutate.el -- $(TESTS)

lint: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . \
	--eval "(require 'package-lint)" \
	--eval "(setq package-lint-main-file \"el-mutante.el\")" \
	-f package-lint-batch-and-exit $(SRCS)
	@# Emacs 31 turned the verb check off by default; 29 and 30, and MELPA's
	@# reviewers, still run it
	@out=$$($(EMACS_BATCH) \
	--eval "(require 'checkdoc)" \
	--eval "(setq checkdoc-verb-check-experimental-flag t)" \
	--eval "(dolist (f '($(foreach f,$(SRCS),\"$(f)\"))) (with-current-buffer (find-file-noselect f) (check-parens)) (checkdoc-file f))" 2>&1); \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "checkdoc: clean"; fi

check-autoloads: | $(SANDBOX)
	@echo "Generating and loading autoloads..."
	rm -f el-mutante-autoloads.el
	$(EMACS_BATCH) \
	--eval "(require 'loaddefs-gen)" \
	--eval "(loaddefs-generate \"$(CURDIR)\" (expand-file-name \"el-mutante-autoloads.el\" \"$(CURDIR)\"))" \
	--eval "(load (expand-file-name \"el-mutante-autoloads.el\" \"$(CURDIR)\") nil 'nomessage)"

# A check, not a build: stale .elc files would shadow the sources in `make test`.
check-compile: check-autoloads $(ELPA_DIR)
	@echo "Checking byte-compilation..."
	@rm -f *.elc test/*.elc
	$(EMACS_BATCH) --directory . --directory test --directory test/fixtures \
	--eval "(setq byte-compile-error-on-warn t)" \
	-f batch-byte-compile $(SRCS) $(TESTS); \
	status=$$?; rm -f *.elc test/*.elc; exit $$status

compile: | $(SANDBOX)
	@echo "Byte-compiling package files..."
	$(EMACS_BATCH) --directory . -f batch-byte-compile $(SRCS)

melpazoid: $(ELPA_DIR)
	@test -f "$(MELPAZOID)" || { echo "no melpazoid at $(MELPAZOID)"; exit 1; }
	@# melpazoid resolves dependencies against (locate-user-emacs-file "elpa")
	@ln -sfn "$(ELPA_DIR)" "$(SANDBOX)/elpa"
	@# it checks every .el file beside the one it is pointed at: stage only the shipped ones
	@stage=$$(mktemp -d) && cp $(SRCS) $$stage/ && \
	out=$$(cd $$stage && PACKAGE_MAIN=el-mutante.el $(EMACS_BATCH) \
	--load="$(MELPAZOID)" 2>&1); \
	rm -rf $$stage; \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "melpazoid: clean"; fi

clean:
	@echo "Cleaning compiled files..."
	rm -f *.elc test/*.elc el-mutante-autoloads.el
	rm -rf $(ELPA_DIR) $(SANDBOX)
