EMACS ?= /opt/homebrew/bin/emacs
ELISP_DIR := elisp
# Elisp files to format and lint. Excludes third-party code (plugins/), and generated or data files
# (custom.el, tempel-snippets.el).
ELISP_FILES := init.el early-init.el packages.el themes/tangotango-theme.el \
	scripts/package-load-path.el scripts/reload.el \
	scripts/bench/mlm-bench-measure.el \
	$(wildcard $(ELISP_DIR)/*.el)

.PHONY: test
test: test-elisp test-js ## Run test-elisp and test-js

# Runs each test file in its own Emacs, in parallel.
.PHONY: test-elisp
test-elisp: ## Run the ERT tests in elisp/*-test.el
	@EMACS=$(EMACS) scripts/test-elisp.sh $(wildcard $(ELISP_DIR)/*-test.el)

# The diff-review tests cache git's answers between runs. This clears the cache, so they ask git
# everything again.
.PHONY: test-fresh
test-fresh: ## Run test-elisp without the diff-review tests' git cache
	rm -f var/dr-test-git-cache.eld
	$(MAKE) --no-print-directory test-elisp

.PHONY: test-js
test-js: ## Run the JS tests in scripts/tests
	deno run -A @philc/shoulda/run scripts/tests

# Byte-compiles the files in elisp/ (except the tests), and puts the .elc files next to them, so Emacs
# loads them as compiled code (and natively compiles them in the background), which is much faster
# than interpreting them. early-init.el sets `load-prefer-newer', so a .el edited since its .elc was
# compiled is loaded instead of the .elc. A file with compile warnings doesn't get a new .elc.
.PHONY: compile
compile: ## Byte-compile elisp/ (Emacs runs this at startup and on save)
	@EMACS=$(EMACS) scripts/compile-elisp.sh --install $(filter-out %-test.el,$(wildcard $(ELISP_DIR)/*.el))

# Loads FILES (default: those changed by the last commit) into the running Emacs servers, after
# compiling elisp/. RESET names stale defvars to reset, which it warns about. See scripts/reload.sh.
.PHONY: reload
reload: compile ## Load changed files into the running Emacs servers
	@scripts/reload.sh $(FILES)

# Benchmarks markdown-lite-mode at REV (default HEAD) against the working tree, on FILES, e.g.
# make bench FILES='notes/a.md notes/b.md', or without FILES on generated files. See
# scripts/bench/mlm-bench.js.
REV ?= HEAD
.PHONY: bench
bench: ## Benchmark markdown-lite-mode, e.g. make bench FILES='a.md b.md'
	@EMACS=$(EMACS) scripts/bench/mlm-bench.js $(REV) $(FILES)

# Reindents the elisp files and removes trailing whitespace.
.PHONY: fmt
fmt: ## Reindent the elisp files
	$(EMACS) -Q --batch -L $(ELISP_DIR) -l scripts/format-elisp.el -f format-elisp-batch $(ELISP_FILES)

# Formats everything: the elisp files, and everything else with dprint. Then lints the JS in
# scripts/, applying automatic fixes.
.PHONY: fix
fix: fmt ## Format everything, and lint the JS, applying automatic fixes
	dprint fmt
	deno lint --fix

# Runs all checks, and fails if any of them fail.
.PHONY: check
check: ## Run check-compile, check-regexps, and check-format
	@status=0; \
	$(MAKE) --no-print-directory check-compile || status=1; \
	$(MAKE) --no-print-directory check-regexps || status=1; \
	$(MAKE) --no-print-directory check-format || status=1; \
	exit $$status

# Checks that the files dprint formats are formatted, and lints the JS in scripts/, without changing
# any files.
.PHONY: check-format
check-format: ## Check formatting with dprint, and lint the JS
	dprint check
	deno lint

# Enables the git hooks in .githooks, e.g. the pre-push hook which runs `make check`.
.PHONY: hooks
hooks: ## Enable the git hooks in .githooks
	git config core.hooksPath .githooks

# Byte-compiles each elisp file in its own fresh Emacs, and fails on any warning. See
# scripts/compile-elisp.sh.
.PHONY: check-compile
check-compile: ## Byte-compile each elisp file, failing on any warning
	@EMACS=$(EMACS) scripts/compile-elisp.sh $(ELISP_FILES)

# Checks regular expressions for mistakes, using relint. relint is installed via `my-packages` in
# packages.el.
.PHONY: check-regexps
check-regexps: ## Lint regexps with relint
	$(EMACS) -Q --batch \
		-l scripts/package-load-path.el \
		--eval '(setq load-prefer-newer t)' \
		--eval "(unless (require 'relint nil t) (error \"relint isn't installed. Run make sync-packages\"))" \
		-f relint-batch $(ELISP_FILES)

# Package management. Packages are installed by straight.el, at the versions in package-lock.el. See
# packages.el and elisp/package-upgrade.el.
PACKAGES := $(EMACS) -Q --batch -l packages.el -L $(ELISP_DIR) -l package-upgrade

# Installs any missing packages, and checks out the versions in package-lock.el, e.g. after pulling
# a change to it.
.PHONY: sync-packages
sync-packages: ## Install missing packages, at the versions in package-lock.el
	$(PACKAGES) -f package-upgrade/sync

# Moves each package to its latest release (or newest commit, for those in `my-packages-at-head`),
# and records the new versions in package-lock.el.
.PHONY: upgrade-packages
upgrade-packages: ## Upgrade packages to their newest releases, and update package-lock.el
	$(PACKAGES) -f package-upgrade/upgrade-all

# Prints the version of each installed package.
.PHONY: package-versions
package-versions: ## Print the installed version of each package
	@$(PACKAGES) -f package-upgrade/print-versions

# Lists every target which has a "## description" after it.
.PHONY: help
help: ## List the targets and what they do
	@awk -F':.*## ' '/^[a-z-]+:.*## / {printf "  make %-17s %s\n", $$1, $$2}' $(MAKEFILE_LIST)
