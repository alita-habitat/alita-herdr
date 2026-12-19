EMACS ?= emacs

PROJECT_ROOT := $(CURDIR)
SRC_ROOT := $(PROJECT_ROOT)/src
TEST_ROOT := $(PROJECT_ROOT)/test
FILE_TREE_PATH = $(if $(ALITA_FILE_TREE_SRC),-L "$(ALITA_FILE_TREE_SRC)")

ifneq ($(strip $(ALITA_FILE_TREE_SRC)),)
ifeq ($(shell test -r "$(ALITA_FILE_TREE_SRC)/alita-file-tree.el" && echo yes),)
$(error ALITA_FILE_TREE_SRC must point to the Alita File Tree source directory)
endif
endif

.PHONY: all check check-emacs test prepare-check prepare-ghostel test-cross-repo integration-e2e real-core file-tree-integration real-tty gui-acceptance compile contract-check clean

all: test compile contract-check

# Run in a disposable checkout (the hook supplies the staged snapshot).
check:
	+tools/check-phases "$(EMACS)" "$(MAKE)" EMACS="$(EMACS)"

check-emacs:
	tools/check-emacs "$(EMACS)"

prepare-check:
	env -u HERDR_TEST_OFFLINE "$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)/terminal-engine" \
		-l "$(TEST_ROOT)/fixtures/prepare-ghostel.el"

test: prepare-ghostel
	"$(EMACS)" -Q --batch $(FILE_TREE_PATH) \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-tests.el"

test-cross-repo:
	test -n "$(ALITA_FILE_TREE_SRC)" -a -n "$(HERDR_TEST_EMACS_CONFIG)" -a -r "$(HERDR_TEST_INSTALL_DOC)"
	$(MAKE) test

prepare-ghostel: clean
	"$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)/terminal-engine" \
		-l "$(TEST_ROOT)/fixtures/prepare-ghostel.el"

integration-e2e: prepare-ghostel
	command -v hc
	HERDR_TEST_PROFILE= HERDR_TEST_STRICT=1 HERDR_TEST_REQUIRED_COUNT=1 HERDR_TEST_SELECTOR='^herdr-test-app-real-core-ghostel-terminal-e2e$$' \
	"$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-tests.el"

# Public Core checks that run without the personal Emacs configuration.
real-core: prepare-ghostel
	command -v hc
	HERDR_TEST_PROFILE= HERDR_TEST_STRICT=1 HERDR_TEST_REQUIRED_COUNT=8 HERDR_TEST_SELECTOR='^herdr-test-\(transport-real-isolated-core-status\|app-real-core-ghostel-terminal-e2e\|app-real-core-sync-stall\|app-real-core-split-and-collect\|app-real-core-visible-reattach-keeps-input\|app-real-core-last-terminal-exit-.*\|package-vc-delete-and-reinstall\)$$' \
	"$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-tests.el"

# The file-tree tests that also work in batch, without personal configuration.
file-tree-integration: check-emacs
	test -n "$(ALITA_FILE_TREE_SRC)"
	HERDR_TEST_PROFILE=file-tree HERDR_TEST_REQUIRED_COUNT=29 \
	"$(EMACS)" -Q --batch $(FILE_TREE_PATH) \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-tests.el"

# Real TTY sub-suite: spawns `emacs -nw' under `expect' for real frames.
real-tty: check-emacs
	test -n "$(ALITA_FILE_TREE_SRC)"
	command -v expect
	HERDR_TEST_PROFILE=real-tty HERDR_TEST_REQUIRED_COUNT=2 \
	"$(EMACS)" -Q --batch $(FILE_TREE_PATH) \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-tests.el"

# Opt-in real GUI acceptance using the actual Alita Emacs configuration and
# an isolated Core.  Ordinary `make test' skips this test.
gui-acceptance:
	HERDR_GUI_ACCEPTANCE=1 \
	HERDR_TEST_SELECTOR='^herdr-test-gui-side-window-alita-acceptance$$' \
	"$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-tests.el"

compile: clean
	"$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/compile.el"

contract-check: clean
	"$(EMACS)" -Q --batch \
		-L "$(SRC_ROOT)" \
		-l "$(TEST_ROOT)/run-contract-check.el"

clean:
	find "$(SRC_ROOT)" "$(TEST_ROOT)" -name '*.elc' -delete
	find "$(SRC_ROOT)" "$(TEST_ROOT)" -name '*~' -delete
