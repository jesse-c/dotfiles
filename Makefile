EMACS ?= emacs
USER_DIR := home/dot_config/emacs/user
TEST_DIR := tests
ELISP_TESTS := $(sort $(wildcard $(TEST_DIR)/*-tests.el))
PYTHON_TESTS := $(wildcard $(TEST_DIR)/test_*.py)

.PHONY: test test-elisp test-python test-git-sync
test: test-python test-elisp ## Discover and run Python and Emacs Lisp tests

test-elisp: ## Run every tests/*-tests.el suite
	$(EMACS) -Q --batch \
	  --eval '(setq load-prefer-newer t native-comp-enable-subr-trampolines nil)' \
	  -L $(USER_DIR) -L $(TEST_DIR) -L $(TEST_DIR)/helpers \
	  $(foreach file,$(ELISP_TESTS),-l $(file)) \
	  -f ert-run-tests-batch-and-exit

test-python: ## Run every tests/test_*.py suite
ifneq ($(strip $(PYTHON_TESTS)),)
	PYTHONDONTWRITEBYTECODE=1 python3 -m unittest discover -s $(TEST_DIR) -p 'test_*.py' -v
endif

test-git-sync: test-python ## Compatibility alias for the Python tests
