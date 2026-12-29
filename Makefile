EMACS ?= emacs
ORG_RELAY_DIR ?= ../org-relay
PLZ_DIR ?=
PACKAGE_LINT_DIR ?=
SELECTOR ?= t

SRC      = org-relay-vikunja.el
TEST_SRC = test/org-relay-vikunja-test.el

PLZ_FLAGS = $(if $(PLZ_DIR),-L "$(PLZ_DIR)",)

CHECKDOC_EVAL = \
  (progn \
    (require (quote checkdoc)) \
    (dolist (f (quote ($(patsubst %,"%",$(SRC))))) \
      (checkdoc-file f)) \
    (dolist (name (list checkdoc-diagnostic-buffer "*Warnings*")) \
      (let ((buf (get-buffer name))) \
        (when buf \
          (with-current-buffer buf \
            (when (> (buffer-size) 0) \
              (princ (buffer-string)) \
              (kill-emacs 1)))))))

PACKAGE_LINT_EVAL = \
  (progn \
    (package-initialize) \
    (dolist (f (list (expand-file-name "org-relay.el" "$(ORG_RELAY_DIR)") \
                     $(if $(PLZ_DIR),(expand-file-name "plz.el" "$(PLZ_DIR)"),nil))) \
      (when (and f (file-exists-p f)) \
        (with-temp-buffer \
          (insert-file-contents f) \
          (let ((desc (package-buffer-info))) \
            (push (list (package-desc-name desc) desc) package-alist))))) \
    (setq package-lint-main-file "org-relay-vikunja.el") \
    (let ((ok t)) \
      (dolist (file (quote ($(patsubst %,"%",$(SRC))))) \
        (with-temp-buffer \
          (insert-file-contents (expand-file-name file) t) \
          (emacs-lisp-mode) \
          (let ((errs (package-lint-buffer))) \
            (when errs \
              (setq ok nil) \
              (dolist (err errs) \
                (message "%s:%d:%d: %s: %s" \
                         file (nth 0 err) (nth 1 err) (nth 2 err) (nth 3 err))))))) \
      (kill-emacs (if ok 0 1))))

.PHONY: test compile checkdoc package-lint lint check clean

test:
	$(EMACS) --batch -Q -L "$(ORG_RELAY_DIR)" -L "$(ORG_RELAY_DIR)/test" \
	  $(PLZ_FLAGS) -L . -L test \
	  -l org-relay-vikunja-test \
	  --eval '(ert-run-tests-batch-and-exit $(SELECTOR))'

compile: clean
	$(EMACS) --batch -Q -L "$(ORG_RELAY_DIR)" -L "$(ORG_RELAY_DIR)/test" \
	  $(PLZ_FLAGS) -L . -L test \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRC) $(TEST_SRC)
	@rm -f *.elc test/*.elc

checkdoc:
	$(EMACS) --batch -Q --eval '$(CHECKDOC_EVAL)'

package-lint:
	@if [ -n "$(PACKAGE_LINT_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(ORG_RELAY_DIR)" $(PLZ_FLAGS) \
	    -L "$(PACKAGE_LINT_DIR)" -l package -l package-lint \
	    --eval '$(PACKAGE_LINT_EVAL)'; \
	else \
	  echo "Skipping package-lint (set PACKAGE_LINT_DIR=/path/to/package-lint to run)."; \
	fi

lint: compile checkdoc package-lint

check: lint test

clean:
	rm -f *.elc test/*.elc
