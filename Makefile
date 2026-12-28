EMACS ?= emacs
ORG_RELAY_DIR ?= ../org-relay
PLZ_DIR ?=
PACKAGE_LINT_DIR ?=
SELECTOR ?= t

SRC      = org-relay-vikunja.el
TEST_SRC = test/org-relay-vikunja-test.el

PLZ_FLAGS = $(if $(PLZ_DIR),-L "$(PLZ_DIR)",)

.PHONY: test lint check clean

test:
	$(EMACS) --batch -Q -L "$(ORG_RELAY_DIR)" -L "$(ORG_RELAY_DIR)/test" \
	  $(PLZ_FLAGS) -L . -L test \
	  -l org-relay-vikunja-test \
	  --eval '(ert-run-tests-batch-and-exit $(SELECTOR))'

lint: clean
	$(EMACS) --batch -Q -L "$(ORG_RELAY_DIR)" -L "$(ORG_RELAY_DIR)/test" \
	  $(PLZ_FLAGS) -L . -L test \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRC) $(TEST_SRC)
	@rm -f *.elc test/*.elc
	$(EMACS) --batch -Q \
	  --eval '(progn \
	            (require '\''checkdoc) \
	            (dolist (f '\''($(patsubst %,"%",$(SRC)))) \
	              (checkdoc-file f)) \
	            (dolist (name (list checkdoc-diagnostic-buffer "*Warnings*")) \
	              (when-let* ((buf (get-buffer name))) \
	                (with-current-buffer buf \
	                  (when (> (buffer-size) 0) \
	                    (princ (buffer-string)) \
	                    (kill-emacs 1))))))'
	@if [ -n "$(PACKAGE_LINT_DIR)" ]; then \
	  $(EMACS) --batch -Q -L "$(ORG_RELAY_DIR)" $(PLZ_FLAGS) \
	    -L "$(PACKAGE_LINT_DIR)" -l package -l package-lint \
	    --eval '(progn \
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
	                (dolist (file '\''($(patsubst %,"%",$(SRC)))) \
	                  (with-temp-buffer \
	                    (insert-file-contents (expand-file-name file) t) \
	                    (emacs-lisp-mode) \
	                    (let ((errs (package-lint-buffer))) \
	                      (when errs \
	                        (setq ok nil) \
	                        (pcase-dolist (`(,line ,col ,type ,msg) errs) \
	                          (message "%s:%d:%d: %s: %s" file line col type msg)))))) \
	                (kill-emacs (if ok 0 1))))'; \
	else \
	  echo "Skipping package-lint (set PACKAGE_LINT_DIR=/path/to/package-lint to run)."; \
	fi

check: lint test

clean:
	rm -f *.elc test/*.elc
