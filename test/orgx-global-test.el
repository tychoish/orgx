;;; orgx-global-test.el --- Focused integration regressions -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression coverage for orgx-id-binding-local-only.

;;; Code:

(require 'ert)
(require 'orgx)

(ert-deftest orgx-global-warm-only-registers-capture-templates-test ()
  "Idle warming registers templates without running full Orgx setup."
  (let ((orgx-global-mode t)
        (orgx-global--initialized nil)
        (orgx-global--warm-timer t)
        registered)
    (cl-letf (((symbol-function 'orgx-global--ensure-setup)
               (lambda (&rest _) (ert-fail "Warm-up initialized Orgx")))
              ((symbol-function 'orgx-capture-register-templates)
               (lambda () (setq registered t))))
      (orgx-global--warm)
      (should registered)
      (should-not orgx-global--initialized)
      (should-not orgx-global--warm-timer))))

(ert-deftest orgx-capture-registration-initializes-unbound-templates-test ()
  "Registration persists templates when Org has not initialized its variable."
  (let ((org-capture-templates nil))
    (makunbound 'org-capture-templates)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _)
                 (ert-fail (format "Registration required %s" feature)))))
      (orgx-capture-register-templates)
      (should (boundp 'org-capture-templates))
      (should (assoc "tt" org-capture-templates))
      (should (assoc "jj" org-capture-templates))
      (let ((templates (copy-tree org-capture-templates)))
        (orgx-capture-register-templates)
        (should (equal templates org-capture-templates))))))

(ert-deftest orgx-capture-registration-preserves-user-templates-test ()
  "Lightweight registration preserves user templates and adds defaults once."
  (let ((org-capture-templates '(("tt" "Personal task" entry
                                (file "personal.org") "* TODO %?"))))
    (orgx-capture-register-templates)
    (should (equal (cadr (assoc "tt" org-capture-templates)) "Personal task"))
    (should (assoc "jj" org-capture-templates))
    (let ((templates (copy-tree org-capture-templates)))
      (orgx-capture-register-templates)
      (should (equal templates org-capture-templates)))))

(ert-deftest orgx-global-warm-does-not-require-org-libraries-test ()
  "Warm registration uses template data without requiring capture or agenda."
  (let ((orgx-global-mode t)
        (org-capture-templates nil))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _)
                 (ert-fail (format "Warm-up required %s" feature)))))
      (orgx-global--warm)
      (should (assoc "tt" org-capture-templates))
      (should (assoc "jj" org-capture-templates)))))

;; Ensure these are dynamically bound (special) so library code using
;; `set'/`add-to-list' on their value cells is observable from tests.
(defvar popper-reference-buffers)
(defvar some-var)

(ert-deftest orgx-id-binding-local-only-test ()
  "The ID command extends the local prefix without changing global bindings."
  (should (eq #'org-id-get-create (keymap-lookup orgx-mode-map "C-c o i")))
  (should-not (keymap-lookup orgx-global-mode-map "C-c o i"))
  (should (eq orgx-command-map (keymap-parent orgx-local-command-map)))
  (should (eq #'orgx-capture (keymap-lookup orgx-mode-map "C-c o j"))))

(ert-deftest orgx-global-capture-shell-binding-test ()
  "The capture shell toggle is bound globally by orgx itself."
  (should (eq #'orgx-capture-shell-toggle
              (keymap-lookup orgx-global-mode-map "M-o"))))

(ert-deftest orgx-global-managed-settings-merge-test ()
  "Merge-listed managed variables add to existing values instead of replacing."
  (let ((orgx-global-managed-settings '((popper-reference-buffers . (orgx-capture-shell-mode))))
        (orgx-global-merge-settings '(popper-reference-buffers))
        (popper-reference-buffers '(foo-mode)))
    (unwind-protect
        (progn
          (orgx-global--apply-settings)
          (should (equal popper-reference-buffers '(orgx-capture-shell-mode foo-mode)))
          (orgx-global--revert-settings)
          (should (equal popper-reference-buffers '(foo-mode))))
      (orgx-global--revert-settings))))

(ert-deftest orgx-global-managed-settings-overwrite-test ()
  "Variables not on the merge list keep the overwrite semantics."
  (let ((orgx-global-managed-settings '((some-var . (b))))
        (orgx-global-merge-settings nil)
        (some-var '(a)))
    (unwind-protect
        (progn
          (orgx-global--apply-settings)
          (should (equal some-var '(b)))
          (orgx-global--revert-settings)
          (should (equal some-var '(a))))
      (orgx-global--revert-settings))))

(provide 'orgx-global-test)
;;; orgx-global-test.el ends here
