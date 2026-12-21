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

(ert-deftest orgx-global-agenda-view-triggers-denote-setup-test ()
  "Invoking `orgx-agenda-view' prepares Denote agenda commands."
  (let ((was-on (bound-and-true-p orgx-global-mode))
        (orgx-global-mode nil)
        (orgx-global--initialized nil)
        (orgx-global-warm-delay nil)
        (org-agenda-custom-commands nil)
        (prompted-candidates nil))
    (unwind-protect
        (cl-letf (((symbol-function 'orgx-global--ensure-setup)
                   (lambda () (setq orgx-global--initialized t)))
                  ((symbol-function 'orgx--setup-modules-once) #'ignore)
                  ((symbol-function 'orgx-denote-setup-agenda-commands)
                   (lambda ()
                     (setq org-agenda-custom-commands
                           '(("da" "Denote Agenda" todo "")))))
                  ((symbol-function 'annotated-completing-read)
                   (lambda (table &rest _)
                     (setq prompted-candidates (mapcar #'car table))
                     (cddr (car table))))
                  ((symbol-function 'org-agenda) #'ignore))
          (orgx-global-mode 1)
          (orgx-agenda-view)
          (should (seq-some (lambda (c) (string-prefix-p "da:" c))
                            prompted-candidates)))
      (orgx-global-mode -1)
      (when was-on
        (orgx-global-mode 1)))))

(ert-deftest orgx-color-uses-color-function-test ()
  "Use `orgx-color-function' when configured, before Modus or fallback."
  (let ((orgx-color-function (lambda (name)
                               (when (eq name 'red) "#a60000")))
        modus-calls)
    (cl-letf (((symbol-function 'modus-themes-get-color-value)
               (lambda (name &rest _)
                 (push name modus-calls)
                 nil)))
      (should (equal (orgx-color 'red "red") "#a60000"))
      (should-not modus-calls)
      (should (equal (orgx-color 'unknown "dim gray") "dim gray"))
      (should (equal modus-calls '(unknown))))))

(ert-deftest orgx-first-org-buffer-gets-managed-todo-keywords-test ()
  "The Org buffer that triggers setup is parsed with the managed keywords.
Org parses keywords inside `org-mode', before `org-mode-hook' runs, so
the first buffer would otherwise keep the default TODO and DONE."
  (let ((orgx-global-mode t)
        (orgx-global--initialized nil)
        (orgx--setup-done nil)
        (orgx-global--saved-settings nil)
        (org-todo-keywords '((sequence "TODO" "|" "DONE")))
        (org-mode-hook nil))
    (cl-letf (((symbol-function 'orgx--setup-babel-once) #'ignore)
              ((symbol-function 'orgx--setup-modules-once) #'ignore)
              ((symbol-function 'orgx-mode-turn-on) #'ignore))
      (add-hook 'org-mode-hook #'orgx-global--org-mode-setup)
      (unwind-protect
          (progn
            (with-temp-buffer
              (org-mode)
              (should (member "INPROGRESS" org-todo-keywords-1))
              (should (member "QUESTION" org-todo-keywords-1)))
            (with-temp-buffer
              (org-mode)
              (should (member "INPROGRESS" org-todo-keywords-1))))
        (orgx-global--revert-settings)))))

(ert-deftest orgx-setup-refreshes-already-open-org-buffers-test ()
  "Org buffers opened before setup are re-parsed with the managed keywords."
  (let ((orgx-global-mode t)
        (orgx-global--initialized nil)
        (orgx--setup-done nil)
        (orgx-global--saved-settings nil)
        (org-todo-keywords '((sequence "TODO" "|" "DONE")))
        (org-mode-hook nil)
        (early (generate-new-buffer " *orgx-early*"))
        (text (generate-new-buffer " *orgx-text*")))
    (unwind-protect
        (progn
          (with-current-buffer early (org-mode))
          (should-not (member "INPROGRESS"
                              (buffer-local-value 'org-todo-keywords-1 early)))
          (cl-letf (((symbol-function 'orgx-setup)
                     (lambda ()
                       (orgx-global--apply-settings)
                       (setq orgx--setup-done t))))
            (orgx-global--ensure-setup))
          (should (member "INPROGRESS"
                          (buffer-local-value 'org-todo-keywords-1 early)))
          (should (member "QUESTION"
                          (buffer-local-value 'org-todo-keywords-1 early)))
          (should-not (local-variable-p 'org-todo-keywords-1 text)))
      (orgx-global--revert-settings)
      (kill-buffer early)
      (kill-buffer text))))

(provide 'orgx-global-test)
;;; orgx-global-test.el ends here
