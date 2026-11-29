;;; orgx-global-test.el --- Focused integration regressions -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression coverage for orgx-id-binding-local-only.

;;; Code:

(require 'ert)
(require 'orgx)

(ert-deftest orgx-id-binding-local-only-test ()
  "The ID command extends the local prefix without changing global bindings."
  (should (eq #'org-id-get-create (keymap-lookup orgx-mode-map "C-c o i")))
  (should-not (keymap-lookup orgx-global-mode-map "C-c o i"))
  (should (eq orgx-command-map (keymap-parent orgx-local-command-map)))
  (should (eq #'orgx-capture (keymap-lookup orgx-mode-map "C-c o j"))))

(provide 'orgx-global-test)
;;; orgx-global-test.el ends here
