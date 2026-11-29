;;; orgx-registration-test.el --- Focused integration regressions -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression coverage for orgx-registration-survives-settings-reset.

;;; Code:

(require 'ert)
(require 'orgx)
(require 'orgx-denote)
(require 'denote)

(ert-deftest orgx-registration-survives-settings-reset-test ()
  "Registration remains installed and restores reset settings."
  (let ((org-agenda-custom-commands nil)
        (org-capture-templates nil))
    (unwind-protect
        (progn
          (orgx--enable-advice)
          (orgx--setup-agenda-once)
          (orgx--setup-capture-once)
          (should (advice-member-p #'orgx--setup-agenda-once 'org-agenda))
          (should (advice-member-p #'orgx--setup-capture-once 'org-capture))
          (setq org-agenda-custom-commands '(("z" "User command" todo "")))
          (setq org-capture-templates nil)
          (orgx--setup-agenda-once)
          (orgx--setup-capture-once)
          (should (assoc "df" org-agenda-custom-commands))
          (should (assoc "z" org-agenda-custom-commands))
          (should (assoc "dn" org-capture-templates))
          (should (assoc "d" org-capture-templates))
          (let ((commands (copy-tree org-agenda-custom-commands))
                (templates (copy-tree org-capture-templates)))
            (orgx--setup-agenda-once)
            (orgx--setup-capture-once)
            (should (equal commands org-agenda-custom-commands))
            (should (equal templates org-capture-templates))))
      (orgx--disable-advice))
    (should-not (advice-member-p #'orgx--setup-agenda-once 'org-agenda))
    (should-not (advice-member-p #'orgx--setup-capture-once 'org-capture))))

(provide 'orgx-registration-test)
;;; orgx-registration-test.el ends here
