;;; orgx-denote-view-test.el --- Focused integration regressions -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression coverage for orgx-denote-closed-todo-files.

;;; Code:

(require 'ert)
(require 'orgx)
(require 'orgx-denote)
(require 'denote)

(ert-deftest orgx-denote-closed-todo-files-test ()
  "Closed-note view includes unresolved TODOs and readable signatures."
  (let* ((directory (make-temp-file "orgx-closed-" t))
         (denote-directory directory)
         (closed (expand-file-name "20261129T100000==1a--closed__x.org" directory))
         (finished (expand-file-name "20261129T110000--finished__x.org" directory))
         (active (expand-file-name "20261129T120000--active.org" directory))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (org-agenda-custom-commands nil)
         (org-agenda-window-setup 'current-window))
    (unwind-protect
        (save-window-excursion
          (with-temp-file closed
            (insert "#+title: Closed note\n#+filetags: :x:\n* TODO Unresolved\n"))
          (with-temp-file finished
            (insert "#+title: Finished note\n#+filetags: :x:\n* DONE Resolved\n"))
          (with-temp-file active
            (insert "#+title: Active note\n* TODO Work\n"))
          (orgx-denote-setup-agenda-commands)
          (org-agenda nil "dz")
          (with-current-buffer org-agenda-buffer-name
            (should (string-match-p (regexp-quote "[1a] Closed note")
                                    (buffer-string)))
            (should-not (string-match-p "Finished note" (buffer-string)))
            (should-not (string-match-p "Active note" (buffer-string)))
            (goto-char (point-min))
            (search-forward "Closed note")
            (should (equal (marker-buffer (org-get-at-bol 'org-marker))
                           (get-file-buffer closed))))
          (with-current-buffer (find-file-noselect active)
            (goto-char (point-min))
            (insert "#+filetags: :x:\n")
            (save-buffer))
          (with-current-buffer (find-file-noselect closed)
            (goto-char (point-max))
            (org-back-to-heading)
            (let ((org-inhibit-logging t))
              (org-todo "DONE"))
            (save-buffer))
          (with-current-buffer org-agenda-buffer-name
            (org-agenda-redo)
            (should (string-match-p "Active note" (buffer-string)))
            (should-not (string-match-p "Closed note" (buffer-string)))))
      (seq-do (lambda (file)
                (when-let* ((buffer (get-file-buffer file)))
                  (kill-buffer buffer)))
              (list closed finished active))
      (delete-directory directory t))))

(provide 'orgx-denote-view-test)
;;; orgx-denote-view-test.el ends here
