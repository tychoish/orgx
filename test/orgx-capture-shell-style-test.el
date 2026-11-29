;;; orgx-capture-shell-style-test.el --- Focused integration regressions -*- lexical-binding: t; -*-

;;; Commentary:
;; Regression coverage for orgx-capture-shell-submitted-input-style.

;;; Code:

(require 'ert)
(require 'orgx-capture-shell)

(ert-deftest orgx-capture-shell-submitted-input-style-test ()
  "Only submitted input receives the configured face, including multiline."
  (seq-do
   (lambda (style)
     (with-temp-buffer
       (let ((orgx-capture-shell-submitted-input-style style)
             (orgx-capture-shell-enable-abbrev nil)
             (orgx-capture-shell-enable-flyspell nil))
         (orgx-capture-shell-mode)
         (orgx-capture-shell--ensure-process (current-buffer))
         (unwind-protect
             (progn
               (comint-output-filter (get-buffer-process (current-buffer)) "prompt> ")
               (goto-char (point-max))
               (insert "/help\nmultiline")
               (should-not (get-text-property (1- (point)) 'font-lock-face))
               (comint-send-input)
               (should (eq (get-text-property comint-last-input-start 'font-lock-face)
                           (pcase style
                             ('bold 'bold)
                             ('italic 'italic)
                             ('dim 'shadow))))
               (should (eq (get-text-property (- comint-last-input-end 2) 'font-lock-face)
                           (get-text-property comint-last-input-start 'font-lock-face)))
               (should-not (eq (get-text-property (1- (point-max)) 'font-lock-face)
                               (pcase style
                                 ('bold 'bold)
                                 ('italic 'italic)
                                 ('dim 'shadow)
                                 ('plain 'default)))))
           (delete-process (get-buffer-process (current-buffer)))))))
   '(bold italic dim plain)))

(provide 'orgx-capture-shell-style-test)
;;; orgx-capture-shell-style-test.el ends here
