;;; orgx-todo-test.el --- TODO workflow tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Validate workflow keyword shortcuts and theme faces.

;;; Code:

(require 'ert)
(require 'orgx)

(ert-deftest orgx-todo-defaults-valid-test ()
  "Default shortcuts are valid and Org classifies the states correctly."
  (should (orgx-validate-todo-keywords))
  (let ((org-todo-keywords orgx-todo-keywords)
        (org-mode-hook nil))
    (with-temp-buffer
      (org-mode)
      (should (seq-set-equal-p
               org-not-done-keywords
               '("TODO" "INPROGRESS" "BLOCKED" "HOLD"
                 "QUESTION" "CONSIDER" "MUST")
               #'equal))
      (should (seq-set-equal-p
               org-done-keywords
               '("DONE" "INCOMPLETE" "SKIPPED" "MOVED" "DELEGATED" "CANCELED"
                 "ANSWERED" "ACKNOWLEDGED" "REJECTED" "DISMISSED")
               #'equal))
      (should-not (member "ABANDONED" org-todo-keywords-1))
      (should-not (member "IGNORED" org-todo-keywords-1)))))

(ert-deftest orgx-todo-shared-terminal-states-test ()
  "Tasks and questions can end as INCOMPLETE, SKIPPED, MOVED, DELEGATED or CANCELED."
  (let ((org-mode-hook nil)
        (org-inhibit-logging t))
    (seq-do
     (lambda (initial)
       (let ((org-todo-keywords
              (seq-filter
               (lambda (sequence)
                 (member initial (org-remove-keyword-keys (cdr sequence))))
               orgx-todo-keywords)))
         (seq-do
          (lambda (terminal)
            (with-temp-buffer
              (org-mode)
              (insert "* " initial " Work\n")
              (goto-char (point-min))
              (should (equal initial (org-get-todo-state)))
              (should-not (org-entry-is-done-p))
              (org-todo terminal)
              (should (equal terminal (org-get-todo-state)))
              (should (org-entry-is-done-p))))
          '("INCOMPLETE" "SKIPPED" "MOVED" "DELEGATED" "CANCELED"))))
     '("TODO" "QUESTION"))))

(ert-deftest orgx-todo-duplicate-key-test ()
  (let ((problem
         (should-error
          (orgx-validate-todo-keywords
           '((sequence "TODO(t!)" "|" "DONE(d)")
             (sequence "TASK(t@/!)" "|" "FINISHED(f)")))
          :type 'user-error)))
    (should (string-match-p "t.*TODO.*TASK" (error-message-string problem)))))

(ert-deftest orgx-todo-duplicate-name-test ()
  (should
   (orgx-validate-todo-keywords
    '((sequence "TODO(t)" "|" "DONE(d)")
      (sequence "OTHER(o)" "|" "DONE(f!)")))))

(ert-deftest orgx-todo-shared-state-and-key-test ()
  (should
   (orgx-validate-todo-keywords
    '((sequence "TODO(t)" "|" "IGNORED(g!)")
      (sequence "QUESTION(q)" "|" "IGNORED(g!)")))))

(ert-deftest orgx-todo-shared-state-key-collision-test ()
  (should-error
   (orgx-validate-todo-keywords
    '((sequence "TODO(t)" "|" "IGNORED(g!)")
      (sequence "QUESTION(q)" "|" "IGNORED(g!)")
      (sequence "TASK(g)" "|" "DONE(d!)")))
   :type 'user-error))

(ert-deftest orgx-todo-logging-without-keys-test ()
  (should
   (orgx-validate-todo-keywords
    '((sequence "TODO(!)" "WAIT(@/!)" "|" "DONE")))))

(ert-deftest orgx-todo-type-and-case-sensitive-keys-test ()
  (should
   (orgx-validate-todo-keywords
    '((type "TODO(t)" "TASK(T@)" "|" "DONE(d!)")))))

(ert-deftest orgx-todo-faces-cover-workflow-test ()
  (let ((faces (orgx--default-todo-faces)))
    (seq-do
     (lambda (sequence)
       (seq-do
        (lambda (keyword)
          (unless (equal keyword "|")
            (should (assoc keyword faces))))
        (org-remove-keyword-keys (cdr sequence))))
     orgx-todo-keywords)
    (should (equal (alist-get "INCOMPLETE" faces nil nil #'equal)
                   (alist-get "DONE" faces nil nil #'equal)))
    (should (equal (alist-get "SKIPPED" faces nil nil #'equal)
                   (alist-get "CANCELED" faces nil nil #'equal)))
    (should-not (assoc "ABANDONED" faces))
    (should-not (assoc "IGNORED" faces))))

(provide 'orgx-todo-test)
;;; orgx-todo-test.el ends here

(ert-deftest orgx-todo-default-logging-test ()
  "Org logs a note for ANSWERED, INCOMPLETE, MOVED and DELEGATED by default."
  (let ((org-todo-keywords orgx-todo-keywords)
        (org-mode-hook nil))
    (with-temp-buffer
      (org-mode)
      (seq-do
       (lambda (state)
         (should (eq 'note (cadr (assoc state org-todo-log-states)))))
       '("ANSWERED" "INCOMPLETE" "MOVED" "DELEGATED")))))

(ert-deftest orgx-todo-invalid-logging-marker-test ()
  "A logging marker Org cannot parse is rejected, not silently ignored."
  (seq-do
   (lambda (keyword)
     (should-error
      (orgx-validate-todo-keywords
       `((sequence "QUESTION(q)" "|" ,keyword)))
      :type 'user-error))
   '("ANSWERED(a@!)" "ANSWERED(a!@)" "ANSWERED(a@@)" "ANSWERED(a@/)"
     "ANSWERED(a@!/!)")))

(ert-deftest orgx-todo-valid-logging-markers-test ()
  "Every marker form Org documents is accepted."
  (should
   (orgx-validate-todo-keywords
    '((sequence "TODO(t!)" "|" "A(a@)" "B(b/!)" "C(c@/!)" "D(d!/@)" "E(@)" "F")))))

(ert-deftest orgx-todo-keyword-helpers-test ()
  "Keyword helpers derive active/done sets and match expressions from config."
  (let ((org-not-done-keywords nil)
        (org-done-keywords nil)
        (orgx-todo-keywords '((sequence "OPEN(o)" "WIP(w)" "|" "SHIPPED(s)")
                              (sequence "ASK(a)" "|" "SHIPPED(s)" "DROPPED(x)"))))
    (should (equal (orgx-not-done-keywords) '("OPEN" "WIP" "ASK")))
    (should (equal (orgx-done-keywords) '("SHIPPED" "DROPPED")))
    (should (equal (orgx-todo-match-expr (orgx-not-done-keywords) "+" "-question")
                   "+TODO=\"OPEN\"-question|+TODO=\"WIP\"-question|+TODO=\"ASK\"-question"))
    (should (equal (orgx-todo-match-expr (orgx-done-keywords))
                   "TODO=\"SHIPPED\"|TODO=\"DROPPED\""))
    (should (equal (orgx-todo-match-expr (orgx-done-keywords) "-")
                   "-TODO=\"SHIPPED\"-TODO=\"DROPPED\""))
    (should (equal (orgx-done-state-match) "/SHIPPED|DROPPED")))
  (let ((org-not-done-keywords '("LIVE"))
        (org-done-keywords '("CLOSED")))
    (should (equal (orgx-not-done-keywords) '("LIVE")))
    (should (equal (orgx-done-keywords) '("CLOSED")))))
