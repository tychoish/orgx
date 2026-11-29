;;; orgx-todo-test.el --- TODO workflow tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Validate workflow keyword shortcuts and theme faces.

;;; Code:

(require 'ert)
(require 'orgx)

(ert-deftest orgx-todo-defaults-valid-test ()
  (should (orgx-validate-todo-keywords)))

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
    (should (equal (alist-get "ABANDONED" faces nil nil #'equal)
                   (alist-get "CANCELED" faces nil nil #'equal)))))

(provide 'orgx-todo-test)
;;; orgx-todo-test.el ends here
