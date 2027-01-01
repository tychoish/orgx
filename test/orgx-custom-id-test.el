;;; orgx-custom-id-test.el --- Tests for orgx-custom-id.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'org)
(require 'orgx-custom-id)
(require 'orgx-maintenance)

(defmacro orgx-custom-id-test--with-org (text &rest body)
  "Run BODY in a temp `org-mode' buffer containing TEXT."
  (declare (indent 1))
  `(with-temp-buffer
     (let ((org-todo-keywords '((sequence "TODO" "|" "DONE")))
           (org-mode-hook nil))
       (org-mode)
       (insert ,text)
       (goto-char (point-min))
       ,@body)))

(ert-deftest orgx-custom-id-fill-mixed-and-idempotent-test ()
  (orgx-custom-id-test--with-org
   (concat "* Keep Me\n:PROPERTIES:\n:CUSTOM_ID: custom-keep\n:END:\n"
           "See [[#custom-keep][link]].\n"
           "* TODO First Task\n"
           "* TODO First Task\n"
           "** Child Heading With Many Words And Punctuation!! Extra Tail Here\n")
   (let ((assigned (orgx-fill-custom-ids)))
     (should (equal (mapcar #'cdr assigned)
                    '("first-task"
                      "first-task-2"
                      "child-heading-with-many-words-and-punctuation-ex")))
     (should (equal (org-entry-get (point-min) "CUSTOM_ID") "custom-keep"))
     (should (string-match-p "\\[\\[#custom-keep\\]\\[link\\]\\]" (buffer-string)))
     (should-not (orgx-fill-custom-ids)))))

(ert-deftest orgx-custom-id-avoids-existing-ids-and-respects-prefix-test ()
  (orgx-custom-id-test--with-org
   (concat "* Alpha\n:PROPERTIES:\n:ID: task-alpha\n:CUSTOM_ID: keep-alpha\n:END:\n"
           "* Alpha\n"
           "* Beta\n")
   (let ((assigned (orgx-fill-custom-ids :prefix "task-")))
     (should (equal assigned
                    '(("Alpha" . "task-alpha-2")
                      ("Beta" . "task-beta")))))))

(ert-deftest orgx-custom-id-dry-run-leaves-buffer-untouched-test ()
  (let ((text "* One\n* Two\n"))
    (orgx-custom-id-test--with-org text
      (let ((proposed (orgx-fill-custom-ids :dry-run t)))
        (should (equal proposed '(("One" . "one") ("Two" . "two"))))
        (should (equal (buffer-string) text))))))

(ert-deftest orgx-custom-id-scopes-and-filters-test ()
  (orgx-custom-id-test--with-org
   (concat "* Top\n** TODO Child A\n** Plain Child\n* Other\n** TODO Outside\n")
   (let ((assigned (orgx-fill-custom-ids :scope 'subtree :only-todo t)))
     (should (equal assigned '(("Child A" . "child-a")))))
   (let ((assigned (orgx-fill-custom-ids :level 1)))
     (should (equal assigned '(("Top" . "top") ("Other" . "other")))))))

(ert-deftest orgx-custom-id-region-scope-checks-whole-file-uniqueness-test ()
  (orgx-custom-id-test--with-org
   (concat "* Dup\n:PROPERTIES:\n:CUSTOM_ID: dup\n:END:\n* Dup\n")
   (goto-char (point-min))
   (forward-line 4)
   (let ((transient-mark-mode t))
     (set-mark (point))
     (goto-char (point-max))
     (let ((assigned (orgx-fill-custom-ids :scope 'region)))
       (should (equal assigned '(("Dup" . "dup-2"))))))))

(ert-deftest orgx-custom-id-no-duplicate-id-lint-findings-test ()
  (let ((f (make-temp-file "orgx-cid-" nil ".org"
                           "* A\n:PROPERTIES:\n:CUSTOM_ID: a\n:END:\n* A\n* A\n")))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect f)
            (let ((org-mode-hook nil))
              (org-mode))
            (orgx-fill-custom-ids)
            (save-buffer))
          (let* ((lint (orgx-lint-file f))
                 (dups (seq-filter (lambda (x) (equal (plist-get x :rule) "duplicate-id"))
                                   (append (plist-get lint :findings) nil))))
            (should (null dups))))
      (when-let* ((b (find-buffer-visiting f)))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b))
      (delete-file f))))

(ert-deftest orgx-set-heading-ids-targeted-and-safe-test ()
  (orgx-custom-id-test--with-org
   (concat "* TODO Alpha Task\n"
           "* TODO Beta Task\n"
           ":PROPERTIES:\n:ID: keep-beta\n:END:\n"
           "* TODO Dup\n* TODO Dup\n")
   (let ((res (orgx-set-heading-ids
               '((:heading "Alpha Task" :id "alpha-slug")
                 (:heading "Beta Task" :id "new-beta")))))
     (should (equal (plist-get (nth 0 res) :status) 'set))
     (should (equal (plist-get (nth 0 res) :id) "alpha-slug"))
     (should (equal (plist-get (nth 1 res) :status) 'existing))
     (should (equal (plist-get (nth 1 res) :id) "keep-beta")))
   (should-error (orgx-set-heading-ids '((:heading "Missing" :id "x")))
                 :type 'user-error)
   (should-error (orgx-set-heading-ids '((:heading "Dup" :id "dup-id")))
                 :type 'user-error)
   (should-error (orgx-set-heading-ids '((:heading "Alpha Task" :id "keep-beta"))
                                       :overwrite t)
                 :type 'user-error)
   (should-error (orgx-set-heading-ids '((:heading "Alpha Task" :id "bad\n:END:\n* Evil"))
                                       :overwrite t)
                 :type 'user-error)))

(ert-deftest orgx-set-heading-ids-in-file-dry-run-and-apply-test ()
  (let ((f (make-temp-file "orgx-sid-" nil ".org" "* TODO First\n* TODO Second\n")))
    (unwind-protect
        (progn
          (let ((dry (orgx-set-heading-ids-in-file
                      f '((:heading "First")) :dry-run t)))
            (should-not (plist-get dry :changed))
            (should (equal (plist-get (car (plist-get dry :results)) :id) "first")))
          (let ((applied (orgx-set-heading-ids-in-file
                          f '((:heading "First" :id "first-custom")))))
            (should (plist-get applied :changed))
            (should (equal (plist-get (car (plist-get applied :results)) :id)
                           "first-custom")))
          (with-temp-buffer
            (insert-file-contents f)
            (should (string-match-p ":ID:.*first-custom" (buffer-string)))
            (should-not (string-match-p ":ID:.*second" (buffer-string)))))
      (when-let* ((b (find-buffer-visiting f)))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b))
      (delete-file f))))

(provide 'orgx-custom-id-test)
;;; orgx-custom-id-test.el ends here
