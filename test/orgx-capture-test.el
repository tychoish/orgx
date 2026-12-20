;;; orgx-capture-test.el --- Tests for orgx-capture.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Capture builders, registration, and integration regression tests.

;;; Code:

(require 'ert)
(require 'org)
(require 'org-capture)
(require 'orgx-capture)
(require 'orgx)

(ert-deftest orgx-standard-capture-templates-test ()
  "Test generating standard capture template categories."
  (let ((org-capture-templates nil)
        (org-directory "/tmp/org")
        (orgx-capture-default-tasks-file "planner.org")
        (orgx-capture-default-notes-file "records.org")
        (orgx-capture-default-journal-file "journal.org"))
    (orgx-capture-reset-templates)
    (should (assoc "t" org-capture-templates))
    (should (assoc "j" org-capture-templates))
    (should (assoc "n" org-capture-templates))
    (should (assoc "a" org-capture-templates))
    (should (string-equal (nth 1 (assoc "t" org-capture-templates)) "tasks"))
    (should (string-equal (nth 1 (assoc "j" org-capture-templates)) "journal"))))

(ert-deftest orgx-capture-setup-standard-templates-test ()
  "Test installing full standard template hierarchy."
  (let ((org-capture-templates nil)
        (org-directory "/tmp/org")
        (orgx-capture-default-tasks-file "/tmp/org/planner.org")
        (orgx-capture-default-notes-file "/tmp/org/records.org")
        (orgx-capture-default-journal-file "/tmp/org/journal.org")
        (orgx-capture-default-agent-file "/tmp/org/agentic.org"))
    (orgx-capture-setup-standard-templates)
    ;; Check that note, journal, and task templates were registered
    (should (assoc "nn" org-capture-templates))
    (should (assoc "jj" org-capture-templates))
    (should (assoc "tt" org-capture-templates))
    (should (equal (nth 3 (assoc "att" org-capture-templates))
                   '(file+headline "/tmp/org/agentic.org" "Tasks")))
    ;; Group header placeholders must exist so org-capture can nest the
    ;; multi-character keys under their prefix in the selection menu.
    (should (equal (assoc "t" org-capture-templates) '("t" "tasks")))
    (should (equal (assoc "j" org-capture-templates) '("j" "journal")))
    (should (equal (assoc "n" org-capture-templates) '("n" "notes")))
    (should (equal (assoc "a" org-capture-templates) '("a" "agent")))))

(ert-deftest orgx-capture-agent-roles-share-file-by-default-test ()
  "Unset role destinations follow the main agent file, including renames."
  (let ((org-capture-templates nil)
        (orgx-capture--registered-templates nil)
        (org-agenda-files nil)
        (org-directory "/tmp/org")
        (orgx-capture-default-agent-file "shared.org")
        (orgx-capture-default-agent-planning-file nil)
        (orgx-capture-default-agent-plans-file nil))
    (orgx-capture-register-templates)
    (should (equal (nth 3 (assoc "aptt" org-capture-templates))
                   '(file "/tmp/org/shared.org")))
    (should (equal (orgx-capture-plan-file) "/tmp/org/shared.org"))
    (setq orgx-capture-default-agent-file "renamed.org")
    (orgx-capture-register-templates)
    (should (equal (orgx-capture-plan-file) "/tmp/org/renamed.org"))))

(ert-deftest orgx-capture-agent-planning-files-test ()
  "Planning candidates and active plan links have independent destinations."
  (let ((org-capture-templates nil)
        (org-agenda-files nil)
        (org-directory "/tmp/org")
        (orgx-capture-default-agent-planning-file "needs-plans.org")
        (orgx-capture-default-agent-plans-file "open-plans.org"))
    (orgx-capture-setup-standard-templates)
    (should (equal (nth 3 (assoc "aptt" org-capture-templates))
                   '(file "/tmp/org/needs-plans.org")))
    (should (equal (nth 3 (assoc "artt" org-capture-templates))
                   '(file "/tmp/org/open-plans.org")))
    (should-not (member "/tmp/org/open-plans.org" org-agenda-files))
    (should-not (member "/tmp/org/needs-plans.org" org-agenda-files))))

(ert-deftest orgx-capture-refreshes-generated-plan-target-test ()
  "Setting changes refresh generated targets while preserving user overrides."
  (let ((org-capture-templates nil)
        (orgx-capture--registered-templates nil)
        (org-agenda-files nil)
        (org-directory "/tmp/org")
        (orgx-capture-default-agent-plans-file "old.org"))
    (orgx-capture-register-templates)
    (setq orgx-capture-default-agent-plans-file "new.org")
    (orgx-capture-register-templates)
    (should (equal (nth 3 (assoc "artt" org-capture-templates))
                   '(file "/tmp/org/new.org")))
    (setf (nth 3 (assoc "artt" org-capture-templates)) '(file "/tmp/custom.org"))
    (setq orgx-capture-default-agent-plans-file "another.org")
    (orgx-capture-register-templates)
    (should (equal (nth 3 (assoc "artt" org-capture-templates))
                   '(file "/tmp/custom.org")))))

(ert-deftest orgx-capture-agent-file-only-test ()
  "Test agent task capture targeting file only when headline is nil."
  (let ((org-capture-templates nil)
        (org-directory "/tmp/org")
        (orgx-capture-default-agent-file "/tmp/org/agentic.org")
        (orgx-capture-default-agent-tasks-headline nil))
    (orgx-capture-setup-standard-templates)
    (should (equal (nth 3 (assoc "att" org-capture-templates))
                   '(file "/tmp/org/agentic.org")))))

(ert-deftest orgx-capture-plan-file-respects-template-test ()
  "The shared plan-file resolver uses an explicit template override."
  (let ((org-directory "/tmp/org")
        (orgx-capture--registered-templates nil)
        (org-capture-templates
         '(("artt" "Custom" entry (file "override.org") "* TODO %?"))))
    (should (equal (orgx-capture-plan-file) "/tmp/org/override.org"))))

(ert-deftest orgx-capture-add-project-file-templates-test ()
  "Test project file template registration macro and helper."
  (let ((org-capture-templates nil)
        (org-agenda-files nil)
        (org-directory "/tmp/org"))
    (orgx-capture-add-project-file-templates
     :name "myproject"
     :path "/tmp/org/myproject.org"
     :key "p")
    (should (assoc "p" org-capture-templates))
    (should (assoc "pn" org-capture-templates))
    (should (assoc "pj" org-capture-templates))
    (should (assoc "pt" org-capture-templates))))

(ert-deftest orgx-capture-populates-templates-test ()
  "Test that orgx-capture populates org-capture-templates if empty.
Passes an explicit KEYS so the interactive `annotated-completing-read'
template picker is bypassed, same as a scripted/non-interactive caller."
  (let ((org-capture-templates nil)
        (captured nil))
    (cl-letf (((symbol-function 'org-capture)
               (lambda (&rest _)
                 (setq captured org-capture-templates))))
      (orgx-capture nil "tt")
      (should (assoc "tt" captured)))))

(ert-deftest orgx-capture-prompts-for-template-when-keys-omitted-test ()
  "Test that orgx-capture selects a template via `annotated-completing-read'
when no KEYS are supplied, and dispatches to it."
  (let ((org-capture-templates nil)
        (captured nil))
    (cl-letf (((symbol-function 'org-capture)
               (lambda (&rest args) (setq captured args)))
              ;; Stand in for the real minibuffer prompt: return the
              ;; description `orgx-capture--select-template' would show
              ;; for the "tt" template, so its key-table lookup resolves.
              ((symbol-function 'annotated-completing-read)
               (lambda (&rest _) (nth 1 (assoc "tt" org-capture-templates)))))
      (orgx-capture)
      (should (equal captured '(nil "tt"))))))

(ert-deftest orgx-capture-quick-task-template-test ()
  "orgx-capture-add-task-templates adds tq template with :immediate-finish t."
  (let ((org-capture-templates nil))
    (orgx-capture-add-task-templates :name "test" :path "/tmp/test.org")
    (let ((tq-entry (assoc "tq" org-capture-templates)))
      (should tq-entry)
      (should (member :immediate-finish tq-entry))
      (should (eq t (cadr (member :immediate-finish tq-entry))))
      (should (equal "* TODO %(orgx-capture--read-title)%?" (nth 4 tq-entry))))))

(ert-deftest orgx-capture-quick-task-template-with-key-test ()
  "orgx-capture-add-task-templates with key generates <key>tq and t<key>q entries with :immediate-finish t."
  (let ((org-capture-templates nil))
    (orgx-capture-add-task-templates :name "test" :path "/tmp/test.org" :key "p")
    (let ((ptq-entry (assoc "ptq" org-capture-templates))
          (tpq-entry (assoc "tpq" org-capture-templates)))
      (should ptq-entry)
      (should tpq-entry)
      (should (member :immediate-finish ptq-entry))
      (should (member :immediate-finish tpq-entry)))))

(ert-deftest orgx-capture-quick-link-task-template-test ()
  "orgx-capture-add-task-templates adds tlq, <key>tlq, and t<key>lq templates with :immediate-finish t."
  (let ((org-capture-templates nil))
    (orgx-capture-add-task-templates :name "test" :path "/tmp/test.org" :key "p")
    (let ((ptlq-entry (assoc "ptlq" org-capture-templates))
          (tplq-entry (assoc "tplq" org-capture-templates)))
      (should ptlq-entry)
      (should tplq-entry)
      (should (member :immediate-finish ptlq-entry))
      (should (member :immediate-finish tplq-entry))
      (should (equal "* TODO %(orgx-capture--prompt-link)%?" (nth 4 ptlq-entry))))))

(ert-deftest orgx-capture-link-template-variants-test ()
  "Task, journal, and note capture templates support body, heading, and quick heading link variants."
  (let ((org-capture-templates nil))
    (orgx-capture-add-task-templates :name "test" :path "/tmp/test.org")
    (orgx-capture-add-journal-templates :name "test" :path "/tmp/test.org")
    (orgx-capture-add-note-templates :name "test" :path "/tmp/test.org")
    ;; body variant (tlb / jlb / nlb)
    (should (string-match-p "\n%(orgx-capture--get-link)" (nth 4 (assoc "tlb" org-capture-templates))))
    (should (string-match-p "\n%(orgx-capture--get-link)" (nth 4 (assoc "jlb" org-capture-templates))))
    (should (string-match-p "\n%(orgx-capture--get-link)" (nth 4 (assoc "nlb" org-capture-templates))))
    ;; heading variant (tlh / jlh / nlh)
    (should (equal "* TODO %(orgx-capture--get-link)%?" (nth 4 (assoc "tlh" org-capture-templates))))
    (should (string-match-p "\\* %(orgx-capture--get-link) <%" (nth 4 (assoc "jlh" org-capture-templates))))
    (should (equal "* %(orgx-capture--get-link)%?" (nth 4 (assoc "nlh" org-capture-templates))))
    ;; quick heading + immediate finish (tlq / jlq / nlq)
    (should (member :immediate-finish (assoc "tlq" org-capture-templates)))
    (should (member :immediate-finish (assoc "jlq" org-capture-templates)))
    (should (member :immediate-finish (assoc "nlq" org-capture-templates)))
    (should (equal "* TODO %(orgx-capture--prompt-link)%?" (nth 4 (assoc "tlq" org-capture-templates))))
    (should (string-match-p "\\* %(orgx-capture--prompt-link) <%" (nth 4 (assoc "jlq" org-capture-templates))))
    (should (equal "* %(orgx-capture--prompt-link)%?" (nth 4 (assoc "nlq" org-capture-templates))))))

(ert-deftest orgx-capture-get-link-helper-test ()
  "orgx-capture--get-link returns annotation when non-empty, else the most recent stored link."
  (let ((org-capture-plist '(:annotation "[[file:/foo.el][foo.el]]"))
        (org-stored-links '(("http://example.com" "Example"))))
    (should (equal "[[file:/foo.el][foo.el]]" (orgx-capture--get-link))))
  (let ((org-capture-plist '(:annotation ""))
        (org-stored-links '(("http://example.com" "Example"))))
    (should (equal "[[http://example.com][Example]]" (orgx-capture--get-link)))))

(ert-deftest orgx-capture-empty-lines-zero-test ()
  "orgx task capture templates specify :empty-lines 0."
  (let ((org-capture-templates nil))
    (orgx-capture-add-task-templates :name "test" :path "/tmp/test.org")
    (let ((tt-entry (assoc "tt" org-capture-templates)))
      (should (member :empty-lines tt-entry))
      (should (eq 0 (cadr (member :empty-lines tt-entry)))))))

(ert-deftest orgx-capture-sequential-no-blank-lines-test ()
  "Sequential quick-task captures place entries consecutively without blank lines."
  (let* ((temp-file (make-temp-file "orgx-capture-test-" nil ".org"))
         (org-capture-templates nil))
    (unwind-protect
        (progn
          (with-temp-file temp-file (insert "* Tasks\n"))
          (orgx-capture-add-task-templates :name "test" :path temp-file)
          (cl-letf (((symbol-function 'read-string)
                     (let ((count 0))
                       (lambda (&rest _)
                         (setq count (1+ count))
                         (format "Task %d" count)))))
            (org-capture nil "tq")
            (org-capture nil "tq")
            (org-capture nil "tq"))
          (let ((content (with-temp-buffer
                           (insert-file-contents temp-file)
                           (buffer-string))))
            (should (equal "* Tasks\n** TODO Task 3\n** TODO Task 2\n** TODO Task 1\n" content))))
      (when (file-exists-p temp-file)
        (delete-file temp-file)))))

(ert-deftest orgx-capture-register-file-selective-test ()
  "Register selected families without disturbing conventional templates."
  (let* ((custom '("z" "custom" entry (file "/tmp/custom.org") "* %?"))
         (org-capture-templates (list custom))
         (org-directory "/tmp/org")
         (org-agenda-files nil))
    (orgx-capture-register-file
     :name "work" :path "work.org" :key "w" :agenda t
     :templates '((tasks :headline nil) (journal :headline "Log")
                  (notes :headline "Ideas") (inbox :headline "Incoming")))
    (should (member custom org-capture-templates))
    (should (equal org-agenda-files '("/tmp/org/work.org")))
    (should (equal (nth 3 (assoc "wtt" org-capture-templates))
                   '(file "/tmp/org/work.org")))
    (should (equal (nth 3 (assoc "wjj" org-capture-templates))
                   '(file+olp+datetree "/tmp/org/work.org" "Log")))
    (should (equal (nth 3 (assoc "wnn" org-capture-templates))
                   '(file+headline "/tmp/org/work.org" "Ideas")))
    (should (equal (nth 3 (assoc "wii" org-capture-templates))
                   '(file+headline "/tmp/org/work.org" "Incoming")))))

(ert-deftest orgx-capture-register-file-update-test ()
  "Re-registering replaces keys rather than leaving stale targets."
  (let ((org-capture-templates nil)
        (org-directory "/tmp/org"))
    (orgx-capture-register-file :name "Old" :path "a.org" :key "p" :templates '(tasks))
    (should-not (assoc "pnn" org-capture-templates))
    (orgx-capture-register-file
     :name "New" :path "b.org" :key "p" :templates '((tasks :headline nil)))
    (should (= 1 (length (seq-filter
                         (lambda (it) (equal (car it) "ptt"))
                         org-capture-templates))))
    (should (equal (nth 3 (assoc "ptt" org-capture-templates))
                   '(file "/tmp/org/b.org")))
    (should (equal (assoc "p" org-capture-templates)
                   '("p" "New (project; b.org)")))
    (seq-do (lambda (key)
              (should (= 1 (length (seq-filter
                                    (lambda (it) (equal (car it) key))
                                    org-capture-templates)))))
            '("p" "pt"))))

(ert-deftest orgx-capture-register-file-validation-test ()
  "Reject invalid stock template specifications before registration."
  (let ((org-capture-templates nil))
    (should-error (orgx-capture-register-file :path "a.org"
                                             :templates '(unknown))
                  :type 'user-error)
    (should-error (orgx-capture-register-file :path "a.org"
                                             :templates '((tasks :headline 3)))
                  :type 'user-error)
    (should-not org-capture-templates)))

(ert-deftest orgx-capture-register-file-top-level-test ()
  "Real captures stay at level one even when the file has nested entries."
  (let* ((temp-file (make-temp-file "orgx-top-level-" nil ".org"))
         (org-capture-templates nil))
    (unwind-protect
        (progn
          (with-temp-file temp-file (insert "* Existing\n** Child\n"))
          (orgx-capture-register-file
           :path temp-file :key "a" :templates '((tasks :headline nil)))
          (setf (nth 4 (assoc "att" org-capture-templates)) "* TODO %i")
          (org-capture-string "New task" "att")
          (org-capture-finalize)
          (with-temp-buffer
            (insert-file-contents temp-file)
            (org-mode)
            (goto-char (point-min))
            (should (= 1 (org-outline-level)))
            (should (equal "New task" (org-get-heading t t t t)))))
      (when-let* ((buffer (find-buffer-visiting temp-file)))
        (kill-buffer buffer))
      (delete-file temp-file))))

(ert-deftest orgx-capture-register-file-root-families-test ()
  "Notes, inbox, and datetrees accept empty and nil parent headings."
  (let ((org-capture-templates nil)
        (org-agenda-files nil)
        (org-directory "/tmp/org"))
    (orgx-capture-register-file
     :path "root.org" :key "r"
     :templates '((notes :headline "") (inbox :headline nil)
                  (datetree :headline nil)))
    (should-not org-agenda-files)
    (should (equal (nth 3 (assoc "rnn" org-capture-templates))
                   '(file "/tmp/org/root.org")))
    (should (equal (nth 3 (assoc "rii" org-capture-templates))
                   '(file "/tmp/org/root.org")))
    (should (equal (nth 3 (assoc "rjj" org-capture-templates))
                   '(file+olp+datetree "/tmp/org/root.org")))))

(ert-deftest orgx-capture-register-file-invalid-key-test ()
  "Invalid family prefixes must not partially register templates or agenda."
  (let ((org-capture-templates nil)
        (org-agenda-files nil))
    (should-error
     (orgx-capture-register-file :path "a.org" :key "t" :agenda t
                                 :templates '(notes tasks))
     :type 'user-error)
    (should-not org-capture-templates)
    (should-not org-agenda-files)))

(provide 'orgx-capture-test)
;;; orgx-capture-test.el ends here
