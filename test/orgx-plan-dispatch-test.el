;;; orgx-plan-dispatch-test.el --- Tests for orgx-plan-dispatch.el -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT coverage for Factory Intake plan dispatch, collection, agenda, and sweep.

;;; Code:

(require 'ert)
(require 'org)
(require 'orgx-global)
(require 'orgx-plan-dispatch)

(defun orgx-plan-dispatch-test--write (dir name content)
  "Write CONTENT to NAME inside DIR and return the full path."
  (let ((path (expand-file-name name dir)))
    (write-region content nil path nil 'silent)
    path))

(ert-deftest orgx-plan-dispatch-build-prompt-test ()
  "Prompt builder includes skill, title, body, heading ID, file, and stream."
  (let ((prompt (orgx-plan-dispatch--build-prompt
                 "Implement Widget"
                 "Step one.\nStep two."
                 "id-1234"
                 "/tmp/agentic.org"
                 "factory-main")))
    (should (string-match-p "planning" prompt))
    (should (string-match-p "Implement Widget" prompt))
    (should (string-match-p "Step one\\.\nStep two\\." prompt))
    (should (string-match-p "id-1234" prompt))
    (should (string-match-p ":PLAN:" prompt))
    (should (string-match-p "/tmp/agentic\\.org" prompt))
    (should (string-match-p "factory-main" prompt))
    (should (string-match-p "stax" prompt)))
  (let ((minimal (orgx-plan-dispatch--build-prompt "Minimal Task" "")))
    (should (string-match-p "planning" minimal))
    (should (string-match-p "Minimal Task" minimal))
    (should-not (string-match-p "nil" minimal))
    (should-not (string-match-p "Stream" minimal))))

(ert-deftest orgx-plan-dispatch-heading-duplicate-plan-refused-test ()
  "Dispatch refuses headings that already have a :PLAN: property."
  (let ((org-id-track-globally nil)
        (dispatched nil))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Existing Plan :plan:\n"
              ":PROPERTIES:\n"
              ":ID: existing-id\n"
              ":PLAN: [[denote:20261201T100000][Already Planned]]\n"
              ":END:\n"
              "Body text.\n")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'agent-shell-queue-add-directory)
                 (lambda (&rest _) (setq dispatched t) "asq-999")))
        (let ((err (should-error (orgx-plan-dispatch-heading) :type 'user-error)))
          (should (string-match-p "20261201T100000" (error-message-string err)))
          (should-not dispatched)
          (should-not (org-entry-get nil "DISPATCHED")))))))

(ert-deftest orgx-plan-dispatch-heading-no-mutation-without-asq-test ()
  "Unavailable agent-shell-queue signals user-error without mutating buffer."
  (let ((org-id-track-globally nil))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Unqueued Task :plan:\nBody text.\n")
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (let ((orig-fboundp (symbol-function 'fboundp)))
        (cl-letf (((symbol-function 'fboundp)
                   (lambda (sym)
                     (unless (memq sym '(agent-shell-queue-add
                                         agent-shell-queue-add-directory
                                         agent-shell-queue-add-unassigned))
                       (funcall orig-fboundp sym)))))
          (should-error (orgx-plan-dispatch-heading) :type 'user-error)
          (should-not (org-entry-get nil "ID"))
          (should-not (org-entry-get nil "DISPATCHED"))
          (should-not (buffer-modified-p)))))))

(ert-deftest orgx-plan-dispatch-heading-requires-org-heading-test ()
  "Dispatch signals user-error outside org-mode or before first heading."
  (with-temp-buffer
    (fundamental-mode)
    (insert "* Heading\n")
    (goto-char (point-min))
    (should-error (orgx-plan-dispatch-heading) :type 'user-error))
  (with-temp-buffer
    (org-mode)
    (insert "Preamble before headings\n* Heading\n")
    (goto-char (point-min))
    (should-error (orgx-plan-dispatch-heading) :type 'user-error)))

(ert-deftest orgx-plan-dispatch-heading-buffer-and-directory-test ()
  "Heading dispatch creates :ID:, strips drawers, and routes to buffer or dir."
  (let ((org-id-track-globally nil)
        (agent-buf (generate-new-buffer " *test-agent-shell*"))
        (captured-buf nil)
        (captured-dir nil)
        (captured-prompts nil))
    (unwind-protect
        (progn
          (with-temp-buffer
            (org-mode)
            (insert "* TODO Build Intake :plan:\n"
                    ":PROPERTIES:\n"
                    ":STREAM: core-intake\n"
                    ":END:\n"
                    ":LOGBOOK:\n"
                    "- State \"TODO\" from [2026-12-20 Sun 01:00]\n"
                    ":END:\n"
                    "Actual task description.\n")
            (goto-char (point-min))
            (cl-letf (((symbol-function 'agent-shell-queue-add)
                       (lambda (prompt buf &rest _)
                         (push prompt captured-prompts)
                         (setq captured-buf buf)
                         "asq-buf-1"))
                      ((symbol-function 'agent-shell-queue-add-directory)
                       (lambda (prompt dir &rest _)
                         (push prompt captured-prompts)
                         (setq captured-dir dir)
                         "asq-dir-1")))
              (let ((res (orgx-plan-dispatch-heading agent-buf))
                    (id (org-entry-get nil "ID")))
                (should (equal res "asq-buf-1"))
                (should (eq captured-buf agent-buf))
                (should-not captured-dir)
                (should (and (stringp id) (not (string-empty-p id))))
                (should (org-entry-get nil "DISPATCHED"))
                (should (equal "asq-buf-1" (org-entry-get nil "ASQ_ID")))
                (let ((p (car captured-prompts)))
                  (should (string-match-p "Build Intake" p))
                  (should (string-match-p "Actual task description\\." p))
                  (should (string-match-p "core-intake" p))
                  (should (string-match-p (regexp-quote id) p))
                  (should-not (string-match-p ":LOGBOOK:" p))
                  (should-not (string-match-p ":PROPERTIES:" p))))))
          (let ((dir (make-temp-file "orgx-dispatch-dir-" t)))
            (unwind-protect
                (let ((file (orgx-plan-dispatch-test--write
                             dir "tasks.org"
                             "* TODO Dir Task :plan:\nDir body.\n")))
                  (with-current-buffer (find-file-noselect file)
                    (goto-char (point-min))
                    (let ((orgx-plan-dispatch-default-buffer nil))
                      (cl-letf (((symbol-function 'agent-shell-queue-add-directory)
                                 (lambda (prompt d &rest _)
                                   (push prompt captured-prompts)
                                   (setq captured-dir d)
                                   "asq-dir-2")))
                        (let ((res (orgx-plan-dispatch-heading)))
                          (should (equal res "asq-dir-2"))
                          (should (equal (file-name-as-directory dir)
                                         (file-name-as-directory captured-dir)))
                          (should (org-entry-get nil "ID"))
                          (should (equal "asq-dir-2" (org-entry-get nil "ASQ_ID")))))))
                  (when-let* ((b (get-file-buffer file)))
                    (with-current-buffer b (set-buffer-modified-p nil))
                    (kill-buffer b)))
              (delete-directory dir t))))
      (kill-buffer agent-buf))))

(ert-deftest orgx-plan-dispatch-collect-test ()
  "Collect finds tagged unlinked Org headings and proposed Denote plans."
  (let* ((dir (make-temp-file "orgx-dispatch-collect-" t))
         (denote-dir (expand-file-name "denote" dir))
         (org-file (orgx-plan-dispatch-test--write
                    dir "intake.org"
                    (concat "#+TODO: TODO | DONE CANCELED\n"
                            "* TODO Open Idea :plan:\n"
                            ":PROPERTIES:\n:STREAM: stream-a\n:END:\n"
                            "* TODO Already Linked :plan:\n"
                            ":PROPERTIES:\n:PLAN: [[denote:20261201T000000][Plan]]\n:END:\n"
                            "* DONE Finished Idea :plan:\n"
                            "* CANCELED Dropped Idea :plan:\n"
                            "* TODO Normal Task :work:\n")))
         (fallback-file (orgx-plan-dispatch-test--write
                         dir "agentic.org"
                         "* TODO Fallback Task :plan:\n"))
         (proposed-plan (progn
                          (make-directory denote-dir t)
                          (orgx-plan-dispatch-test--write
                           denote-dir "20261220T010000==1a--proposed-plan__agent_plan.org"
                           "#+title: Proposed Feature\n#+filetags: :agent:plan:\n#+execution_status: proposed\n")))
         (active-plan (orgx-plan-dispatch-test--write
                       denote-dir "20261220T020000==1b--active-plan__agent_plan.org"
                       "#+title: Active Feature\n#+filetags: :agent:plan:\n#+execution_status: in-progress\n"))
         (plain-note (orgx-plan-dispatch-test--write
                      denote-dir "20261220T030000--plain-note__note.org"
                      "#+title: Plain Note\n#+execution_status: proposed\n")))
    (unwind-protect
        (cl-letf (((symbol-function 'orgx-denote-files)
                   (lambda () (list proposed-plan active-plan plain-note))))
          (let ((orgx-plan-dispatch-files (list org-file))
                (orgx-plan-dispatch-tag "plan")
                (orgx-plan-dispatch-statuses '("proposed")))
            (let* ((items (orgx-plan-dispatch-collect))
                   (headings (seq-filter (lambda (it) (eq (plist-get it :type) 'heading)) items))
                   (plans (seq-filter (lambda (it) (eq (plist-get it :type) 'denote-plan)) items)))
              (should (= 1 (length headings)))
              (should (equal "Open Idea" (plist-get (car headings) :title)))
              (should (equal "stream-a" (plist-get (car headings) :stream)))
              (should (= 1 (length plans)))
              (should (equal "Proposed Feature" (plist-get (car plans) :title)))
              (should (equal "proposed" (plist-get (car plans) :status)))
              (should (equal "20261220T010000" (plist-get (car plans) :id)))))
          ;; Fallback to orgx-capture-default-agent-file / org-agenda-files when nil
          (let ((orgx-plan-dispatch-files nil)
                (org-directory dir)
                (orgx-capture-default-agent-file "agentic.org")
                (org-agenda-files (list org-file)))
            (let* ((items (orgx-plan-dispatch-collect))
                   (titles (seq-map (lambda (it) (plist-get it :title))
                                    (seq-filter (lambda (it) (eq (plist-get it :type) 'heading))
                                                items))))
              (should (equal '("Fallback Task" "Open Idea") titles)))))
      (seq-do (lambda (f)
                (when-let* ((b (get-file-buffer f)))
                  (kill-buffer b)))
              (list org-file fallback-file proposed-plan active-plan plain-note))
      (delete-directory dir t))))

(ert-deftest orgx-plan-dispatch-agenda-test ()
  "Agenda view renders dispatchable headings and Denote plans with markers."
  (let* ((dir (make-temp-file "orgx-dispatch-agenda-" t))
         (org-file (orgx-plan-dispatch-test--write
                    dir "intake.org"
                    "* TODO Agenda Plan Item :plan:\n"))
         (denote-file (orgx-plan-dispatch-test--write
                       dir "20261220T040000==1c--agenda-plan__plan.org"
                       "#+title: Agenda Denote Plan\n#+filetags: :plan:\n#+execution_status: proposed\n")))
    (unwind-protect
        (cl-letf (((symbol-function 'orgx-denote-files)
                   (lambda () (list denote-file))))
          (let ((orgx-plan-dispatch-files (list org-file))
                (org-agenda-files (list org-file)))
            (orgx-plan-dispatch-agenda)
            (with-current-buffer org-agenda-buffer-name
              (let ((text (buffer-string)))
                (should (string-match-p "Dispatchable Plans" text))
                (should (string-match-p "Agenda Plan Item" text))
                (should (string-match-p "Agenda Denote Plan" text))
                (goto-char (point-min))
                (search-forward "Agenda Plan Item")
                (should (markerp (org-get-at-bol 'org-marker)))
                (goto-char (point-min))
                (search-forward "Agenda Denote Plan")
                (should (markerp (org-get-at-bol 'org-marker)))))))
      (seq-do (lambda (f)
                (when-let* ((b (get-file-buffer f)))
                  (kill-buffer b)))
              (list org-file denote-file))
      (delete-directory dir t))))

(ert-deftest orgx-plan-dispatch-sweep-test ()
  "Sweep dispatches unlinked headings, skips linked ones, and returns IDs."
  (let* ((org-id-track-globally nil)
         (dir (make-temp-file "orgx-dispatch-sweep-" t))
         (file (orgx-plan-dispatch-test--write
                dir "sweep.org"
                (concat "* TODO First Unlinked :plan:\nFirst body.\n"
                        "* TODO Already Linked :plan:\n"
                        ":PROPERTIES:\n:ID: linked-id\n:PLAN: [[denote:20261201T000000][Plan]]\n:END:\n"
                        "* TODO Second Unlinked :plan:\nSecond body.\n")))
         (dispatched-prompts nil)
         (counter 0))
    (unwind-protect
        (cl-letf (((symbol-function 'orgx-denote-files) (lambda () nil))
                  ((symbol-function 'agent-shell-queue-add-directory)
                   (lambda (prompt _dir &rest _)
                     (push prompt dispatched-prompts)
                     (cl-incf counter)
                     (format "asq-sweep-%d" counter))))
          (let ((orgx-plan-dispatch-files (list file)))
            (let ((ids (orgx-plan-dispatch-sweep)))
              (should (= 2 (length ids)))
              (should (= 2 (length dispatched-prompts)))
              (should-not (member "linked-id" ids))
              (should (seq-some (lambda (p) (string-match-p "First Unlinked" p))
                                dispatched-prompts))
              (should (seq-some (lambda (p) (string-match-p "Second Unlinked" p))
                                dispatched-prompts))
              ;; Second sweep skips now-linked or wait: if :PLAN: is added, it's skipped;
              ;; verify both headings received :ID: and :DISPATCHED:
              (with-current-buffer (find-file-noselect file)
                (goto-char (point-min))
                (should (equal (car ids) (org-entry-get nil "ID")))
                (should (org-entry-get nil "DISPATCHED"))
                (should (equal "asq-sweep-1" (org-entry-get nil "ASQ_ID")))
                (outline-next-heading)
                (outline-next-heading)
                (should (equal (cadr ids) (org-entry-get nil "ID")))
                (should (equal "asq-sweep-2" (org-entry-get nil "ASQ_ID")))))))
      (when-let* ((b (get-file-buffer file)))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b))
      (delete-directory dir t))))

(ert-deftest orgx-plan-dispatch-heading-fallbacks-test ()
  "Test default-buffer, unassigned fallback, and stream_ tag extraction."
  (let ((org-id-track-globally nil)
        (default-buf (generate-new-buffer " *test-default-shell*"))
        (used-default nil)
        (used-unassigned nil)
        (captured-prompt nil))
    (unwind-protect
        (progn
          (with-temp-buffer
            (org-mode)
            (insert "* TODO Default Buffer Task :plan:stream_beta:\nBody.\n")
            (goto-char (point-min))
            (let ((orgx-plan-dispatch-default-buffer (buffer-name default-buf)))
              (cl-letf (((symbol-function 'agent-shell-queue-add)
                         (lambda (prompt buf &rest _)
                           (setq used-default buf)
                           (setq captured-prompt prompt)
                           "asq-def-1")))
                (should (equal "asq-def-1" (orgx-plan-dispatch-heading)))
                (should (eq used-default default-buf))
                (should (string-match-p "Stream (stax): beta" captured-prompt)))))
          (with-temp-buffer
            (org-mode)
            (insert "* TODO Unassigned Task :plan:\nUnassigned body.\n")
            (goto-char (point-min))
            (let ((orgx-plan-dispatch-default-buffer nil)
                  (orig-fboundp (symbol-function 'fboundp)))
              (cl-letf (((symbol-function 'fboundp)
                         (lambda (sym)
                           (unless (eq sym 'agent-shell-queue-add-directory)
                             (funcall orig-fboundp sym))))
                        ((symbol-function 'agent-shell-queue-add-unassigned)
                         (lambda (prompt &rest _)
                           (setq used-unassigned prompt)
                           "asq-un-1")))
                (should (equal "asq-un-1" (orgx-plan-dispatch-heading)))
                (should (string-match-p "Unassigned Task" used-unassigned))))))
      (kill-buffer default-buf))))

(ert-deftest orgx-plan-dispatch-global-bindings-test ()
  "Plan dispatch commands are autoloaded and bound in `orgx-global'."
  (should (keymapp orgx-plan-map))
  (should (eq orgx-plan-map (keymap-lookup orgx-command-map "e")))
  (should (eq #'orgx-plan-dispatch-heading (keymap-lookup orgx-command-map "e d")))
  (should (eq #'orgx-plan-dispatch-agenda (keymap-lookup orgx-command-map "e a")))
  (should (eq #'orgx-plan-dispatch-sweep (keymap-lookup orgx-command-map "e s")))
  (should (eq #'orgx-plan-dispatch-agenda (keymap-lookup orgx-agenda-map "p")))
  (should (commandp #'orgx-plan-dispatch-heading))
  (should (commandp #'orgx-plan-dispatch-agenda))
  (should (commandp #'orgx-plan-dispatch-sweep)))

(provide 'orgx-plan-dispatch-test)
;;; orgx-plan-dispatch-test.el ends here
