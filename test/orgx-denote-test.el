;;; orgx-denote-test.el --- Tests for orgx-denote.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'org)
(require 'orgx-denote)
(require 'orgx)

(ert-deftest orgx-denote-plan-file-p-test ()
  "Test denote plan file identification."
  (let ((tmp-plan (make-temp-file "20261031T173720==7b4f--plan__agent_plan" nil ".org" "#+title: Test Plan\n"))
        (tmp-note (make-temp-file "20261031T173720--note__note" nil ".org" "#+title: Simple Note\n")))
    (unwind-protect
        (progn
          (should (orgx-denote-plan-file-p tmp-plan))
          (should-not (orgx-denote-plan-file-p tmp-note)))
      (when (file-exists-p tmp-plan) (delete-file tmp-plan))
      (when (file-exists-p tmp-note) (delete-file tmp-note)))))

(ert-deftest orgx-denote-file-completed-p-test ()
  "Test denote completed file identification via tag and frontmatter."
  (let ((tmp-done (make-temp-file "denote-test-done" nil ".org" "#+title: Done Task\n#+filetags: :agent:x:\n#+execution_status: complete\n"))
        (tmp-open (make-temp-file "denote-test-open" nil ".org" "#+title: Open Task\n#+filetags: :agent:\n#+execution_status: in-progress\n")))
    (unwind-protect
        (progn
          (should (orgx-denote-file-completed-p tmp-done))
          (should-not (orgx-denote-file-completed-p tmp-open)))
      (when (file-exists-p tmp-done) (delete-file tmp-done))
      (when (file-exists-p tmp-open) (delete-file tmp-open)))))

(ert-deftest orgx-denote-signature-comparator-test ()
  "Test denote signature comparator function."
  (let ((line-a #("line a" 0 6 (org-category "/tmp/20261031T173720==01--note.org")))
        (line-b #("line b" 0 6 (org-category "/tmp/20261031T173720==02--note.org"))))
    ;; Since denote-retrieve-filename-signature may not be defined in batch without denote,
    ;; mock it for testing comparison logic
    (cl-letf (((symbol-function 'denote-retrieve-filename-signature)
               (lambda (path)
                 (when (string-match "==\\([0-9a-z]+\\)--" path)
                   (match-string 1 path)))))
      (should (= (orgx-denote-agenda-cmp-signature line-a line-b) -1))
      (should (= (orgx-denote-agenda-cmp-signature line-b line-a) 1))
      (should (= (orgx-denote-agenda-cmp-signature line-a line-a) 0)))))



(ert-deftest orgx-denote-setup-agenda-commands-test ()
  "Test registering denote commands into `org-agenda-custom-commands'."
  (let ((org-agenda-custom-commands nil))
    (orgx-denote-setup-agenda-commands)
    (should (assoc "d" org-agenda-custom-commands))
    (should (assoc "da" org-agenda-custom-commands))
    (should (assoc "df" org-agenda-custom-commands))
    (should (assoc "dt" org-agenda-custom-commands))
    (should (assoc "dn" org-agenda-custom-commands))
    (should (assoc "dg" org-agenda-custom-commands))
    (should (assoc "dq" org-agenda-custom-commands))
    (should (assoc "dc" org-agenda-custom-commands))
    (should (assoc "dx" org-agenda-custom-commands))))

(ert-deftest orgx-denote-setup-capture-templates-test ()
  "Test registering denote capture templates."
  (let ((org-capture-templates nil))
    (cl-letf (((symbol-function 'denote-org-capture) #'ignore)
              ((symbol-function 'denote-journal-capture-entry-today) #'ignore)
              ((symbol-function 'denote-journal-capture-entry-for-date) #'ignore))
      (orgx-denote-setup-capture-templates)
      (should (assoc "dn" org-capture-templates))
      (should (assoc "dj" org-capture-templates))
      (should (assoc "dJ" org-capture-templates)))))

(ert-deftest orgx-denote-skip-unless-open-question-test ()
  "orgx-skip-unless-open-question skips answered, done, metadata, and
inherited subheadings; it does not itself filter non-question headings
(that is the job of the \"+question|TODO=\\\"QUESTION\\\"\" agenda match
it is paired with)."
  ;; `org-set-regexps-and-options' reads `(default-value 'org-todo-keywords)'
  ;; when the buffer has no #+TODO: lines, so the override must be a dynamic
  ;; `let', not `setq-local' (which only shadows the default, it does not
  ;; replace it).
  (let ((org-todo-keywords '((sequence "TODO" "QUESTION" "INPROGRESS" "|" "ANSWERED" "DONE" "SKIPPED" "INCOMPLETE" "CANCELED"))))
    (with-temp-buffer
      (org-mode)
      (org-set-regexps-and-options)
      (insert "
* Open Question A :question:
* QUESTION Open Question B
* QUESTION Open Question C :question:
* INPROGRESS Open Question D :question:
*** Context                                       :question:
*** Response                                      :question:
* ANSWERED Closed Question E :question:
* DONE Closed Question F :question:
* SKIPPED Closed Question G :question:
* INCOMPLETE Closed Question H :question:
* CANCELED Closed Question I :question:
")
      (let (results)
        (goto-char (point-min))
        ;; Mirror how `org-agenda' drives a skip function: call it with point
        ;; saved (it may jump to a parent via `org-up-heading-safe'), then
        ;; decide ourselves where the scan resumes next.
        (while (re-search-forward "^\\(\\*+\\)\\s-+" nil t)
          (goto-char (match-beginning 0))
          (let ((skip (save-excursion (orgx-skip-unless-open-question))))
            (if skip
                (goto-char skip)
              (push (org-get-heading t t t t) results)
              (end-of-line))))
        (setq results (mapcar #'substring-no-properties (nreverse results)))
        (should (equal '("Open Question A" "Open Question B" "Open Question C" "Open Question D")
                       results))))))

(ert-deftest orgx-denote-agenda-settings-header-test ()
  "HEADER is threaded through to org-agenda-overriding-header."
  (let ((settings (orgx-denote-agenda-settings "My Header")))
    (should (equal "My Header" (cadr (assq 'org-agenda-overriding-header settings))))))

(ert-deftest orgx-denote-agenda-settings-prefix-format-test ()
  "Prefix format is set for both the todo and tags agenda line types."
  (let* ((settings (orgx-denote-agenda-settings "Header"))
         (prefix-form (cadr (assq 'org-agenda-prefix-format settings)))
         (prefix-alist (eval prefix-form)))
    (should (assq 'todo prefix-alist))
    (should (assq 'tags prefix-alist))))

(ert-deftest orgx-denote-composite-files-filtering-test ()
  "orgx-denote-composite-files respects completed and halted suppression."
  (let ((dir (make-temp-file "orgx-denote-composite-files-" t)))
    (unwind-protect
        (let ((file-completed (expand-file-name "20260101T000000==1a--test-plan__agent_plan_x.org" dir))
              (file-abandoned (expand-file-name "20260101T000002==1c--abandoned-plan__agent_plan.org" dir))
              (file-paused (expand-file-name "20260101T000003==1d--paused-plan__agent_plan_paused.org" dir))
              (file-active (expand-file-name "20260101T000001==1b--test-plan__agent_plan.org" dir)))
          (with-temp-file file-completed (insert "#+title: Closed Note\n"))
          (with-temp-file file-abandoned (insert "#+title: Abandoned Plan\n#+execution_status: abandoned\n"))
          (with-temp-file file-paused (insert "#+title: Paused Plan\n"))
          (with-temp-file file-active (insert "#+title: Active Note\n"))
          (cl-letf (((symbol-function 'orgx-denote-files)
                     (lambda () (list file-completed file-abandoned file-paused file-active))))
            (let ((orgx-denote-agenda-suppress-completed t)
                  (orgx-denote-agenda-suppress-halted t))
              (should (equal (list file-active) (orgx-denote-composite-files))))
            (let ((orgx-denote-agenda-suppress-completed t)
                  (orgx-denote-agenda-suppress-halted nil))
              (should (equal (list file-abandoned file-paused file-active)
                             (orgx-denote-composite-files))))
            (let ((orgx-denote-agenda-suppress-completed nil)
                  (orgx-denote-agenda-suppress-halted nil))
              (should (equal (list file-completed file-abandoned file-paused file-active)
                             (orgx-denote-composite-files))))
            ;; Completed plans view excludes halted/abandoned; halted plans view finds them.
            (should (equal (list file-completed) (orgx-denote-completed-plan-files)))
            (should (equal (list file-abandoned file-paused) (orgx-denote-halted-plan-files)))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-dc-command-structure-test ()
  "The 'dc' composite agenda uses single-pass by default and supports 5-block fallback."
  (let ((org-agenda-custom-commands nil)
        (orgx-denote-composite-single-pass t))
    (orgx-denote-setup-agenda-commands)
    (let ((dc-cmd (assoc "dc" org-agenda-custom-commands)))
      (should dc-cmd)
      (should (equal "Denote Composite Agenda" (nth 1 dc-cmd)))
      (should (eq 'orgx-denote-agenda-composite-view (nth 2 dc-cmd)))))
  (let ((org-agenda-custom-commands nil)
        (orgx-denote-composite-single-pass nil))
    (orgx-denote-setup-agenda-commands)
    (let ((dc-cmd (assoc "dc" org-agenda-custom-commands)))
      (should dc-cmd)
      (should (equal "Denote Composite Agenda" (nth 1 dc-cmd)))
      (let ((blocks (nth 2 dc-cmd)))
        (should (= 5 (length blocks)))
        (should (equal "Human questions" (cadr (assq 'org-agenda-overriding-header (nth 2 (nth 0 blocks))))))
        (should (equal "Pending Considerations" (cadr (assq 'org-agenda-overriding-header (nth 2 (nth 1 blocks))))))
        (should (equal "Active Tasks" (cadr (assq 'org-agenda-overriding-header (nth 2 (nth 2 blocks))))))
        (should (equal "Tasks" (cadr (assq 'org-agenda-overriding-header (nth 2 (nth 3 blocks))))))
        (should (equal "Agent tasks" (cadr (assq 'org-agenda-overriding-header (nth 2 (nth 4 blocks))))))))))

(ert-deftest orgx-denote-dx-command-structure-test ()
  "The 'dx' completed-plans agenda command scopes to completed plan files."
  (let ((org-agenda-custom-commands nil))
    (orgx-denote-setup-agenda-commands)
    (let ((dx-cmd (assoc "dx" org-agenda-custom-commands)))
      (should dx-cmd)
      (should (equal "Completed Plans" (nth 1 dx-cmd)))
      (should (equal '(org-agenda-files (orgx-denote-completed-plan-files))
                     (assq 'org-agenda-files (nth 3 dx-cmd)))))))

;;; Open-items capture

(defun orgx-denote-test--write (dir name content)
  "Write CONTENT to NAME in DIR and return the full path."
  (let ((path (expand-file-name name dir)))
    (write-region content nil path nil 'silent)
    path))

(ert-deftest orgx-denote-capture-helpers-test ()
  "File id, title and open-item counting read denote notes correctly."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (note (orgx-denote-test--write
                dir "20261101T100000--a-note__x.org"
                "#+title: A [Note] 100%\n* TODO one\n* DONE two\n** NEXT three\n")))
    (unwind-protect
        (progn
          (should (equal "20261101T100000" (orgx-denote--file-id note)))
          (should-not (orgx-denote--file-id "/tmp/plain.org"))
          (should (equal "A [Note] 100%" (orgx-denote--file-title note)))
          (should (orgx-denote--has-open-items-p note '("TODO")))
          (should (orgx-denote--has-open-items-p note '("NEXT")))
          (should-not (orgx-denote--has-open-items-p note '("WAIT")))
          (should-not (orgx-denote--has-open-items-p note '("todo"))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-peer-linked-ids-test ()
  "Only direct children of the target heading count as linked peers."
  (with-temp-buffer
    (org-mode)
    (insert "* Target\n"
            "** [[denote:20261101T100000][One]]\n"
            "*** [[denote:20261101T110000][Nested]]\n"
            "** Plain\n"
            "* Other\n"
            "** [[denote:20261101T120000][Elsewhere]]\n")
    (goto-char (point-min))
    (should (equal '("20261101T100000") (orgx-denote--peer-linked-ids)))
    (goto-char (point-min))
    (insert "* [[denote:20261101T130000][Top]]\n")
    (goto-char (point-min))
    (insert "preamble\n")
    (goto-char (point-min))
    (should (equal '("20261101T130000") (orgx-denote--peer-linked-ids)))))

(ert-deftest orgx-denote-capture-open-items-test ()
  "Capture builds one link heading per note with open items, deduping peers."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (open (orgx-denote-test--write
                dir "20261101T100000--open__x.org" "#+title: Open\n* TODO a\n"))
         (linked (orgx-denote-test--write
                  dir "20261101T110000--linked__x.org" "#+title: Linked\n* TODO b\n"))
         (closed (orgx-denote-test--write
                  dir "20261101T120000--closed__x.org" "#+title: Closed\n* DONE c\n"))
         (target (orgx-denote-test--write
                  dir "target.org" "* Inbox\n** [[denote:20261101T110000][Linked]]\n"))
         (captured nil))
    (unwind-protect
        (cl-letf (((symbol-function 'denote-retrieve-filename-keywords-as-list)
                   (lambda (_) nil))
                  ((symbol-function 'completing-read-multiple)
                   (lambda (&rest _) nil))
                  ((symbol-function 'org-refile-get-location)
                   (lambda (&rest _) (list "Inbox" target nil 1)))
                  ((symbol-function 'org-capture)
                   (lambda (&rest _)
                     (setq captured (nth 4 (car org-capture-templates))))))
          (let ((orgx-denote-capture-dedupe 'skip))
            (orgx-denote-capture-open-items (list open linked closed)))
          (should (equal "* [[denote:20261101T100000][Open]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T100000\n:END:" captured))
          (let ((orgx-denote-capture-dedupe 'include))
            (orgx-denote-capture-open-items (list open linked closed)))
          (should (equal (concat "* [[denote:20261101T100000][Open]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T100000\n:END:\n"
                                 "* [[denote:20261101T110000][Linked]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T110000\n:END:")
                         captured)))
      (when (get-file-buffer target)
        (kill-buffer (get-file-buffer target)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-open-note-files-test ()
  "Notes need an id, every requested tag, and a heading in the keywords."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (tagged (orgx-denote-test--write
                  dir "20261101T100000--tagged__work_x.org" "* TODO a\n"))
         (untagged (orgx-denote-test--write
                    dir "20261101T110000--untagged.org" "* TODO b\n"))
         (waiting (orgx-denote-test--write
                   dir "20261101T120000--waiting__work.org" "* WAIT c\n"))
         (no-id (orgx-denote-test--write dir "plain__work.org" "* TODO d\n"))
         (all (list tagged untagged waiting no-id)))
    (unwind-protect
        (cl-letf (((symbol-function 'denote-retrieve-filename-keywords-as-list)
                   (lambda (file)
                     (when (string-match "__\\([a-z_]+\\)\\.org\\'" file)
                       (split-string (match-string 1 file) "_")))))
          (should (equal (list tagged untagged) (orgx-denote--open-note-files all nil '("TODO"))))
          (should (equal (list tagged) (orgx-denote--open-note-files all '("work") '("TODO"))))
          (should (equal (list waiting) (orgx-denote--open-note-files all '("work") '("WAIT"))))
          (should-not (orgx-denote--open-note-files all '("work" "other") '("TODO"))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-target-marker-test ()
  "A refile target with a position gives that heading; without, the file start."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (file (orgx-denote-test--write dir "t.org" "* One\n* Two\n")))
    (unwind-protect
        (progn
          (should (= 7 (marker-position (orgx-denote--target-marker (list "Two" file nil 7)))))
          (should (= 1 (marker-position (orgx-denote--target-marker (list "t.org" file nil nil))))))
      (when (get-file-buffer file)
        (kill-buffer (get-file-buffer file)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-unlinked-files-test ()
  "Linked notes are dropped, kept, or chosen according to the dedupe setting."
  (let* ((a "/d/20261101T100000--a.org")
         (b "/d/20261101T110000--b.org")
         (files (list a b))
         (linked '("20261101T110000")))
    (let ((orgx-denote-capture-dedupe 'skip))
      (should (equal (list a) (orgx-denote--unlinked-files files linked))))
    (let ((orgx-denote-capture-dedupe 'include))
      (should (equal files (orgx-denote--unlinked-files files linked))))
    (let ((orgx-denote-capture-dedupe 'prompt))
      (should (equal files (orgx-denote--unlinked-files files nil)))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "skip")))
        (should (equal (list a) (orgx-denote--unlinked-files files linked))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "include")))
        (should (equal files (orgx-denote--unlinked-files files linked))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "choose"))
                ((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) (list "20261101T110000--b.org"))))
        (should (equal files (orgx-denote--unlinked-files files linked))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "choose"))
                ((symbol-function 'completing-read-multiple) (lambda (&rest _) nil)))
        (should (equal (list a) (orgx-denote--unlinked-files files linked)))))))

(ert-deftest orgx-denote-link-headings-test ()
  "Headings link by id, drop brackets from titles and escape percent signs."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (a (orgx-denote-test--write dir "20261101T100000--a.org" "#+title: A [x] 100%\n"))
         (b (orgx-denote-test--write dir "20261101T110000--b.org" "#+title: B\n")))
    (unwind-protect
        (should (equal "* [[denote:20261101T100000][A x 100\\%]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T100000\n:END:\n* [[denote:20261101T110000][B]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T110000\n:END:"
                       (orgx-denote--link-headings (list a b))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-capture-open-items-prompts-test ()
  "Tags, keywords and the empty and fully-linked cases flow through the prompts."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (work (orgx-denote-test--write dir "20261101T100000--work__work.org" "#+title: Work\n* TODO a\n"))
         (home (orgx-denote-test--write dir "20261101T110000--home__home.org" "#+title: Home\n* WAIT b\n"))
         (target (orgx-denote-test--write dir "target.org" "* Inbox\n"))
         (answers nil)
         (captured nil))
    (unwind-protect
        (cl-letf (((symbol-function 'denote-retrieve-filename-keywords-as-list)
                   (lambda (file)
                     (when (string-match "__\\([a-z_]+\\)\\.org\\'" file)
                       (split-string (match-string 1 file) "_"))))
                  ((symbol-function 'orgx-denote-active-files) (lambda () (list work home)))
                  ((symbol-function 'completing-read-multiple)
                   (lambda (&rest _) (pop answers)))
                  ((symbol-function 'org-refile-get-location)
                   (lambda (&rest _) (list "Inbox" target nil 1)))
                  ((symbol-function 'org-capture)
                   (lambda (&rest _)
                     (setq captured (nth 4 (car org-capture-templates))))))
          ;; Tag prompt only (no files given): "home" with keyword prompt empty.
          (setq answers (list '("home") nil))
          (should-error (orgx-denote-capture-open-items) :type 'user-error)
          ;; Keyword prompt names WAIT, so the home note qualifies.
          (setq answers (list '("home") '("WAIT")))
          (orgx-denote-capture-open-items)
          (should (equal "* [[denote:20261101T110000][Home]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T110000\n:END:" captured))
          ;; Explicit files skip the tag prompt, so only the keyword answer is consumed.
          (setq answers (list '("TODO")))
          (orgx-denote-capture-open-items (list work home))
          (should (equal "* [[denote:20261101T100000][Work]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T100000\n:END:" captured))
          ;; Everything already linked under the target is a user-error.
          (with-current-buffer (find-file-noselect target)
            (goto-char (point-max))
            (insert "** [[denote:20261101T100000][Work]]\n"))
          (setq answers (list '("TODO")))
          (let ((orgx-denote-capture-dedupe 'skip))
            (should-error (orgx-denote-capture-open-items (list work)) :type 'user-error)))
      (when (get-file-buffer target)
        (with-current-buffer (get-file-buffer target)
          (set-buffer-modified-p nil))
        (kill-buffer (get-file-buffer target)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-capture-idempotency-done-or-archived-test ()
  "Notes with existing DONE or archived tasks in the target buffer are skipped."
  (let* ((dir (make-temp-file "orgx-denote-cap" t))
         (done-note (orgx-denote-test--write dir "20261101T100000--done__work.org" "#+title: Done Note\n* TODO a\n"))
         (archived-note (orgx-denote-test--write dir "20261101T120000--archived__work.org" "#+title: Archived Note\n* TODO b\n"))
         (open-note (orgx-denote-test--write dir "20261101T140000--open__work.org" "#+title: Open Note\n* TODO c\n"))
         (target (orgx-denote-test--write dir "target.org"
                                          "* Inbox\n** DONE Existing Task\n:PROPERTIES:\n:DENOTE_ID: 20261101T100000\n:END:\n* Archive :ARCHIVE:\n** Old Task [[denote:20261101T120000][Archived Note]]\n"))
         (answers nil)
         (captured nil))
    (unwind-protect
        (cl-letf (((symbol-function 'denote-retrieve-filename-keywords-as-list)
                   (lambda (file)
                     (when (string-match "__\\([a-z_]+\\)\\.org\\'" file)
                       (split-string (match-string 1 file) "_"))))
                  ((symbol-function 'completing-read-multiple)
                   (lambda (&rest _) (pop answers)))
                  ((symbol-function 'org-refile-get-location)
                   (lambda (&rest _) (list "Inbox" target nil 1)))
                  ((symbol-function 'org-capture)
                   (lambda (&rest _)
                     (setq captured (nth 4 (car org-capture-templates))))))
          (setq answers (list '("TODO")))
          ;; When capturing all 3 notes, done-note and archived-note should be skipped
          (orgx-denote-capture-open-items (list done-note archived-note open-note))
          (should (equal "* [[denote:20261101T140000][Open Note]]\n:PROPERTIES:\n:DENOTE_ID: 20261101T140000\n:END:" captured))
          ;; If only done and archived notes are candidates, user-error is raised
          (setq answers (list '("TODO")))
          (should-error (orgx-denote-capture-open-items (list done-note archived-note))
                        :type 'user-error))
      (when (get-file-buffer target)
        (with-current-buffer (get-file-buffer target)
          (set-buffer-modified-p nil))
        (kill-buffer (get-file-buffer target)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-agenda-category-test ()
  "Agenda category returns truncated/padded signature without symbolp error."
  (let ((orgx-denote-agenda-category-width 8))
    (cl-letf (((symbol-function 'denote-retrieve-filename-signature)
               (lambda (f)
                 (cond ((string-match-p "long" f) "1a2b3c4d5e")
                       ((string-match-p "short" f) "1a2")
                       (t nil)))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/short.org")
        (should (equal "1a2     " (orgx-denote-agenda-category))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/long.org")
        (should (equal "1a2b3c4…" (orgx-denote-agenda-category))))
      (with-temp-buffer
        (setq buffer-file-name nil)
        (should (equal "        " (orgx-denote-agenda-category)))))))

(ert-deftest orgx-denote-warm-buffers-and-run-batch-test ()
  "Verify orgx-denote-warm-buffers-and-run visits cold files and runs on-done."
  (let ((dir (make-temp-file "orgx-denote-warm-" t)))
    (unwind-protect
        (let ((f1 (expand-file-name "20260101T000001==1a--one__note.org" dir))
              (f2 (expand-file-name "20260101T000002==1b--two__note.org" dir))
              (done nil))
          (with-temp-file f1 (insert "#+title: One\n* TODO Task 1\n"))
          (with-temp-file f2 (insert "#+title: Two\n* TODO Task 2\n"))
          (should-not (get-file-buffer f1))
          (should-not (get-file-buffer f2))
          (orgx-denote-warm-buffers-and-run
           (list f1 f2)
           (lambda () (setq done t))
           :label "test-warm")
          (should done)
          (should (get-file-buffer f1))
          (should (get-file-buffer f2))
          (kill-buffer (get-file-buffer f1))
          (kill-buffer (get-file-buffer f2)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-warm-buffers-hot-fastpath-test ()
  "When all files are already open, orgx-denote-warm-buffers-and-run invokes on-done synchronously."
  (let ((dir (make-temp-file "orgx-denote-hot-" t)))
    (unwind-protect
        (let ((f1 (expand-file-name "20260101T000001==1a--one__note.org" dir))
              (done nil)
              (gen-called nil))
          (with-temp-file f1 (insert "#+title: One\n"))
          (find-file-noselect f1)
          (let ((noninteractive nil))
            (cl-letf (((symbol-function 'gen-mapc-async)
                       (lambda (&rest _) (setq gen-called t))))
              (orgx-denote-warm-buffers-and-run
               (list f1)
               (lambda () (setq done t))
               :label "hot-test")))
          (should done)
          (should-not gen-called)
          (when (get-file-buffer f1) (kill-buffer (get-file-buffer f1))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-agenda-dispatcher-advice-test ()
  "Verify org-agenda advice extracts and warms denote files before rendering."
  (let ((dir (make-temp-file "orgx-denote-disp-" t)))
    (unwind-protect
        (let* ((f1 (expand-file-name "20260101T000001==1a--one__note.org" dir))
               (org-agenda-custom-commands nil)
               (orig-called nil))
          (with-temp-file f1 (insert "#+title: One\n* TODO Task 1\n"))
          (orgx-denote-setup-agenda-commands)
          (cl-letf (((symbol-function 'orgx-denote-files)
                     (lambda () (list f1))))
            (should-not (get-file-buffer f1))
            (orgx-denote--agenda-dispatcher-advice
             (lambda (&rest _) (setq orig-called t))
             nil "da" nil)
            (should orig-called)
            (should (get-file-buffer f1))
            (kill-buffer (get-file-buffer f1))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-warm-buffers-recovers-fundamental-mode-test ()
  "A buffer open in fundamental-mode must be considered cold and warmed into org-mode."
  (let ((dir (make-temp-file "orgx-denote-fund-" t)))
    (unwind-protect
        (let ((f1 (expand-file-name "20260101T000001==1a--one__note.org" dir))
              (done nil))
          (with-temp-file f1 (insert "#+title: One\n* TODO Task 1\n"))
          (with-current-buffer (find-file-noselect f1)
            (fundamental-mode)
            (should (eq major-mode 'fundamental-mode)))
          (should-not (orgx-denote--file-warmed-p f1))
          (orgx-denote-warm-buffers-and-run
           (list f1)
           (lambda () (setq done t))
           :label "fundamental-test")
          (should done)
          (let ((buf (get-file-buffer f1)))
            (should buf)
            (with-current-buffer buf
              (should (derived-mode-p 'org-mode))))
          (when (get-file-buffer f1) (kill-buffer (get-file-buffer f1))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-ensure-agenda-file-buffer-mode-test ()
  "org-get-agenda-file-buffer advice must ensure org-mode for .org files."
  (let ((dir (make-temp-file "orgx-denote-agenda-buf-" t)))
    (unwind-protect
        (let ((f1 (expand-file-name "20260101T000001==1a--one__note.org" dir)))
          (with-temp-file f1 (insert "#+title: One\n* TODO Task 1\n"))
          (with-current-buffer (find-file-noselect f1)
            (fundamental-mode)
            (should (eq major-mode 'fundamental-mode)))
          (let ((buf (org-get-agenda-file-buffer f1)))
            (should buf)
            (with-current-buffer buf
              (should (derived-mode-p 'org-mode))))
          (when (get-file-buffer f1) (kill-buffer (get-file-buffer f1))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-store-link-non-org-test ()
  "Store a Denote link in a text buffer without invoking Org parsing."
  (unless (require 'denote nil t)
    (ert-skip "Denote is not available"))
  (let* ((denote-directory (make-temp-file "orgx-denote-link-" t))
         (file (expand-file-name "20261119T120000--note__test.md" denote-directory)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "# Note\n"))
          (with-current-buffer (find-file-noselect file)
            (text-mode)
            (let ((org-stored-links nil))
              (cl-letf (((symbol-function 'org-element-at-point)
                         (lambda (&rest _) (error "Unexpected Org parsing"))))
                (should (equal (org-store-link nil)
                               "[[denote:20261119T120000][note]]"))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory denote-directory t))))

(ert-deftest orgx-denote-store-link-org-test ()
  "Org buffers retain Denote's existing heading and custom ID behavior."
  (unless (require 'denote nil t)
    (ert-skip "Denote is not available"))
  (let* ((denote-directory (make-temp-file "orgx-denote-link-" t))
         (file (expand-file-name "20261119T120000--note__test.org" denote-directory)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "* Heading\n:PROPERTIES:\n:CUSTOM_ID: test-id\n:END:\n"))
          (with-current-buffer (find-file-noselect file)
            (org-mode)
            (goto-char (point-min))
            (let ((org-store-link-plist nil))
              (denote-link-ol-store)
              (should (equal (plist-get org-store-link-plist :link)
                             "denote:20261119T120000::#test-id")))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory denote-directory t))))

(ert-deftest orgx-denote-composite-nested-question-test ()
  "The composite agenda renders nested questions and subsequent tasks."
  (let ((file (make-temp-file "orgx-agenda-" nil ".org"
                              "* Parent\n** QUESTION Nested :question:\n*** Context\n* TODO Later\n"))
        (org-todo-keywords '((sequence "TODO" "QUESTION" "|" "DONE")))
        (org-agenda-custom-commands nil))
    (unwind-protect
        (cl-letf (((symbol-function 'orgx-denote-composite-files) (lambda () (list file))))
          (orgx-denote-setup-agenda-commands)
          (org-agenda nil "dc")
          (with-current-buffer org-agenda-buffer-name
            (should (string-match-p "Nested" (buffer-string)))
            (should (string-match-p "Later" (buffer-string)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest orgx-denote-agenda-buffer-mode-check-test ()
  "Agenda filters inspect the file buffer, not the calling buffer."
  (let ((file (make-temp-file "orgx-mode-" nil ".org" "* Test\n")))
    (unwind-protect
        (let ((buffer (find-file-noselect file)))
          (with-current-buffer buffer
            (org-mode)
            (setq-local orgx-test-unchanged 'present))
          (with-temp-buffer
            (fundamental-mode)
            (orgx--ensure-agenda-file-buffer-mode buffer)
            (orgx-denote--ensure-agenda-file-buffer-mode buffer))
          (with-current-buffer buffer
            (should (eq orgx-test-unchanged 'present))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest orgx-denote-agenda-buffer-mode-repair-test ()
  "Agenda filters repair a non-Org file buffer even when the caller is Org."
  (let ((file (make-temp-file "orgx-mode-" nil ".org" "* Test\n")))
    (unwind-protect
        (let ((buffer (find-file-noselect file)))
          (with-temp-buffer
            (org-mode)
            (with-current-buffer buffer (fundamental-mode))
            (orgx--ensure-agenda-file-buffer-mode buffer)
            (should (with-current-buffer buffer (derived-mode-p 'org-mode)))
            (with-current-buffer buffer (fundamental-mode))
            (orgx-denote--ensure-agenda-file-buffer-mode buffer)
            (should (with-current-buffer buffer (derived-mode-p 'org-mode)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest orgx-denote-warm-schedules-yielding-timer-test ()
  "Cold agenda warmup schedules ordinary timers in small chunks."
  (let ((noninteractive nil)
        recorded)
    (cl-letf (((symbol-function 'orgx-denote--file-warmed-p) #'ignore)
              ((symbol-function 'gen-mapc-async)
               (lambda (_fn _items &rest options) (setq recorded options))))
      (orgx-denote-warm-buffers-and-run '("/tmp/cold.org") #'ignore)
      (should (= (plist-get recorded :chunk-size) 5))
      (should-not (plist-get recorded :idle))
      (should (> (plist-get recorded :delay) 0)))))

(ert-deftest orgx-denote-agenda-async-context-test ()
  "The delayed agenda callback keeps its original buffer and dynamic settings."
  (let ((origin (generate-new-buffer " *orgx-agenda-origin*"))
        callback captured)
    (unwind-protect
        (progn
          (with-current-buffer origin
            (let ((org-agenda-custom-commands '(("dc" "Composite" nil ((org-agenda-files (list "/tmp/a.org"))))))
                  (org-agenda-files '("/tmp/special.org")))
              (cl-letf (((symbol-function 'orgx-denote--file-warmed-p) #'ignore)
                        ((symbol-function 'orgx-denote-warm-buffers-and-run)
                         (lambda (_files on-done &rest _) (setq callback on-done))))
                (orgx-denote--agenda-dispatcher-advice
                 (lambda (&rest _) (setq captured (list (current-buffer)
                                                       org-agenda-custom-commands
                                                       org-agenda-files)))
                 nil "dc" nil))))
          (with-temp-buffer (funcall callback))
          (should (eq (car captured) origin))
          (should (equal (caar (cadr captured)) "dc"))
          (should (equal (nth 2 captured) '("/tmp/special.org"))))
      (kill-buffer origin))))

(ert-deftest orgx-denote-agenda-warms-other-custom-views-test ()
  "Custom file-scoped views are warmed even when their key is not Denote's."
  (let ((org-agenda-custom-commands '(("z" "Custom" todo "" ((org-agenda-files (list "/tmp/a.org"))))))
        warmed)
    (cl-letf (((symbol-function 'orgx-denote--file-warmed-p) #'ignore)
              ((symbol-function 'orgx-denote-warm-buffers-and-run)
               (lambda (files _callback &rest _) (setq warmed files))))
      (orgx-denote--agenda-dispatcher-advice #'ignore nil "z" nil)
      (should (equal warmed '("/tmp/a.org"))))))

(ert-deftest orgx-denote-warm-allows-other-timers-test ()
  "Warmup yields to other timer callbacks before processing every file."
  (require 'gen)
  (let ((noninteractive nil)
        (orgx-denote-agenda-warm-chunk-size 1)
        (orgx-denote-agenda-warm-delay 0.01)
        (processed 0)
        (observed nil)
        (finished nil))
    (cl-letf (((symbol-function 'orgx-denote--file-warmed-p) #'ignore)
              ((symbol-function 'orgx-denote--visit-file)
               (lambda (_file) (setq processed (1+ processed)))))
      (run-at-time 0.015 nil (lambda () (setq observed processed)))
      (orgx-denote-warm-buffers-and-run
       '("/tmp/a.org" "/tmp/b.org" "/tmp/c.org" "/tmp/d.org")
       (lambda () (setq finished t)))
      (let ((deadline (+ (float-time) 3)))
        (while (and (not finished) (< (float-time) deadline))
          (accept-process-output nil 0.01)))
      (should finished)
      (should observed)
      (should (< observed 4)))))

(ert-deftest orgx-denote-file-active-todos-test ()
  "Summary plist counts active TODOs, ignores DONE, and sets marker."
  (let* ((dir (make-temp-file "orgx-todo-files-" t))
         (f-active (expand-file-name "20261120T100000--active-note.org" dir))
         (f-done (expand-file-name "20261120T110000--done-note.org" dir))
         (f-plain (expand-file-name "plain-notes.org" dir))
         (org-todo-keywords '((sequence "TODO" "INPROGRESS" "|" "DONE"))))
    (unwind-protect
        (progn
          (with-temp-file f-active
            (insert "#+title: Active Note\n* DONE Finished\n* INPROGRESS Work\n* TODO Next\n"))
          (with-temp-file f-done
            (insert "#+title: Done Note\n* DONE Completed\n"))
          (with-temp-file f-plain
            (insert "#+title: Plain Org\n* TODO Standalone item\n"))
          (let ((active-info (orgx-denote--file-active-todos f-active))
                (plain-info (orgx-denote--file-active-todos f-plain)))
            (should active-info)
            (should (equal "20261120T100000--active-note.org" (plist-get active-info :name)))
            (should (equal "Active Note" (plist-get active-info :title)))
            (should (= 2 (plist-get active-info :count)))
            (should (equal '("INPROGRESS" "TODO") (plist-get active-info :states)))
            (should (markerp (plist-get active-info :marker)))
            (with-current-buffer (marker-buffer (plist-get active-info :marker))
              (goto-char (plist-get active-info :marker))
              (should (looking-at-p "\\* INPROGRESS Work")))
            (should-not (orgx-denote--file-active-todos f-done))
            (should plain-info)
            (should (equal "plain-notes.org" (plist-get plain-info :name)))))
      (dolist (f (list f-active f-done f-plain))
        (when-let* ((buf (get-file-buffer f))) (kill-buffer buf)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-agenda-todo-files-view-test ()
  "The df agenda view lists files with active TODOs sorted by file name."
  (let* ((dir (make-temp-file "orgx-agenda-todo-files-" t))
         (f-b (expand-file-name "20261120T100000--beta.org" dir))
         (f-a (expand-file-name "20261119T100000--alpha.org" dir))
         (f-done (expand-file-name "20261118T100000--done.org" dir))
         (f-other (expand-file-name "inbox.org" dir))
         (org-todo-keywords '((sequence "TODO" "INPROGRESS" "|" "DONE")))
         (org-agenda-custom-commands nil))
    (unwind-protect
        (progn
          (with-temp-file f-b
            (insert "#+title: Beta\n* TODO Task 1\n* INPROGRESS Task 2\n"))
          (with-temp-file f-a
            (insert "#+title: Alpha\n* TODO Only task\n"))
          (with-temp-file f-done
            (insert "#+title: Done\n* DONE Nothing left\n"))
          (with-temp-file f-other
            (insert "#+title: Inbox\n* TODO Non-denote task\n"))
          (cl-letf (((symbol-function 'orgx-denote-composite-files)
                     (lambda () (list f-b f-done f-a))))
            (orgx-denote-setup-agenda-commands)
            (org-agenda nil "df")
            (with-current-buffer org-agenda-buffer-name
              (let ((text (buffer-string)))
                (should (string-match-p "Denote Files with Active TODOs" text))
                (should (string-match-p "  Alpha  " text))
                (should (string-match-p "  Beta  " text))
                (should-not (string-match-p "20261118T100000--done\\.org" text))
                ;; Alpha sorts before Beta by file name
                (should (< (string-match "  Alpha  " text)
                           (string-match "  Beta  " text)))
                ;; Marker is attached to the file line
                (goto-char (point-min))
                (search-forward "  Alpha  ")
                (should (markerp (org-get-at-bol 'org-marker))))))
          ;; Prefix arg in orgx-denote-agenda-todo-files scans org-agenda-files
          (let ((org-agenda-files (list f-other f-done)))
            (orgx-denote-agenda-todo-files '(4))
            (with-current-buffer org-agenda-buffer-name
              (let ((text (buffer-string)))
                (should (string-match-p "  Inbox  " text))
                (should-not (string-match-p "20261118T100000--done\\.org" text))))))
      (dolist (f (list f-b f-a f-done f-other))
        (when-let* ((buf (get-file-buffer f))) (kill-buffer buf)))
      (delete-directory dir t))))

(ert-deftest orgx-denote-parse-frontmatter-keywords-test ()
  "Frontmatter parser is case-insensitive and ignores lines after first heading."
  (with-temp-buffer
    (insert "#+title: My Note\n"
            "#+filetags: :agent:plan:\n"
            "#+Execution_Status: complete\n"
            "* Heading\n"
            "#+execution_status: abandoned\n"
            "#+filetags: :ignored:\n")
    (let ((kws (orgx-denote--parse-frontmatter-keywords
                '("TITLE" "FILETAGS" "EXECUTION_STATUS"))))
      (should (equal '("My Note") (alist-get "TITLE" kws nil nil #'string-equal)))
      (should (equal '(":agent:plan:") (alist-get "FILETAGS" kws nil nil #'string-equal)))
      (should (equal '("complete")
                     (alist-get "EXECUTION_STATUS" kws nil nil #'string-equal))))))

(ert-deftest orgx-denote-scoped-files-test ()
  "orgx-denote-scoped-files filters by signature prefix, tags, and suppression."
  (let ((dir (make-temp-file "orgx-denote-scoped-" t)))
    (unwind-protect
        (let ((f-agent (expand-file-name "20260101T000000==7a1--plan__agent_plan.org" dir))
              (f-agent-x (expand-file-name "20260101T000001==7a2--done__agent_plan_x.org" dir))
              (f-work (expand-file-name "20260101T000002==2a1--scope__casap_scope.org" dir))
              (f-fic (expand-file-name "20260101T000003==5f1--story__fiction_manuscript.org" dir))
              (f-clip (expand-file-name "20260101T000004==1a1--clip__clippings_reference.org" dir)))
          (dolist (f (list f-agent f-agent-x f-work f-fic f-clip))
            (with-temp-file f (insert "#+title: Note\n")))
          (cl-letf (((symbol-function 'orgx-denote-files)
                     (lambda () (list f-agent f-agent-x f-work f-fic f-clip))))
            (should (equal (list f-agent)
                           (orgx-denote-scoped-files :signature-prefixes '("7"))))
            (should (equal (list f-agent f-agent-x)
                           (orgx-denote-scoped-files :signature-prefixes '("7") :suppress nil)))
            (should (equal (list f-agent f-work)
                           (orgx-denote-scoped-files :signature-prefixes '("2" "7")
                                                     :exclude-tags '("fiction"))))
            (should (equal (list f-work)
                           (orgx-denote-scoped-files :include-tags '("casap"))))
            (should (null (orgx-denote-scoped-files :signature-prefixes '("1")
                                                    :exclude-tags '("clippings"))))))
      (delete-directory dir t))))

(ert-deftest orgx-denote-scoped-agenda-commands-unique-keys-test ()
  "Signature-scoped denote commands register cleanly without duplicate keys."
  (let ((org-agenda-custom-commands nil))
    (orgx-denote-setup-agenda-commands)
    (let ((keys (mapcar #'car org-agenda-custom-commands)))
      (should (= (length keys) (length (delete-dups (copy-sequence keys)))))
      (dolist (key '("d7" "d2" "dw" "dp" "de"))
        (should (assoc key org-agenda-custom-commands))))))

(ert-deftest orgx-denote-files-cache-reuses-results-test ()
  "Within orgx-denote--call-with-files-cache, orgx-denote-files runs once."
  (let ((calls 0))
    (cl-letf (((symbol-function 'denote-directories)
               (lambda ()
                 (cl-incf calls)
                 nil)))
      (orgx-denote--call-with-files-cache
       (lambda ()
         (orgx-denote-files)
         (orgx-denote-files)
         (orgx-denote-composite-files)))
      (should (= calls 1)))))

(ert-deftest orgx-denote-fast-warm-env-test ()
  "orgx-denote--call-in-fast-warm-env suppresses VC, uniquify, and table shrink."
  (let ((vc-handled-backends '(Git))
        (uniquify-buffer-name-style 'forward)
        (orgx-shrink-tables t)
        (orgx-denote-agenda-warm-inhibit-vc t)
        seen)
    (orgx-denote--call-in-fast-warm-env
     (lambda ()
       (setq seen (list vc-handled-backends
                        uniquify-buffer-name-style
                        orgx-shrink-tables))))
    (should (equal '(nil nil nil) seen))))

(ert-deftest orgx-denote-rg-prefilter-test ()
  "Ripgrep prefilter keeps active and modified files and drops empty notes."
  (when (executable-find "rg")
    (let* ((dir (make-temp-file "orgx-rg-prefilter-" t))
           (f-todo (expand-file-name "20260101T000000==7a1--todo.org" dir))
           (f-q (expand-file-name "20260101T000001==7a2--q.org" dir))
           (f-empty (expand-file-name "20260101T000002==7a3--empty.org" dir))
           (f-mod (expand-file-name "20260101T000003==7a4--mod.org" dir)))
      (unwind-protect
          (progn
            (with-temp-file f-todo (insert "#+title: Todo\n* TODO Work\n"))
            (with-temp-file f-q (insert "#+title: Q\n* Ask :question:\n"))
            (with-temp-file f-empty (insert "#+title: Empty\n* DONE Finished\n"))
            (with-temp-file f-mod (insert "#+title: Mod\n* Plain\n"))
            (with-current-buffer (find-file-noselect f-mod)
              (goto-char (point-max))
              (insert "* TODO Unsaved\n"))
            (cl-letf (((symbol-function 'denote-directories) (lambda () (list dir))))
              (let ((orgx-denote-agenda-prefilter-with-rg t))
                (should (equal (list f-todo f-q f-mod)
                               (orgx-denote-prefilter-active-files
                                (list f-todo f-q f-empty f-mod)))))
              (let ((orgx-denote-agenda-prefilter-with-rg nil))
                (should (= 4 (length (orgx-denote-prefilter-active-files
                                      (list f-todo f-q f-empty f-mod))))))))
        (when-let* ((buf (get-file-buffer f-mod)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (delete-directory dir t)))))

(ert-deftest orgx-denote-composite-single-pass-test ()
  "Single-pass composite collector buckets entries and respects tag inheritance."
  (let* ((dir (make-temp-file "orgx-single-pass-" t))
         (f-a (expand-file-name "20260101T000000==7a1--a.org" dir))
         (org-todo-keywords '((sequence "TODO" "INPROGRESS" "QUESTION" "CONSIDER" "|" "DONE" "ANSWERED")))
         (org-agenda-custom-commands nil))
    (unwind-protect
        (progn
          (with-temp-file f-a
            (insert "#+title: A\n"
                    "* QUESTION Ask human :question:\n"
                    "* ANSWERED Done human :question:\n"
                    "* CONSIDER Weigh option\n"
                    "* Parent :agent:\n"
                    "** TODO Inherited agent task\n"
                    "* INPROGRESS Active human task\n"))
          (let ((org-agenda-files (list f-a))
                (orgx-denote-agenda-use-tag-inheritance t))
            (orgx-denote-agenda-composite-view)
            (with-current-buffer org-agenda-buffer-name
              (let ((text (buffer-string)))
                (should (string-match-p "Human questions" text))
                (should (string-match-p "Ask human" text))
                (should-not (string-match-p "Done human" text))
                (should (string-match-p "Weigh option" text))
                (should (string-match-p "Active Tasks" text))
                (should (string-match-p "Active human task" text))
                (should (string-match-p "Agent tasks\\(?:.\\|\n\\)*Inherited agent task" text)))))
          (let ((org-agenda-files (list f-a))
                (orgx-denote-agenda-use-tag-inheritance nil))
            (orgx-denote-agenda-composite-view)
            (with-current-buffer org-agenda-buffer-name
              (let ((text (buffer-string)))
                ;; Without inheritance, "Inherited agent task" lands in Tasks instead of Agent tasks.
                (should (string-match-p "Tasks\n.*Inherited agent task\\|Tasks\n.*\n.*Inherited agent task" text))))))
      (when-let* ((buf (get-file-buffer f-a))) (kill-buffer buf))
      (delete-directory dir t))))

(ert-deftest orgx-denote-no-duplicate-agenda-mode-advice-test ()
  "orgx-denote does not add duplicate mode-repair advice when orgx already did."
  (should-not (and (advice-member-p #'orgx--ensure-agenda-file-buffer-mode
                                    'org-get-agenda-file-buffer)
                   (advice-member-p #'orgx-denote--ensure-agenda-file-buffer-mode
                                    'org-get-agenda-file-buffer))))

(ert-deftest orgx-denote-dx-refreshes-done-matcher-test ()
  "`orgx-denote-setup-agenda-commands' rebuilds \"dx\" completed matcher live."
  (let ((org-agenda-custom-commands nil)
        (org-done-keywords '("SHIPPED" "DROPPED")))
    (orgx-denote-setup-agenda-commands)
    (let* ((dx (assoc "dx" org-agenda-custom-commands))
           (completed (car (last (nth 2 dx)))))
      (should (equal (nth 1 completed)
                     "TODO=\"SHIPPED\"|TODO=\"DROPPED\"")))))

(provide 'orgx-denote-test)
;;; orgx-denote-test.el ends here
