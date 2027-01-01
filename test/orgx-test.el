;;; orgx-test.el --- Tests for orgx.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'org)
(require 'orgx)
(require 'loaddefs-gen)

(defvar denote-directory)
(defvar org-annotate-file-storage-file)
(defvar deft-directory)
(declare-function orgx-capture-shell-execute-command "orgx-capture-shell")

;; orgx-loaddefs.el is a generated, gitignored convenience file (same
;; purpose as magit-autoloads.el / org-loaddefs.el: using the package
;; straight from a source checkout without package.el). Regenerate it
;; fresh here rather than committing it, so it can never go stale.
(let* ((orgx-dir (file-name-directory (locate-library "orgx")))
       (loaddefs-file (expand-file-name "orgx-loaddefs.el" orgx-dir)))
  (loaddefs-generate orgx-dir loaddefs-file)
  (load loaddefs-file nil t))

(defun orgx-test--org-mode ()
  "Enter `org-mode' without running `org-mode-hook'.
Other tests may leave `orgx-mode-turn-on' on the hook."
  (let ((org-mode-hook nil))
    (org-mode)))

(ert-deftest orgx-date-now-test ()
  "Test formatting of current date timestamp."
  (let ((long-now (orgx-date-now))
        (short-now (orgx-date-now :short t)))
    (should (string-match-p "^<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [0-9]\\{2\\}:[0-9]\\{2\\}:[0-9]\\{2\\} [^>]+>$" long-now))
    (should (string-match-p "^<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}>$" short-now))))

(ert-deftest orgx-insert-date-test ()
  "Test inserting Org date stamps at point."
  (with-temp-buffer
    (orgx-insert-date)
    (should (string-match-p "^<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+>$" (buffer-string))))
  (with-temp-buffer
    (orgx-insert-date '(4))
    (should (string-match-p "^<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}>$" (buffer-string))))
  (with-temp-buffer
    (orgx-insert-date '(16))
    (should (string-match-p "^\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [A-Za-z]+ [0-9]\\{2\\}:[0-9]\\{2\\}\\]$" (buffer-string))))
  (should (eq #'orgx-insert-date (keymap-lookup orgx-command-map "d"))))

(ert-deftest orgx-done-state-match-test ()
  "Test done state match generator."
  (let ((org-done-keywords '("DONE" "CANCELLED")))
    (let ((match (orgx-done-state-match)))
      (should (string-equal match "/DONE|CANCELLED")))))

(ert-deftest orgx-archive-done-direct-children-test ()
  "Archive direct children, leaving nested tasks and other branches alone."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* Parent\n** DONE First\n** TODO Open\n*** DONE Nested\n** DONE Second\n** Archive :ARCHIVE:\n*** DONE Old\n* Other\n** DONE Outside\n")
    (goto-char (point-min))
    (orgx-archive-done-tasks-to-archive-sibling)
    (should (string-match-p "\\*\\* TODO Open\n\\*\\*\\* DONE Nested" (buffer-string)))
    (should (string-match-p "\\*\\*\\* DONE Old" (buffer-string)))
    (should (string-match-p "\\* Other\n\\*\\* DONE Outside" (buffer-string)))
    (should (string-match-p "\\*\\*\\* DONE First" (buffer-string)))
    (should (string-match-p "\\*\\*\\* DONE Second" (buffer-string)))))

(ert-deftest orgx-archive-done-direct-siblings-test ()
  "At a leaf, archive completed siblings without descending into them."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* Parent\n** TODO Here\n** DONE First\n** TODO Open\n*** DONE Nested\n** DONE Second\n* Other\n** DONE Outside\n")
    (goto-char (point-min))
    (forward-line 1)
    (orgx-archive-done-tasks-to-archive-sibling)
    (should (string-match-p "\\*\\* TODO Open\n\\*\\*\\* DONE Nested" (buffer-string)))
    (should (string-match-p "\\* Other\n\\*\\* DONE Outside" (buffer-string)))
    (should (string-match-p "\\*\\*\\* DONE First" (buffer-string)))
    (should (string-match-p "\\*\\*\\* DONE Second" (buffer-string)))))

(ert-deftest orgx-archive-done-top-level-test ()
  "At a top-level leaf, archive only completed top-level headings."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* TODO Here\n* TODO Open\n** DONE Nested\n* DONE Finished\n")
    (goto-char (point-min))
    (orgx-archive-done-tasks-to-archive-sibling)
    (should (string-match-p "\\* TODO Open\n\\*\\* DONE Nested" (buffer-string)))
    (should (string-match-p "\\*\\* DONE Finished" (buffer-string)))))

(ert-deftest orgx-archive-done-top-level-with-subtasks-test ()
  "On a top-level task that has subtasks, archive completed top-level siblings."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* DONE Completed Task\n** Child note or subtask\n* TODO Ongoing Task\n* DONE Another Done\n* Archive :ARCHIVE:\n")
    (goto-char (point-min))
    (orgx-archive-done-tasks-to-archive-sibling)
    (should (string-match-p "\\* TODO Ongoing Task" (buffer-string)))
    (should (string-match-p "\\* Archive :ARCHIVE:\n\\*\\* DONE Another Done" (buffer-string)))
    (should (string-match-p "\\*\\* DONE Completed Task\n:PROPERTIES:" (buffer-string)))
    (should (string-match-p "\\*\\*\\* Child note or subtask" (buffer-string)))))

(ert-deftest orgx-archive-done-skipped-level-and-region-test ()
  "Use actual parentage and ignore an active region during archiving."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* Parent\n*** DONE Direct\n*** TODO Open\n***** DONE Nested\n* DONE Outside\n")
    (goto-char (point-min))
    (set-mark (point-max))
    (let ((transient-mark-mode t)
          (mark-active t))
      (orgx-archive-done-tasks-to-archive-sibling))
    (should (string-match-p "\\*\\*\\* TODO Open\n\\*\\*\\*\\*\\* DONE Nested" (buffer-string)))
    (should (string-match-p "\\* DONE Outside" (buffer-string)))
    (should (string-match-p "\\*\\*\\*\\* DONE Direct" (buffer-string)))))

(ert-deftest orgx-autoload-capture-test ()
  "Test that orgx-capture is autoloaded on demand."
  (should (fboundp 'orgx-capture))
  (should (fboundp 'orgx-capture-shell)))

(ert-deftest orgx-mode-visual-line-default-test ()
  "orgx-mode enables visual-line-mode and disabling it restores the buffer."
  (let ((orgx--setup-done t))
    (with-temp-buffer
      (orgx-test--org-mode)
      (should orgx-use-visual-line)
      (orgx-mode 1)
      (should visual-line-mode)
      (orgx-mode -1)
      (should-not visual-line-mode))))

(ert-deftest orgx-mode-visual-line-disabled-test ()
  "Setting `orgx-use-visual-line' to nil leaves visual-line-mode off."
  (let ((orgx--setup-done t)
        (orgx-use-visual-line nil))
    (with-temp-buffer
      (orgx-test--org-mode)
      (orgx-mode 1)
      (should-not visual-line-mode)
      (orgx-mode -1)
      (should-not visual-line-mode))))

(ert-deftest orgx-mode-visual-line-preserves-existing-test ()
  "A visual-line-mode the user enabled is not turned off by orgx-mode."
  (let ((orgx--setup-done t))
    (with-temp-buffer
      (orgx-test--org-mode)
      (visual-line-mode 1)
      (orgx-mode 1)
      (orgx-mode -1)
      (should visual-line-mode))))

;;; Table shrinking

(defconst orgx-test--wide-table
  (concat "| a | b | c |\n|---+---+---|\n"
          "| 12345678901234567890123456789012345678901234567890 | x | <5> |\n"
          "| y | z | 1234567890 |\n")
  "Table with a wide column 1, narrow column 2 and cookie'd column 3.")

(defmacro orgx-test--with-table (text &rest body)
  "Run BODY in an `org-mode' buffer with TEXT, shrink advice and width 10."
  (declare (indent 1))
  `(let ((orgx--setup-done t)
         (orgx-table-shrink-width 10)
         (orgx-shrink-tables t))
     (advice-add 'org-table--shrink-field :filter-args #'orgx--ad-table-shrink-field)
     (unwind-protect
         (with-temp-buffer
           (insert ,text)
           (orgx-test--org-mode)
           ,@body)
       (advice-remove 'org-table--shrink-field #'orgx--ad-table-shrink-field))))

(defun orgx-test--shrunk (&optional pos)
  "Return the shrunk columns of the table at POS (default buffer start)."
  (goto-char (or pos (point-min)))
  (org-table--list-shrunk-columns))

(defun orgx-test--hidden-chars ()
  "Return the number of characters under table-column-hide overlays."
  (cl-loop for o in (overlays-in (point-min) (point-max))
           when (eq (overlay-get o 'org-overlay-type) 'table-column-hide)
           sum (- (overlay-end o) (overlay-start o))))

(ert-deftest orgx-table-shrink-display-only-test ()
  (orgx-test--with-table orgx-test--wide-table
    (set-buffer-modified-p nil)
    (orgx-mode 1)
    (should (equal (orgx-test--shrunk) '(1 3)))
    (should (equal (buffer-string) orgx-test--wide-table))
    (should-not (buffer-modified-p))))

(ert-deftest orgx-table-shrink-leaves-narrow-columns-test ()
  (orgx-test--with-table "| a | b |\n|---+---|\n| 1 | 2 |\n"
    (orgx-mode 1)
    (should-not (orgx-test--shrunk))
    (should (= 0 (orgx-test--hidden-chars)))))

(ert-deftest orgx-table-wide-columns-test ()
  (orgx-test--with-table orgx-test--wide-table
    (goto-char (point-min))
    (should (equal (orgx--table-wide-columns 10) '(1)))
    (should (equal (orgx--table-wide-columns 0) '(1 2)))
    (should (equal (orgx--table-wide-columns 100) nil))))

(ert-deftest orgx-table-wide-columns-counts-display-width-test ()
  "Wide (CJK) characters count double."
  (orgx-test--with-table "| a |\n|---|\n| 你好你好你好 |\n"
    (goto-char (point-min))
    (should (equal (orgx--table-wide-columns 10) '(1)))
    (should (equal (orgx--table-wide-columns 12) nil))))

(ert-deftest orgx-table-shrink-uses-configured-width-test ()
  (orgx-test--with-table "| a |\n|---|\n| 12345678901234567890 |\n"
    (orgx-mode 1)
    (let ((hidden-at-10 (orgx-test--hidden-chars)))
      (orgx-mode -1)
      (let ((orgx-table-shrink-width 5))
        (orgx-mode 1)
        (should (> (orgx-test--hidden-chars) hidden-at-10))))))

;; Realigning changes cell padding, so compare against a table that was
;; aligned before shrinking.
(ert-deftest orgx-table-shrink-survives-realign-test ()
  "`org-table-align' must not collapse default-width columns to one character."
  (let (expected)
    (orgx-test--with-table orgx-test--wide-table
      (goto-char (point-min))
      (org-table-align)
      (orgx-mode 1)
      (setq expected (orgx-test--hidden-chars)))
    (orgx-test--with-table orgx-test--wide-table
      (orgx-mode 1)
      (goto-char (point-min))
      (org-table-align)
      (should (equal (orgx-test--shrunk) '(1 3)))
      (should (> expected 0))
      (should (= expected (orgx-test--hidden-chars))))))

(ert-deftest orgx-table-shrink-multiple-tables-test ()
  (orgx-test--with-table (concat orgx-test--wide-table "\ntext\n\n" orgx-test--wide-table)
    (orgx-mode 1)
    (should (equal (orgx-test--shrunk) '(1 3)))
    (should (equal (orgx-test--shrunk (save-excursion (goto-char (point-max))
                                                      (forward-line -2) (point)))
                   '(1 3)))))

(ert-deftest orgx-table-shrink-disabled-test ()
  (orgx-test--with-table orgx-test--wide-table
    (let ((orgx-shrink-tables nil))
      (orgx-mode 1)
      (should (= 0 (orgx-test--hidden-chars)))
      (should-not orgx--tables-shrunk))))

(ert-deftest orgx-table-shrink-deferred-when-unshown-test ()
  (orgx-test--with-table orgx-test--wide-table
    (let ((noninteractive nil)
          (orgx-defer-table-shrink t))
      (orgx-mode 1)
      (should (= 0 (orgx-test--hidden-chars)))
      (should-not orgx--tables-shrunk)
      (should (memq #'orgx--shrink-tables-on-display
                    window-buffer-change-functions))
      (orgx-mode -1)
      (should-not (memq #'orgx--shrink-tables-on-display
                        window-buffer-change-functions)))))

(ert-deftest orgx-table-shrink-teardown-expands-test ()
  (orgx-test--with-table orgx-test--wide-table
    (orgx-mode 1)
    (should (> (orgx-test--hidden-chars) 0))
    (orgx-mode -1)
    (should (= 0 (orgx-test--hidden-chars)))
    (should (equal (buffer-string) orgx-test--wide-table))))

(ert-deftest orgx-table-shrink-teardown-keeps-user-shrink-test ()
  "Shrinking the user did by hand survives turning `orgx-mode' off."
  (orgx-test--with-table orgx-test--wide-table
    (let ((orgx-shrink-tables nil))
      (goto-char (point-min))
      (org-table-shrink)
      (let ((hidden (orgx-test--hidden-chars)))
        (should (> hidden 0))
        (orgx-mode 1)
        (orgx-mode -1)
        (should (= hidden (orgx-test--hidden-chars)))))))

(ert-deftest orgx-table-shrink-command-idempotent-test ()
  (orgx-test--with-table orgx-test--wide-table
    (orgx-table-shrink-wide-columns)
    (let ((n (length (overlays-in (point-min) (point-max)))))
      (orgx-table-shrink-wide-columns)
      (should (= n (length (overlays-in (point-min) (point-max))))))))

(ert-deftest orgx-table-shrink-ignores-non-org-buffers-test ()
  (with-temp-buffer
    (insert orgx-test--wide-table)
    (fundamental-mode)
    (orgx-table-shrink-wide-columns)
    (should (null (overlays-in (point-min) (point-max))))))

(ert-deftest orgx-table-shrink-field-filter-test ()
  (let ((orgx-table-shrink-width 12))
    (with-temp-buffer
      (let ((orgx--setup-done t))
        (orgx-test--org-mode)
        (orgx-mode 1)
        ;; no cookie (width 0): default width
        (should (equal (orgx--ad-table-shrink-field (list 0 "l" 1 2 "x")) '(12 "l" 1 2 "x")))
        ;; explicit cookie width kept
        (should (equal (orgx--ad-table-shrink-field (list 7 "l" 1 2 "x")) '(7 "l" 1 2 "x")))
        ;; disabled values
        (let ((orgx-table-shrink-width 0))
          (should (equal (orgx--ad-table-shrink-field (list 0 "l")) '(0 "l"))))
        (let ((orgx-table-shrink-width nil))
          (should (equal (orgx--ad-table-shrink-field (list 0 "l")) '(0 "l"))))
        (orgx-mode -1)
        ;; outside orgx-mode: untouched
        (should (equal (orgx--ad-table-shrink-field (list 0 "l")) '(0 "l")))))))

(ert-deftest orgx-table-shrink-advice-registered-test ()
  (orgx--enable-advice)
  (unwind-protect
      (should (advice-member-p #'orgx--ad-table-shrink-field 'org-table--shrink-field))
    (orgx--disable-advice))
  (should-not (advice-member-p #'orgx--ad-table-shrink-field 'org-table--shrink-field)))

(ert-deftest orgx-mode-setup-test ()
  "Test that activating orgx-mode applies local settings."
  (with-temp-buffer
    (orgx-test--org-mode)
    (orgx-mode 1)
    (should orgx-mode)
    (should org-return-follows-link)
    (should (eq org-use-speed-commands #'orgx--use-speed-commands))
    (should (memq #'orgx-set-weekday-of-timestamp org-ctrl-c-ctrl-c-hook))
    (should (equal org-blank-before-new-entry '((heading . nil) (plain-list-item . nil))))
    (should org-log-into-drawer)
    (should org-reverse-note-order)
    (should org-fontify-done-headline)
    (should org-provide-todo-statistics)
    (should org-enforce-todo-dependencies)
    (should org-enforce-todo-checkbox-dependencies)
    (should org-fast-tag-selection-include-todo)
    (should (eq org-use-fast-todo-selection 'auto))
    (should (eq org-use-fast-tag-selection 'auto))
    (should (= org-tags-column -70))
    (should (equal org-tags-exclude-from-inheritance '("project")))
    (should org-track-ordered-property-with-tag)
    (orgx-mode -1)
    (should-not orgx-mode)
    (should-not (memq #'orgx-set-weekday-of-timestamp org-ctrl-c-ctrl-c-hook))))

(ert-deftest orgx-mode-managed-settings-revert-test ()
  "Test that orgx-mode cleanly reverts buffer-local settings."
  (with-temp-buffer
    (orgx-test--org-mode)
    (setq-local fill-column 80)
    (setq-local org-tags-column -60)
    (orgx-mode 1)
    (should (= fill-column 72))
    (should (= org-tags-column -70))
    (orgx-mode -1)
    ;; Restored prior local values
    (should (= fill-column 80))
    (should (= org-tags-column -60))
    ;; Variables not local prior to orgx-mode should have local binding removed
    (should-not (local-variable-p 'org-return-follows-link))))

(ert-deftest orgx-gist-keymap-test ()
  "Test that orgx-gist-map is mounted under C-c o g."
  (should (keymapp orgx-gist-map))
  (should (eq orgx-gist-map (keymap-lookup orgx-command-map "g")))
  (should (commandp (keymap-lookup orgx-gist-map "p")))
  (should (commandp (keymap-lookup orgx-gist-map "g"))))

(ert-deftest orgx-link-keymap-test ()
  "Test that orgx-link-map is mounted under C-c o l."
  (should (keymapp orgx-link-map))
  (should (eq orgx-link-map (keymap-lookup orgx-command-map "l")))
  (should (commandp (keymap-lookup orgx-link-map "s")))
  (should (commandp (keymap-lookup orgx-link-map "a")))
  (should (commandp (keymap-lookup orgx-link-map "i")))
  (should (commandp (keymap-lookup orgx-link-map "n"))))

(ert-deftest orgx-archive-keymap-test ()
  "Test that orgx-archive-map is mounted under C-c o f."
  (should (keymapp orgx-archive-map))
  (should (eq orgx-archive-map (keymap-lookup orgx-command-map "f")))
  (should (commandp (keymap-lookup orgx-archive-map "a")))
  (should (commandp (keymap-lookup orgx-archive-map "s")))
  (should (commandp (keymap-lookup orgx-archive-map "d"))))

(ert-deftest orgx-mode-keymaps-test ()
  "Test that orgx-mode-map and orgx-global-mode-map mount orgx-command-map on C-c o."
  (should (keymapp orgx-command-map))
  (should (keymapp orgx-mode-map))
  (should (keymapp orgx-global-mode-map))
  (should (eq orgx-local-command-map (keymap-lookup orgx-mode-map "C-c o")))
  (should (eq orgx-command-map (keymap-lookup orgx-global-mode-map "C-c o"))))

(ert-deftest orgx-command-map-keys-test ()
  "Test that all canonical command keys exist in orgx-command-map."
  (should (eq #'org-agenda (keymap-lookup orgx-command-map "4")))
  (should (eq #'org-capture (keymap-lookup orgx-command-map "k")))
  (should (eq #'org-save-all-org-buffers (keymap-lookup orgx-command-map "s")))
  (should (eq orgx-agenda-map (keymap-lookup orgx-command-map "a")))
  (should (eq #'orgx-agenda-view (keymap-lookup orgx-command-map "a a")))
  (should (eq #'orgx-agenda-files-open (keymap-lookup orgx-command-map "a o")))
  (should (eq #'orgx-agenda-files-reload (keymap-lookup orgx-command-map "a r")))
  (should (eq #'org-agenda (keymap-lookup orgx-command-map "a l")))
  (should (eq #'org-save-all-org-buffers (keymap-lookup orgx-command-map "a s")))
  (should (eq #'org-agenda-kill-all-agenda-buffers (keymap-lookup orgx-command-map "a k")))
  (should (eq #'orgx-agenda-redo-all (keymap-lookup orgx-command-map "a g")))
  (should (eq #'org-narrow-to-subtree (keymap-lookup orgx-command-map "n")))
  (should (eq #'org-refile (keymap-lookup orgx-command-map "r")))
  (should (eq #'widen (keymap-lookup orgx-command-map "w")))
  (should (eq orgx-archive-map (keymap-lookup orgx-command-map "f")))
  (should (eq #'orgx-agenda-files-open (keymap-lookup orgx-command-map "o")))
  (should (eq #'orgx-capture (keymap-lookup orgx-command-map "j")))
  (should (eq #'orgx-agenda-for-file (keymap-lookup orgx-command-map "/")))
  (should (eq #'orgx-capture-shell-toggle (keymap-lookup orgx-command-map "c t")))
  (should (eq #'orgx-capture-shell (keymap-lookup orgx-command-map "c s")))
  (should (eq #'orgx-capture-shell-new (keymap-lookup orgx-command-map "c n")))
  (should (eq #'orgx-capture-shell-switch (keymap-lookup orgx-command-map "c b")))
  (should (eq #'orgx-capture-shell-transient (keymap-lookup orgx-command-map "c x")))
  (should (eq #'orgx-capture-shell-transient (keymap-lookup orgx-command-map "m")))
  (should (eq #'orgx-capture-shell-execute-command (keymap-lookup orgx-command-map "x")))
  (should (eq #'orgx-bulk-todo-state (keymap-lookup orgx-command-map "b b")))
  (should (eq #'orgx-bulk-done (keymap-lookup orgx-command-map "b d")))
  (should (eq #'orgx-bulk-cancel (keymap-lookup orgx-command-map "b c")))
  (should (eq #'orgx-bulk-resume (keymap-lookup orgx-command-map "b r"))))

(ert-deftest orgx-agenda-redo-all-passes-exhaustive-flag-test ()
  "orgx-agenda-redo-all calls org-agenda-redo-all with exhaustive t."
  (let ((called-with :unset))
    (cl-letf (((symbol-function 'org-agenda-redo-all)
               (lambda (&optional exhaustive) (setq called-with exhaustive))))
      (orgx-agenda-redo-all)
      (should (eq called-with t)))))

(ert-deftest orgx-command-map-no-modifiers-test ()
  "Keys under the `C-c o' prefix are plain, lowercase, and not duplicated."
  (let (keys)
    (map-keymap
     (lambda (event _) (push event keys))
     orgx-command-map)
    (should (seq-every-p (lambda (k) (and (characterp k) (not (<= ?A k ?Z)) (zerop (logand k #xfc000000)) (>= k 32))) keys))))

(ert-deftest orgx-global-minor-mode-test ()
  "Test that activating orgx-global-minor-mode runs setup and sets hooks."
  (let ((hook-run nil)
        (orgx--setup-done nil))
    (add-hook 'orgx-setup-hook (lambda () (setq hook-run t)))
    (unwind-protect
        (progn
          (orgx-global-minor-mode 1)
          (should orgx-global-mode)
          (should orgx--setup-done)
          (should hook-run)
          (should (memq #'orgx-mode-turn-on org-mode-hook))
          (should (memq #'orgx-agenda-minor-mode-turn-on org-agenda-mode-hook))
          (should (memq #'orgx-mode-turn-on org-capture-mode-hook))
          (orgx-global-minor-mode -1)
          (should-not orgx-global-mode)
          (should-not (memq #'orgx-mode-turn-on org-mode-hook)))
      (setq orgx-setup-hook nil)
      (orgx-global-minor-mode -1))))

(ert-deftest orgx-mode-triggers-setup-test ()
  "Test that activating orgx-mode triggers orgx-setup if not already done."
  (let ((orgx--setup-done nil)
        (hook-called nil))
    (add-hook 'orgx-setup-hook (lambda () (setq hook-called t)))
    (unwind-protect
        (with-temp-buffer
          (orgx-test--org-mode)
          (orgx-mode 1)
          (should orgx--setup-done)
          (should hook-called)
          (orgx-mode -1))
      (setq orgx-setup-hook nil))))

(ert-deftest orgx-global-mode-revert-settings-test ()
  "Test that disabling orgx-global-mode reverts managed settings."
  (let ((org-agenda-sticky nil)
        (org-agenda-window-setup 'reorganize-frame)
        (org-agenda-default-appointment-duration 30)
        (org-refile-targets nil)
        (orgx--setup-done nil)
        (orgx-global--saved-settings nil))
    (orgx-global-mode 1)
    (should (eq org-agenda-sticky t))
    (should (eq org-agenda-window-setup 'current-window))
    (should (= org-agenda-default-appointment-duration 60))
    (should (equal org-refile-targets '((org-agenda-files :maxlevel . 4))))
    (orgx-global-mode -1)
    (should (eq org-agenda-sticky nil))
    (should (eq org-agenda-window-setup 'reorganize-frame))
    (should (= org-agenda-default-appointment-duration 30))
    (should (null org-refile-targets))))

(ert-deftest orgx-global-mode-defers-while-orgx-is-loading-test ()
  "Avoid recursively requiring Orgx when enabled from Org's load hook."
  (let ((orgx-global-mode nil)
        (orgx-global--initialized nil)
        (load-in-progress t)
        (called nil))
    (cl-letf (((symbol-function 'featurep)
               (let ((original (symbol-function 'featurep)))
                 (lambda (feature &optional subfeature)
                   (and (not (eq feature 'orgx))
                        (funcall original feature subfeature)))))
              ((symbol-function 'orgx-global--ensure-setup)
               (lambda (&rest _) (setq called t))))
      (unwind-protect
          (progn
            (orgx-global-mode 1)
            (should-not called))
        (orgx-global-mode -1)))))

(ert-deftest orgx-global-mode-registers-agenda-on-mode-hook-test ()
  "Agenda setup follows its mode hook without observing library loads."
  (let ((orgx-global-mode nil)
        (orgx-global--initialized nil)
        (orgx-global-warm-delay nil)
        (org-agenda-mode-hook nil)
        (registered nil))
    (cl-letf (((symbol-function 'orgx-global--ensure-setup) #'ignore)
              ((symbol-function 'orgx--setup-agenda-once)
               (lambda (&rest _) (setq registered t))))
      (unwind-protect
          (progn
            (orgx-global-mode 1)
            (should-not registered)
            (should (memq #'orgx-global--agenda-mode-setup org-agenda-mode-hook))
            (run-hooks 'org-agenda-mode-hook)
            (should registered)
            (orgx-global-mode -1)
            (should-not (memq #'orgx-global--agenda-mode-setup
                              org-agenda-mode-hook)))
        (orgx-global-mode -1)))))

(ert-deftest orgx-global-mode-preserves-prior-local-setup-test ()
  "Global activation must not overwrite a prior local setup's saved values."
  (let ((org-agenda-sticky nil)
        (orgx--setup-done nil)
        (orgx-global--initialized nil)
        (orgx-global--saved-settings nil)
        (orgx-global-mode nil))
    (unwind-protect
        (progn
          (orgx-setup)
          (should org-agenda-sticky)
          (orgx-global-mode 1)
          (orgx-global-mode -1)
          (should-not org-agenda-sticky))
      (orgx-global-mode -1))))

(ert-deftest orgx-global-first-capture-prepares-templates-test ()
  "The first capture initializes templates before selecting one."
  (let ((orgx-global--initialized nil)
        (orgx--setup-done nil)
        (prepared nil))
    (cl-letf (((symbol-function 'orgx-setup)
               (lambda () (setq orgx--setup-done t)))
              ((symbol-function 'orgx--setup-capture-once)
               (lambda () (setq prepared t))))
      (orgx-global--before-capture)
      (should orgx-global--initialized)
      (should prepared))))

(ert-deftest orgx-global-first-agenda-prepares-commands-test ()
  "The first agenda initializes custom commands before selection."
  (let ((orgx-global--initialized nil)
        (orgx--setup-done nil)
        (prepared nil)
        (modules nil))
    (cl-letf (((symbol-function 'orgx-setup)
               (lambda () (setq orgx--setup-done t)))
              ((symbol-function 'orgx--setup-modules-once)
               (lambda () (setq modules t)))
              ((symbol-function 'orgx--setup-agenda-once)
               (lambda () (setq prepared modules))))
      (orgx-global--before-agenda)
      (should orgx-global--initialized)
      (should prepared))))

(ert-deftest orgx-first-org-buffer-loads-configured-modules-test ()
  "Load configured modules even if Org ran its initial module pass first."
  (let ((orgx-global-mode t)
        (orgx-global--initialized nil)
        (orgx--setup-done nil)
        (orgx-global--saved-settings nil)
        (org-mode-hook nil)
        (features (delq 'org-habit (copy-sequence features)))
        (org-modules-loaded t))
    (cl-letf (((symbol-function 'orgx--setup-babel-once) #'ignore)
              ((symbol-function 'orgx-mode-turn-on) #'ignore))
      (unwind-protect
          (with-temp-buffer
            (orgx-global--org-mode-setup)
            (should (featurep 'org-habit)))
        (orgx-global-mode -1)))))

(ert-deftest orgx-module-setup-retries-after-error-test ()
  "Keep module setup pending after an error and clear it after success."
  (let ((org-mode-hook nil)
        (calls 0))
    (cl-letf (((symbol-function 'org-load-modules-maybe)
               (lambda (&rest _)
                 (setq calls (1+ calls))
                 (when (= calls 1) (error "module load failed")))))
      (unwind-protect
          (progn
            (add-hook 'org-mode-hook #'orgx--setup-modules-once)
            (advice-add 'org-agenda :before #'orgx--setup-modules-once)
            (should-error (orgx--setup-modules-once))
            (should (memq #'orgx--setup-modules-once org-mode-hook))
            (should (advice-member-p #'orgx--setup-modules-once 'org-agenda))
            (orgx--setup-modules-once)
            (should (= calls 2))
            (should-not (memq #'orgx--setup-modules-once org-mode-hook))
            (should-not (advice-member-p #'orgx--setup-modules-once 'org-agenda)))
        (remove-hook 'org-mode-hook #'orgx--setup-modules-once)
        (advice-remove 'org-agenda #'orgx--setup-modules-once)))))

(ert-deftest orgx-global-mode-defers-babel-and-modules-test ()
  "Load Babel and Org modules when the first Org buffer opens."
  (let ((org-mode-hook nil)
        (orgx-setup-hook nil)
        (orgx-global-mode nil)
        (orgx--setup-done nil)
        (babel-calls 0)
        (module-calls 0))
    (cl-letf (((symbol-function 'orgx-babel-setup)
               (lambda () (setq babel-calls (1+ babel-calls))))
              ((symbol-function 'org-load-modules-maybe)
               (lambda (&rest _) (setq module-calls (1+ module-calls)))))
      (unwind-protect
          (progn
            (orgx-global-mode 1)
            (should (= babel-calls 0))
            (should (= module-calls 0))
            (with-temp-buffer (org-mode))
            (should (= babel-calls 1))
            (should (> module-calls 0))
            (with-temp-buffer (org-mode))
            (should (= babel-calls 1)))
        (orgx-global-mode -1)))))

(ert-deftest orgx-babel-deferral-covers-existing-buffer-and-retries-test ()
  "Babel setup retries after errors in an already-open Org buffer."
  (let ((org-mode-hook nil)
        (orgx-setup-hook nil)
        (orgx-global-mode nil)
        (orgx--setup-done nil)
        (calls 0))
    (with-temp-buffer
      (org-mode)
      (cl-letf (((symbol-function 'orgx-babel-setup)
                 (lambda ()
                   (setq calls (1+ calls))
                   (when (= calls 1) (error "setup failed"))))
                ((symbol-function 'org-babel-execute-src-block) (lambda (&rest _) 'executed)))
        (unwind-protect
            (progn
              (orgx-global-mode 1)
              (should-error (org-babel-execute-src-block))
              (should (memq #'orgx--setup-babel-once org-mode-hook))
              (should (eq (org-babel-execute-src-block) 'executed))
              (should (= calls 2))
              (should-not (memq #'orgx--setup-babel-once org-mode-hook))
              (org-babel-execute-src-block)
              (should (= calls 2)))
          (orgx-global-mode -1))))))

(ert-deftest orgx-babel-deferral-cancelled-on-disable-test ()
  "Disabling the mode removes both pending Babel setup paths."
  (let ((org-mode-hook nil)
        (orgx-setup-hook nil)
        (orgx-global-mode nil)
        (orgx--setup-done nil))
    (unwind-protect
        (progn
          (orgx-global-mode 1)
          (orgx-global-mode -1)
          (should-not (memq #'orgx--setup-babel-once org-mode-hook))
          (should-not (memq #'orgx--setup-modules-once org-mode-hook))
          (should-not (advice-member-p #'orgx--setup-modules-once 'org-agenda))
          (should-not (advice-member-p #'orgx--setup-babel-once
                                       'org-babel-execute-src-block)))
      (orgx-global-mode -1))))

(ert-deftest orgx-global-mode-defers-capture-and-agenda-test ()
  "Restore capture and agenda registration before every invocation."
  (let ((orgx-global-mode nil)
        (orgx--setup-done nil)
        (orgx-setup-hook nil)
        (after-load-functions nil)
        (events nil))
    (cl-letf (((symbol-function 'orgx-capture-setup-standard-templates)
               (lambda () (push 'capture-setup events)))
              ((symbol-function 'orgx-denote-setup-agenda-commands)
               (lambda () (push 'agenda-setup events)))
              ((symbol-function 'org-capture)
               (lambda (&rest _) (push 'capture events)))
              ((symbol-function 'org-agenda)
               (lambda (&rest _) (push 'agenda events))))
      (unwind-protect
          (progn
            ;; with `org-agenda' not yet loaded, agenda setup waits for first use
            (cl-letf (((symbol-function 'featurep)
                       (let ((original (symbol-function 'featurep)))
                         (lambda (feature &optional subfeature)
                           (and (not (eq feature 'org-agenda))
                                (funcall original feature subfeature))))))
              (orgx-global-mode 1))
            (should-not events)
            (org-capture)
            (org-capture)
            (org-agenda)
            (org-agenda)
            (should (equal (reverse events)
                           '(capture-setup capture capture-setup capture
                             agenda-setup agenda agenda-setup agenda))))
        (orgx-global-mode -1)))))

(ert-deftest orgx-global-mode-prepares-capture-before-shell-test ()
  "Opening `orgx-capture-shell' restores capture templates on each use."
  (let ((orgx-global-mode nil)
        (orgx--setup-done nil)
        (orgx-setup-hook nil)
        (events nil))
    (cl-letf (((symbol-function 'orgx-capture-setup-standard-templates)
               (lambda () (push 'capture-setup events)))
              ((symbol-function 'orgx-capture-shell)
               (lambda (&rest _) (push 'shell events))))
      (unwind-protect
          (progn
            (orgx-global-mode 1)
            (should-not events)
            (orgx-capture-shell)
            (orgx-capture-shell)
            (should (equal (reverse events)
                           '(capture-setup shell capture-setup shell))))
        (orgx-global-mode -1)))))

(ert-deftest orgx-capture-prepares-templates-before-selection-test ()
  "The first orgx capture picker includes standard templates."
  (require 'orgx-capture)
  (let ((orgx-global-mode nil)
        (orgx--setup-done nil)
        (orgx-setup-hook nil)
        (org-capture-templates '(("x" "existing")))
        selected-with-standard)
    (cl-letf (((symbol-function 'orgx-capture--select-template)
               (lambda ()
                 (setq selected-with-standard (assoc "t" org-capture-templates))
                 "x"))
              ((symbol-function 'org-capture) (lambda (&rest _) nil)))
      (unwind-protect
          (progn
            (orgx-global-mode 1)
            (should-not (assoc "t" org-capture-templates))
            (orgx-capture)
            (should selected-with-standard))
        (orgx-global-mode -1)))))

(ert-deftest orgx-babel-setup-test ()
  "Test that orgx-babel-setup loads all requested languages and defines aliases."
  (let ((alias-features '(ob-golang ob-elisp ob-sh ob-javascript))
        (org-src-lang-modes (copy-tree org-src-lang-modes))
        (saved-languages (default-value 'org-babel-load-languages)))
    (unwind-protect
        (progn
          (setq-default org-babel-load-languages
                        '((golang . t) (elisp . t) (sh . t) (javascript . t)
                          (python . t) (shell . t) (ruby . t) (perl . nil)))
          (dolist (feature alias-features)
            (should-not (featurep feature)))
          (orgx-babel-setup)
          (let ((languages (copy-tree org-babel-load-languages))
                (modes (copy-tree org-src-lang-modes)))
            (orgx-babel-setup)
            (should (equal org-babel-load-languages languages))
            (should (equal org-src-lang-modes modes)))
          (dolist (feature alias-features)
            (should-not (featurep feature)))
          (dolist (alias '(golang elisp sh javascript))
            (should-not (assq alias org-babel-load-languages)))
          (dolist (language '(python emacs-lisp shell dot js go rust))
            (should (eq t (alist-get language org-babel-load-languages)))
            (should (= 1 (cl-count language org-babel-load-languages
                                   :key #'car))))
          (should (equal (assq 'ruby org-babel-load-languages) '(ruby . t)))
          (should (equal (assq 'perl org-babel-load-languages) '(perl)))
          (dolist (mode '(("golang" . go) ("python" . python)
                          ("elisp" . emacs-lisp) ("shell" . sh)
                          ("javascript" . js) ("rust" . rust)))
            (should (member mode org-src-lang-modes))))
      (setq-default org-babel-load-languages saved-languages)))
  (with-temp-buffer
    (org-mode)
    (insert "#+begin_src elisp :results value\n(+ 1 2)\n#+end_src\n")
    (goto-char (point-min))
    (let ((org-confirm-babel-evaluate nil))
      (should (equal (org-babel-execute-src-block) 3))))
  (should (fboundp 'org-babel-execute:golang))
  (should (fboundp 'org-babel-execute:elisp))
  (should (fboundp 'org-babel-execute:javascript)))

(ert-deftest orgx-babel-setup-overrides-disabled-defaults-test ()
  "Enable supported languages once, preserving unrelated user settings."
  (let ((saved-languages (default-value 'org-babel-load-languages))
        (org-src-lang-modes (copy-tree org-src-lang-modes)))
    (unwind-protect
        (progn
          (setq-default org-babel-load-languages
                        '((python) (shell) (ruby . t) (perl)))
          (orgx-babel-setup)
          (dolist (language '(python shell))
            (should (eq t (alist-get language org-babel-load-languages)))
            (should (= 1 (cl-count language org-babel-load-languages
                                   :key #'car))))
          (should (equal (assq 'ruby org-babel-load-languages) '(ruby . t)))
          (should (equal (assq 'perl org-babel-load-languages) '(perl))))
      (setq-default org-babel-load-languages saved-languages))))

(ert-deftest orgx-babel-shell-execution-test ()
  "Execute shell blocks through both canonical and shorthand names."
  (let ((saved-languages (default-value 'org-babel-load-languages))
        (org-src-lang-modes (copy-tree org-src-lang-modes)))
    (unwind-protect
        (progn
          (orgx-babel-setup)
          (dolist (language '("shell" "sh"))
            (with-temp-buffer
              (orgx-test--org-mode)
              (insert (format "#+begin_src %s :results output\nprintf 'orgx-shell-ok'\n#+end_src\n"
                              language))
              (goto-char (point-min))
              (let ((org-confirm-babel-evaluate nil))
                (should (equal (org-babel-execute-src-block)
                               "orgx-shell-ok"))))))
      (setq-default org-babel-load-languages saved-languages))))

(ert-deftest orgx-set-notes-directory-test ()
  "Test setting the notes directory updates related paths."
  (let ((local-notes-directory nil)
        (user-org-directories '("/tmp/other-org"))
        (org-directory nil)
        (org-agenda-files '("/tmp/existing.org"))
        (org-annotate-file-storage-file nil)
        (org-default-notes-file nil)
        (org-archive-location nil)
        (deft-directory "/existing/deft")
        (denote-directory "/existing/denote"))
    (orgx-set-notes-directory "/tmp/test-notes")
    (should (equal local-notes-directory (expand-file-name "/tmp/test-notes")))
    (should (equal org-directory (expand-file-name "/tmp/test-notes/org")))
    (should (equal org-agenda-files '("/tmp/existing.org")))
    (cl-letf (((symbol-function 'denote-directories)
               (lambda () (list denote-directory))))
      (orgx-add-notes-to-agenda)
      (orgx-add-notes-to-agenda))
    (should (equal org-agenda-files
                   '("/tmp/existing.org" "/tmp/test-notes/org"
                     "/tmp/other-org")))
    (should (equal org-annotate-file-storage-file (expand-file-name "/tmp/test-notes/org/records.org")))
    (should (equal org-default-notes-file (expand-file-name "/tmp/test-notes/org/records.org")))
    (should (equal org-archive-location (expand-file-name "/tmp/test-notes/org/archive/%s::datetree/")))
    (should (equal deft-directory "/existing/deft"))
    (should (equal denote-directory "/existing/denote"))
    (should (equal (orgx-set-notes-directory nil) "/tmp/test-notes"))
    (should (equal deft-directory "/existing/deft"))
    (should (equal denote-directory "/existing/denote"))))

(ert-deftest orgx-add-notes-to-agenda-list-and-file-test ()
  "Preserve agenda entries without adding Denote directories."
  (let ((org-directory "/tmp/org-a")
        (denote-directory "/tmp/denote-a")
        (user-org-directories '("/tmp/extra"))
        (org-agenda-files '("/tmp/existing")))
    (cl-letf (((symbol-function 'denote-directories)
               (lambda () '("/tmp/denote-a" "/tmp/silo"))))
      (orgx-add-notes-to-agenda)
      (orgx-add-notes-to-agenda))
    (should (equal org-agenda-files
                   '("/tmp/existing" "/tmp/org-a" "/tmp/extra"))))
  (let ((org-agenda-files "/tmp/agenda-list"))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (orgx-add-notes-to-agenda))
    (should (equal org-agenda-files "/tmp/agenda-list"))))

(ert-deftest orgx-command-map-capture-submap-test ()
  "c in orgx-command-map leads to the capture submap."
  (should (eq orgx-capture-map (keymap-lookup orgx-command-map "c"))))

(ert-deftest orgx-command-map-queue-capture-test ()
  "q captures the current heading in agent-shell-queue."
  (should (eq (keymap-lookup orgx-command-map "q")
              'agent-shell-queue-org-capture-from-heading)))

(ert-deftest orgx-command-map-no-capitals-test ()
  "No plain capital-letter keys are bound in orgx-command-map."
  (should-not (keymap-lookup orgx-command-map "W")))

(ert-deftest orgx-agenda-minor-mode-map-test ()
  "Check local agenda command bindings."
  (should (keymapp orgx-agenda-minor-mode-map))
  (should (commandp (keymap-lookup orgx-agenda-minor-mode-map "/")))
  (should (commandp (keymap-lookup orgx-agenda-minor-mode-map "C-l"))))

(ert-deftest orgx-agenda-view-candidate-test ()
  "Dispatch key is left-justified to the given width before the colon."
  (should (equal "da: Denote Agenda ALL"
                 (orgx--agenda-view-candidate '("da" "Denote Agenda ALL") 2)))
  (should (equal "a : Agenda (week/day)"
                 (orgx--agenda-view-candidate '("a" "Agenda (week/day)") 2))))

(ert-deftest orgx-question-allows-done-and-shared-terminal-states-test ()
  "A :question: heading can close as DONE, ANSWERED, INCOMPLETE, SKIPPED or CANCELED."
  ;; `org-set-regexps-and-options' reads `(default-value 'org-todo-keywords)'
  ;; when the buffer has no #+TODO: lines, so the override must be a dynamic
  ;; `let', not `setq-local' (which only shadows the default, it does not
  ;; replace it).
  (let ((org-todo-keywords orgx-todo-keywords)
        (org-inhibit-logging t))
    (dolist (state '("DONE" "ANSWERED" "INCOMPLETE" "SKIPPED" "CANCELED"))
      (with-temp-buffer
        (orgx-test--org-mode)
        (org-set-regexps-and-options)
        (orgx-mode 1)
        (insert "* QUESTION Sample question :question:\n")
        (goto-char (point-min))
        (org-back-to-heading)
        (org-todo state)
        (should (equal state (org-get-todo-state)))))))

(ert-deftest orgx-question-untoggled-task-closes-done-test ()
  "A heading without :question: closes normally with DONE while orgx-mode is active."
  (let ((org-todo-keywords '((sequence "TODO" "QUESTION" "|" "ANSWERED" "DONE"))))
    (with-temp-buffer
      (orgx-test--org-mode)
      (org-set-regexps-and-options)
      (orgx-mode 1)
      (insert "* TODO Ordinary task\n")
      (goto-char (point-min))
      (org-back-to-heading)
      (org-todo "DONE")
      (should (equal "DONE" (org-get-todo-state))))))

(ert-deftest orgx-link-github-line-support-rewrites-line-test ()
  "GitHub-style #L123 fragments are rewritten to ::123."
  (let ((captured nil))
    (orgx-link-github-line-support (lambda (path _in-emacs) (setq captured path))
                                   "path/to/foo.el#L42"
                                   nil)
    (should (equal "path/to/foo.el::42" captured))))

(ert-deftest orgx-link-github-line-support-rewrites-range-test ()
  "GitHub-style #L123-L145 fragments are rewritten to the first line ::123."
  (let ((captured nil))
    (orgx-link-github-line-support (lambda (path _in-emacs) (setq captured path))
                                   "path/to/foo.el#L123-L145"
                                   nil)
    (should (equal "path/to/foo.el::123" captured))))

(ert-deftest orgx-link-github-line-support-preserves-plain-path-test ()
  "Paths without GitHub line fragments are passed through unchanged."
  (let ((captured nil))
    (orgx-link-github-line-support (lambda (path _in-emacs) (setq captured path))
                                   "path/to/foo.el"
                                   nil)
    (should (equal "path/to/foo.el" captured))))

(ert-deftest orgx-open-custom-id-slug-fallback-opens-matching-custom-id-test ()
  "Slug fallback jumps to the heading with a matching CUSTOM_ID."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* Target Heading\n:PROPERTIES:\n:CUSTOM_ID: target-id\n:END:\n")
    (should (orgx-open-custom-id-slug-fallback "#target-id"))
    (should (looking-at "\\* Target Heading"))))

(ert-deftest orgx-open-custom-id-slug-fallback-ignores-non-id-paths-test ()
  "Paths without a leading # are left untouched."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* Target Heading\n:PROPERTIES:\n:CUSTOM_ID: target-id\n:END:\n")
    (should-not (orgx-open-custom-id-slug-fallback "target-id"))))

(ert-deftest orgx-auxiliary-packages-includes-ob-mermaid-test ()
  "orgx--auxiliary-packages includes ob-mermaid."
  (should (memq 'ob-mermaid orgx--auxiliary-packages)))

(ert-deftest orgx-skip-child-of-project-tag-case-insensitive-test ()
  "orgx-skip-child-of-project-tag matches project tags regardless of case."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* TODO Epic Thing :EPIC:\n** TODO Subtask A\n* TODO Standalone Task\n")
    (goto-char (point-min))
    (forward-line 1)
    (org-back-to-heading)
    (should (orgx-skip-child-of-project-tag))))

(ert-deftest orgx-skip-child-of-project-tag-keeps-tagged-heading-test ()
  "orgx-skip-child-of-project-tag does not skip the tagged heading itself."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* TODO Epic Thing :EPIC:\n** TODO Subtask A\n")
    (goto-char (point-min))
    (org-back-to-heading)
    (should-not (orgx-skip-child-of-project-tag))))

(ert-deftest orgx-agenda-switch-buffer-test ()
  "orgx-agenda-switch-buffer offers only org-mode/org-agenda-mode buffers
and switches to the one selected via `annotated-completing-read'."
  (let (org-buf other-buf captured-candidates switched-to)
    (unwind-protect
        (progn
          (setq org-buf (generate-new-buffer "orgx-switch-test-org"))
          (setq other-buf (generate-new-buffer "orgx-switch-test-other"))
          (with-current-buffer org-buf (orgx-test--org-mode))
          (cl-letf (((symbol-function 'annotated-completing-read)
                     (lambda (table &rest _)
                       (setq captured-candidates (mapcar #'car table))
                       (buffer-name org-buf)))
                    ((symbol-function 'switch-to-buffer)
                     (lambda (buf) (setq switched-to buf))))
            (orgx-agenda-switch-buffer))
          (should (member (buffer-name org-buf) captured-candidates))
          (should-not (member (buffer-name other-buf) captured-candidates))
          (should (equal (buffer-name org-buf) switched-to)))
      (when (buffer-live-p org-buf) (kill-buffer org-buf))
      (when (buffer-live-p other-buf) (kill-buffer other-buf)))))

(ert-deftest orgx-agenda-switch-buffer-errors-without-buffers-test ()
  "orgx-agenda-switch-buffer signals a user-error when none are open."
  (cl-letf (((symbol-function 'buffer-list) (lambda () nil)))
    (should-error (orgx-agenda-switch-buffer) :type 'user-error)))

(ert-deftest orgx-find-heading-test ()
  "orgx-find-heading jumps to the target chosen via `annotated-completing-read'."
  (let* ((temp-file (make-temp-file "orgx-find-heading-" nil ".org"))
         (targets (list (list "Target One" temp-file nil 1)
                        (list "Target Two" temp-file nil 20))))
    (unwind-protect
        (progn
          (with-temp-file temp-file (insert "* Target One\n* Target Two\n"))
          (cl-letf (((symbol-function 'org-refile-get-targets) (lambda (&rest _) targets))
                    ((symbol-function 'annotated-completing-read)
                     (lambda (&rest _) "Target Two"))
                    ((symbol-function 'org-fold-show-context) #'ignore))
            (orgx-find-heading)
            (should (file-equal-p temp-file (buffer-file-name)))
            (should (= 20 (point)))))
      (when (file-exists-p temp-file) (delete-file temp-file))
      (when-let* ((buf (find-buffer-visiting temp-file))) (kill-buffer buf)))))

(ert-deftest orgx-mode-checkbox-ctrl-c-ctrl-c-test ()
  "C-c C-c toggles a checkbox row containing a timestamp without losing text."
  (with-temp-buffer
    (org-mode)
    (let ((orgx--setup-done t)) (orgx-mode 1))
    (insert "* Test\n- [ ] Call <2026-11-20 Fri>\n")
    (forward-line -1)
    (call-interactively (key-binding (kbd "C-c C-c")))
    (should (equal (buffer-string) "* Test\n- [X] Call <2026-11-20 Fri>\n"))))

(ert-deftest orgx-mode-ctrl-c-preserves-heading-with-date-test ()
  "The Orgx timestamp hook does not replace a heading containing a date."
  (with-temp-buffer
    (org-mode)
    (let ((orgx--setup-done t)) (orgx-mode 1))
    (insert "* Meeting <2026-11-20 Fri>\n")
    (goto-char (point-min))
    (orgx-set-weekday-of-timestamp)
    (should (equal (buffer-string) "* Meeting <2026-11-20 Fri>\n"))))

(ert-deftest orgx-timestamp-hook-preserves-complex-timestamps-test ()
  "The timestamp hook leaves times, repeaters, ranges and inactive dates intact."
  (seq-do
   (lambda (text)
     (with-temp-buffer
       (org-mode)
       (insert text)
       (goto-char (point-min))
       (orgx-set-weekday-of-timestamp)
       (should (equal (buffer-string) text))))
   '("<2026-11-20 Fri 15:00 +1w>" "[2026-11-20 Fri]"
     "<2026-11-20 Fri>--<2026-11-21 Sat>" "<2026-11-20 Fri -2d>")))

(ert-deftest orgx-timestamp-hook-simple-test ()
  "The timestamp hook still corrects a standalone date."
  (with-temp-buffer
    (org-mode)
    (insert "<2026-11-20 Mon>")
    (goto-char (point-min))
    (orgx-set-weekday-of-timestamp)
    (should (equal (buffer-string) "<2026-11-20 Fri>"))))

(ert-deftest orgx-skip-open-question-preserves-point-test ()
  "Question filtering leaves point on a nested candidate and skips its subtree."
  (with-temp-buffer
    (org-mode)
    (insert "* Parent\n** QUESTION Candidate\n*** Response\n* Other\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((start (point)))
      (should-not (orgx-skip-unless-open-question))
      (should (= start (point))))
    (forward-line 1)
    (let ((start (point)) (skip (orgx-skip-unless-open-question)))
      (should (> skip start))
      (should (= start (point))))))

(provide 'orgx-test)
;;; Entry utilities

(ert-deftest orgx-entry-primitives-test ()
  (with-temp-buffer
    (let ((org-todo-keywords '((sequence "TODO" "|" "DONE")))
          (org-log-done nil))
      (orgx-test--org-mode)
      (insert "* TODO A\n:PROPERTIES:\n:CUSTOM_ID: a\n:END:\n* B\n:PROPERTIES:\n:FOO: bar\n:END:\nbody\n")
      (org-set-regexps-and-options)
      (should-not (orgx-entry-find-by-property "FOO" "zzz"))
      (let ((m (orgx-entry-find-by-property "FOO" "bar")))
        (should (markerp m))
        (goto-char (point-min))
        (orgx-entry-set-property "X" "1" m)
        (should (= (point) 1))
        (should (equal (org-entry-get m "X") "1"))
        (orgx-entry-set-todo "DONE" m)
        (should (equal (org-entry-get m "TODO") "DONE"))
        (should-error (orgx-entry-set-todo "NOPE" m))
        (orgx-entry-append-note "line1\nline2" m)
        (should (string-match-p "body\n- \\[[^]]+\\] line1\n  line2\n\\'"
                                (buffer-string)))))))

(ert-deftest orgx-entry-get-test ()
  (with-temp-buffer
    (let ((org-todo-keywords '((sequence "TODO" "|" "DONE"))))
      (orgx-test--org-mode)
      (insert "* TODO Task Title\n:PROPERTIES:\n:CUSTOM_ID: parent-1\n:PR: 42\n:END:\nParent body text\n** fix-ci\n:PROPERTIES:\n:ACTION: fix-ci\n:END:\nChild body\n** threads\n")
      (org-set-regexps-and-options)
      (let ((res (orgx-entry-get (point-min))))
        (should (equal "Task Title" (plist-get res :heading)))
        (should (equal "TODO" (plist-get res :todo)))
        (should (equal "Parent body text" (plist-get res :body)))
        (should (equal '(("CUSTOM_ID" . "parent-1") ("PR" . "42"))
                       (plist-get res :properties)))
        (let ((children (plist-get res :children)))
          (should (= 2 (length children)))
          (should (equal "fix-ci" (plist-get (car children) :heading)))
          (should (equal nil (plist-get (car children) :todo)))
          (should (equal "Child body" (plist-get (car children) :body)))
          (should (equal '(("ACTION" . "fix-ci")) (plist-get (car children) :properties)))
          (should (equal "threads" (plist-get (cadr children) :heading)))
          (should (equal "" (plist-get (cadr children) :body))))))))

(ert-deftest orgx-agenda-follow-link-test ()
  "In agenda buffers, org-agenda-switch-to follows heading link directly."
  (let ((file (make-temp-file "orgx-test-" nil ".org"))
        (opened nil)
        (agenda-buf nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* TODO [[myproto:target-link][Linked Task]]\n* TODO Plain Task\n"))
          (org-link-set-parameters "myproto" :follow (lambda (path _) (setq opened path)))
          (let ((org-agenda-files (list file)))
            (org-todo-list)
            (setq agenda-buf (get-buffer org-agenda-buffer-name))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (org-agenda-next-item 1)
              (orgx--ad-org-agenda-switch-to (lambda (&rest _) (error "Should not reach orig-fun")))
              (should (equal "target-link" opened)))))
      (when (buffer-live-p agenda-buf)
        (kill-buffer agenda-buf))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest orgx-agenda-follow-link-prefix-arg-test ()
  "With prefix argument, org-agenda-switch-to delegates to orig-fun."
  (let ((file (make-temp-file "orgx-test-" nil ".org"))
        (orig-called nil)
        (agenda-buf nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* TODO [[https://example.com][Linked Task]]\n"))
          (let ((org-agenda-files (list file)))
            (org-todo-list)
            (setq agenda-buf (get-buffer org-agenda-buffer-name))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (org-agenda-next-item 1)
              (let ((current-prefix-arg '(4)))
                (orgx--ad-org-agenda-switch-to (lambda (&rest _) (setq orig-called t))))
              (should orig-called))))
      (when (buffer-live-p agenda-buf)
        (kill-buffer agenda-buf))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest orgx-agenda-goto-mouse-follow-link-test ()
  "In agenda buffers, org-agenda-goto-mouse follows heading link directly."
  (let ((file (make-temp-file "orgx-test-" nil ".org"))
        (opened nil)
        (agenda-buf nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* TODO [[myproto:mouse-link][Mouse Linked Task]]\n"))
          (org-link-set-parameters "myproto" :follow (lambda (path _) (setq opened path)))
          (let ((org-agenda-files (list file)))
            (org-todo-list)
            (setq agenda-buf (get-buffer org-agenda-buffer-name))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (search-forward "Mouse Linked Task")
              (let ((event (list 'mouse-2 (list (selected-window) (point) (cons 0 0) 0))))
                (orgx--ad-org-agenda-goto-mouse (lambda (&rest _) (error "Should not reach orig-fun"))
                                               event)
                (should (equal "mouse-link" opened))))))
      (when (buffer-live-p agenda-buf)
        (kill-buffer agenda-buf))
      (when (file-exists-p file)
        (delete-file file)))))

(ert-deftest orgx-agenda-open-link-advice-registered-test ()
  "Advice for `org-agenda-open-link' toggles with `orgx--enable-advice'."
  (orgx--enable-advice)
  (unwind-protect
      (should (advice-member-p #'orgx--ad-org-agenda-open-link 'org-agenda-open-link))
    (orgx--disable-advice))
  (should-not (advice-member-p #'orgx--ad-org-agenda-open-link 'org-agenda-open-link)))

(ert-deftest orgx-call-in-current-window-frame-setup-test ()
  "Helper binds `(file . find-file)' while preserving other frame entries."
  (let ((org-link-frame-setup '((gnus . org-gnus-no-new-news)
                                (file . find-file-other-window)
                                (wl . wl-other-frame)))
        (captured nil)
        (popup-buf (get-buffer-create "*Select Link*"))
        (other-buf (get-buffer-create "*orgx-same-win-test*")))
    (unwind-protect
        (progn
          (orgx--call-in-current-window
           (lambda ()
             (setq captured org-link-frame-setup)
             (should-not (orgx--same-window-display-action popup-buf nil))
             (should (windowp (orgx--same-window-display-action other-buf nil)))))
          (should (eq (alist-get 'file captured) #'find-file))
          (should (eq (alist-get 'gnus captured) #'org-gnus-no-new-news))
          (should (eq (alist-get 'wl captured) #'wl-other-frame))
          (should (eq (alist-get 'file org-link-frame-setup)
                      #'find-file-other-window)))
      (when (buffer-live-p popup-buf) (kill-buffer popup-buf))
      (when (buffer-live-p other-buf) (kill-buffer other-buf)))))

(ert-deftest orgx-agenda-open-link-current-window-test ()
  "`org-agenda-open-link' opens file and internal links in the current window."
  (let ((src-file (make-temp-file "orgx-ag-src-" nil ".org"))
        (ext-file (make-temp-file "orgx-ag-ext-" nil ".org"))
        (other-buf (get-buffer-create "*orgx-other-pane*"))
        agenda-buf)
    (unwind-protect
        (progn
          (with-temp-file src-file
            (insert (format "* TODO [[file:%s][External Target]]\n* TODO [[*Internal Target][Internal Link]]\n* Internal Target\n"
                            ext-file)))
          (with-temp-file ext-file
            (insert "* External Heading\n"))
          (orgx--enable-advice)
          (let ((org-agenda-files (list src-file))
                (org-agenda-window-setup 'current-window))
            (delete-other-windows)
            (let ((w-main (selected-window))
                  (w-side (split-window-right)))
              (set-window-buffer w-side other-buf)
              (select-window w-main)
              (org-todo-list)
              (setq agenda-buf (get-buffer org-agenda-buffer-name))
              (should (eq (selected-window) w-main))
              (should (eq (window-buffer w-main) agenda-buf))
              (should (eq (window-buffer w-side) other-buf))
              (with-current-buffer agenda-buf
                (goto-char (point-min))
                (search-forward "External Target")
                (beginning-of-line)
                (call-interactively #'org-agenda-open-link))
              (should (= 2 (length (window-list))))
              (should (eq (selected-window) w-main))
              (should (file-equal-p ext-file
                                    (buffer-file-name (window-buffer w-main))))
              (should (eq (window-buffer w-side) other-buf))
              (set-window-buffer w-main agenda-buf)
              (select-window w-main)
              (with-current-buffer agenda-buf
                (goto-char (point-min))
                (search-forward "Internal Link")
                (beginning-of-line)
                (call-interactively #'org-agenda-open-link))
              (should (= 2 (length (window-list))))
              (should (eq (selected-window) w-main))
              (should (file-equal-p src-file
                                    (buffer-file-name (window-buffer w-main))))
              (should (eq (window-buffer w-side) other-buf)))))
      (orgx--disable-advice)
      (delete-other-windows)
      (dolist (f (list src-file ext-file))
        (when-let* ((b (find-buffer-visiting f))) (kill-buffer b))
        (when (file-exists-p f) (delete-file f)))
      (when (buffer-live-p agenda-buf) (kill-buffer agenda-buf))
      (when (buffer-live-p other-buf) (kill-buffer other-buf)))))

(ert-deftest orgx-agenda-switch-and-mouse-current-window-test ()
  "`org-agenda-switch-to' and `org-agenda-goto-mouse' open in current window."
  (let ((src-file (make-temp-file "orgx-ag-msrc-" nil ".org"))
        (ext-file (make-temp-file "orgx-ag-mext-" nil ".org"))
        (other-buf (get-buffer-create "*orgx-other-pane-2*"))
        agenda-buf)
    (unwind-protect
        (progn
          (with-temp-file src-file
            (insert (format "* TODO [[file:%s][Linked Item]]\n* TODO Plain Item\n"
                            ext-file)))
          (with-temp-file ext-file
            (insert "* External Item\n"))
          (orgx--enable-advice)
          (let ((org-agenda-files (list src-file))
                (org-agenda-window-setup 'current-window))
            (delete-other-windows)
            (let ((w-main (selected-window))
                  (w-side (split-window-right)))
              (set-window-buffer w-side other-buf)
              (select-window w-main)
              (org-todo-list)
              (setq agenda-buf (get-buffer org-agenda-buffer-name))
              ;; `org-agenda-switch-to' on file link
              (with-current-buffer agenda-buf
                (goto-char (point-min))
                (search-forward "Linked Item")
                (beginning-of-line)
                (call-interactively #'org-agenda-switch-to))
              (should (= 2 (length (window-list))))
              (should (eq (selected-window) w-main))
              (should (file-equal-p ext-file
                                    (buffer-file-name (window-buffer w-main))))
              ;; `org-agenda-goto-mouse' on linked item
              (set-window-buffer w-main agenda-buf)
              (select-window w-main)
              (with-current-buffer agenda-buf
                (goto-char (point-min))
                (search-forward "Linked Item")
                (let ((ev (list 'mouse-2 (list w-main (point) (cons 0 0) 0))))
                  (org-agenda-goto-mouse ev)))
              (should (= 2 (length (window-list))))
              (should (eq (selected-window) w-main))
              (should (file-equal-p ext-file
                                    (buffer-file-name (window-buffer w-main))))
              ;; `org-agenda-goto-mouse' on plain item (delegates to `org-agenda-goto')
              (set-window-buffer w-main agenda-buf)
              (select-window w-main)
              (with-current-buffer agenda-buf
                (goto-char (point-min))
                (search-forward "Plain Item")
                (let ((ev (list 'mouse-2 (list w-main (point) (cons 0 0) 0))))
                  (org-agenda-goto-mouse ev)))
              (should (= 2 (length (window-list))))
              (should (eq (selected-window) w-main))
              (should (file-equal-p src-file
                                    (buffer-file-name (window-buffer w-main))))
              (should (eq (window-buffer w-side) other-buf)))))
      (orgx--disable-advice)
      (delete-other-windows)
      (dolist (f (list src-file ext-file))
        (when-let* ((b (find-buffer-visiting f))) (kill-buffer b))
        (when (file-exists-p f) (delete-file f)))
      (when (buffer-live-p agenda-buf) (kill-buffer agenda-buf))
      (when (buffer-live-p other-buf) (kill-buffer other-buf)))))

(ert-deftest orgx-insert-question-has-no-empty-response-test ()
  "A new question has no vestigial empty Response child."
  (with-temp-buffer
    (org-mode)
    (insert "* Plan\n")
    (goto-char (point-min))
    (let ((org-id-track-globally nil))
      (cl-letf (((symbol-function 'org-id-get-create) #'ignore))
        (orgx-insert-question "Which?" "Evidence." t)))
    (should-not (string-match-p "^\\*+ Response" (buffer-string)))
    (should (string-match-p "^\\*+ Context" (buffer-string)))))

(ert-deftest orgx-insert-question-configured-keyword-and-sibling-test ()
  "Question insertion sets TODO keyword via Org and preserves siblings."
  (with-temp-buffer
    (let ((org-todo-keywords '((sequence "TODO" "QUESTION" "|" "DONE" "ANSWERED(a@)"))))
      (org-mode)
      (insert "* Plan\n* Next\n")
      (goto-char (point-min))
      (cl-letf (((symbol-function 'org-id-get-create) #'ignore))
        (let ((marker (orgx-insert-question "Which?" "Evidence." t)))
          (unwind-protect
              (progn
                (goto-char marker)
                (should (equal "QUESTION" (org-get-todo-state)))
                (should (equal "Which?" (org-get-heading t t t t)))
                (should (member "question" (org-get-tags nil t))))
            (set-marker marker nil))))
      (should (string-match-p "^\\*\\*\\* Context\nEvidence\\.\n\\* Next\n\\'"
                              (buffer-string))))))

(ert-deftest orgx-entry-ensure-child-odd-levels-test ()
  "Ensuring a child respects `org-odd-levels-only' and reuses existing child."
  (with-temp-buffer
    (let ((org-odd-levels-only t))
      (org-mode)
      (insert "* Parent\n:PROPERTIES:\n:ID: p1\n:END:\n")
      (goto-char (point-min))
      (let ((pos1 (orgx--entry-ensure-child "Notes"))
            (pos2 (orgx--entry-ensure-child "Notes")))
        (should (= pos1 pos2))
        (should (equal (buffer-string)
                       "* Parent\n:PROPERTIES:\n:ID: p1\n:END:\n*** Notes\n"))))))

(ert-deftest orgx-entry-append-text-ast-placement-test ()
  "Appending text respects drawers, trailing blank lines, and BLANK-LINE."
  (with-temp-buffer
    (org-mode)
    (insert "* H\n:PROPERTIES:\n:ID: 1\n:END:\nBody.\n\n** Child\n")
    (goto-char (point-min))
    (orgx--entry-append-text "Extra.\n" nil t)
    (should (equal (buffer-string)
                   "* H\n:PROPERTIES:\n:ID: 1\n:END:\nBody.\n\nExtra.\n\n** Child\n")))
  (with-temp-buffer
    (org-mode)
    (insert "* H\n\n** Child\n")
    (goto-char (point-min))
    (orgx--entry-append-text "Extra.\n" nil t)
    (should (equal (buffer-string) "* H\n\nExtra.\n** Child\n"))))

(ert-deftest orgx-entry-append-note-crlf-test ()
  "Appending a note normalizes CRLF and indents continuation lines."
  (with-temp-buffer
    (org-mode)
    (insert "* Entry\n:PROPERTIES:\n:ID: e1\n:END:\n")
    (goto-char (point-min))
    (orgx-entry-append-note "first\r\nsecond\n")
    (should (string-match-p
             "\\* Entry\n:PROPERTIES:\n:ID: e1\n:END:\n- \\[[^]]+\\] first\n  second\n\\'"
             (buffer-string)))))

(ert-deftest orgx-skip-child-of-project-tag-group-test ()
  "orgx-skip-child-of-project-tag skips children of GROUP headings."
  (with-temp-buffer
    (orgx-test--org-mode)
    (insert "* TODO Repo Group :GROUP:\n** TODO Child Task\n")
    (goto-char (point-min))
    (forward-line 1)
    (org-back-to-heading)
    (should (orgx-skip-child-of-project-tag))))

(ert-deftest orgx-agenda-for-subtree-drilldown-test ()
  "Entering an EPIC or GROUP agenda item opens a focused subtree agenda."
  (let ((file (make-temp-file "orgx-drill-" nil ".org"))
        (agenda-bufs nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* TODO Repo Group :GROUP:\n"
                    "** TODO [[https://example.com/1][PR One]] :EPIC:\n"
                    "*** TODO Check A\n"
                    "*** TODO Check B\n"
                    "** TODO Plain PR\n"
                    "* TODO Other Task\n"))
          (let ((org-agenda-files (list file))
                (org-agenda-skip-function-global #'orgx-skip-child-of-project-tag))
            (org-todo-list)
            (let ((top-buf (current-buffer)))
              (push top-buf agenda-bufs)
              (should (string-match-p "Repo Group" (buffer-string)))
              (should (string-match-p "Other Task" (buffer-string)))
              (should-not (string-match-p "PR One" (buffer-string)))
              (should-not (string-match-p "Check A" (buffer-string)))
              (goto-char (point-min))
              (search-forward "Repo Group")
              (beginning-of-line)
              (orgx--ad-org-agenda-switch-to
               (lambda (&rest _) (error "Should drill down, not call orig-fun")))
              (let ((group-buf (current-buffer)))
                (push group-buf agenda-bufs)
                (should-not (eq group-buf top-buf))
                (should-not (string-match-p "Other Task" (buffer-string)))
                (should-not (string-match-p "^.*Repo Group.*:GROUP:" (buffer-string)))
                (should (string-match-p "PR One" (buffer-string)))
                (should (string-match-p "Plain PR" (buffer-string)))
                (should-not (string-match-p "Check A" (buffer-string)))
                (goto-char (point-min))
                (search-forward "PR One")
                (beginning-of-line)
                (let ((orig-called nil)
                      (current-prefix-arg '(4)))
                  (orgx--ad-org-agenda-switch-to
                   (lambda (&rest _) (setq orig-called t)))
                  (should orig-called))
                (orgx--ad-org-agenda-switch-to
                 (lambda (&rest _) (error "Should drill down into EPIC")))
                (let ((epic-buf (current-buffer)))
                  (push epic-buf agenda-bufs)
                  (should-not (eq epic-buf group-buf))
                  (should (string-match-p "Check A" (buffer-string)))
                  (should (string-match-p "Check B" (buffer-string)))
                  (should-not (string-match-p "Plain PR" (buffer-string)))
                  (should-not (string-match-p "^.*PR One.*:EPIC:" (buffer-string))))))))
      (dolist (buf agenda-bufs)
        (when (buffer-live-p buf)
          (kill-buffer buf)))
      (when-let* ((fbuf (find-buffer-visiting file)))
        (kill-buffer fbuf))
      (when (file-exists-p file)
        (delete-file file)))))

;;; orgx-test.el ends here
