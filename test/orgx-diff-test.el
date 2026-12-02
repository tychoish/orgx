;;; orgx-diff-test.el --- Tests for orgx-diff.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'diff-mode)
(require 'orgx-diff)

(defvar denote-directory)

(defconst orgx-diff-test--fixtures-dir
  (expand-file-name
   "fixtures/diff-apply"
   (file-name-directory (or load-file-name buffer-file-name)))
  "Directory containing the 41-hunk OOB corpus fixtures.")

(defun orgx-diff-test--read (file)
  "Return the exact contents of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun orgx-diff-test--load-corpus ()
  "Load target, expected, and the 41 fixture diff strings."
  (let ((diffs (sort (directory-files orgx-diff-test--fixtures-dir t "\\.diff\\'")
                     #'string<)))
    (list :target (orgx-diff-test--read
                   (expand-file-name "target.org" orgx-diff-test--fixtures-dir))
          :expected (orgx-diff-test--read
                     (expand-file-name "expected.org" orgx-diff-test--fixtures-dir))
          :hunks (mapcar #'orgx-diff-test--read diffs))))

(defun orgx-diff-test--strip-blank-context (diff-text)
  "Simulate an editor stripping trailing spaces from blank context lines."
  (replace-regexp-in-string "^ +$" "" diff-text))

;;; Corpus Fixtures

(ert-deftest orgx-diff-fixture-corpus-test ()
  (let ((corpus (orgx-diff-test--load-corpus)))
    (should (= 41 (length (plist-get corpus :hunks))))
    (should (> (length (plist-get corpus :target)) 0))
    (should (> (length (plist-get corpus :expected)) 0))
    (should-not (equal (plist-get corpus :target)
                       (plist-get corpus :expected)))))

;;; Emacs 29.4 / 30.2 / 31.1 diff-mode API Compatibility

(ert-deftest orgx-diff-mode-api-compat-test ()
  "Verify `diff-hunk-next', `diff-end-of-hunk', `diff-hunk-file-names', and `diff-hunk-text'."
  (let ((corpus (orgx-diff-test--load-corpus)))
    (dolist (diff-text (plist-get corpus :hunks))
      (with-temp-buffer
        (insert diff-text)
        (diff-mode)
        (goto-char (point-min))
        (diff-hunk-next)
        (let* ((end (save-excursion (diff-end-of-hunk) (point)))
               (hunk (buffer-substring-no-properties (point) end))
               (names (diff-hunk-file-names))
               (old (diff-hunk-text hunk nil 0))
               (new (diff-hunk-text hunk t 0)))
          (should (consp names))
          (should (equal (car names) "target.org"))
          (should (stringp (car old)))
          (should (stringp (car new))))))))

;;; Blank-Context Normalization

(ert-deftest orgx-diff-normalize-hunks-corpus-test ()
  (let ((corpus (orgx-diff-test--load-corpus)))
    (dolist (orig (plist-get corpus :hunks))
      (let ((stripped (orgx-diff-test--strip-blank-context orig)))
        (should (equal (orgx-diff--normalize-hunks stripped) orig))))))

(ert-deftest orgx-diff-normalize-hunks-no-newline-and-errors-test ()
  (let ((with-marker (concat "--- a/f.txt\n+++ b/f.txt\n"
                             "@@ -1,2 +1,2 @@\n"
                             "-old\n"
                             "+new\n"
                             " \n"
                             "\\ No newline at end of file\n")))
    (should (equal (orgx-diff--normalize-hunks
                    (orgx-diff-test--strip-blank-context with-marker))
                   with-marker)))
  (let ((bad-trunc (concat "--- a/f.txt\n+++ b/f.txt\n"
                           "@@ -1,4 +1,4 @@\n"
                           " ctx\n"
                           "-old\n"
                           "+new\n")))
    (let ((err (should-error (orgx-diff--normalize-hunks bad-trunc))))
      (should (string-match-p "Hunk #1" (error-message-string err)))))
  (let ((bad-extra (concat "--- a/f.txt\n+++ b/f.txt\n"
                           "@@ -1,1 +1,1 @@\n"
                           "-old\n"
                           "+new\n"
                           " extra\n")))
    (let ((err (should-error (orgx-diff--normalize-hunks bad-extra))))
      (should (string-match-p "Hunk #1" (error-message-string err))))))

;;; Target Path Resolution and Containment

(ert-deftest orgx-diff-resolve-target-security-and-strip-test ()
  (let* ((base (make-temp-file "orgx-diff-root-" t))
         (root (expand-file-name "root" base))
         (sub (expand-file-name "sub" root))
         (inside (expand-file-name "inside.org" root))
         (nested (expand-file-name "nested.org" sub))
         (outside (expand-file-name "outside.org" base))
         (symlink (expand-file-name "escape.org" root))
         (before-bufs (buffer-list)))
    (unwind-protect
        (progn
          (make-directory root t)
          (make-directory sub t)
          (write-region "in\n" nil inside)
          (write-region "nested\n" nil nested)
          (write-region "out\n" nil outside)
          (make-symbolic-link outside symlink)
          ;; Valid relative path
          (should (equal (orgx-diff-resolve-target "inside.org" root 0)
                         (file-truename inside)))
          ;; :strip auto on a/ and b/
          (should (equal (orgx-diff-resolve-target
                          '("a/sub/nested.org" . "b/sub/nested.org")
                          root 'auto)
                         (file-truename nested)))
          ;; :strip auto does not strip when only one has b/
          (should-error (orgx-diff-resolve-target
                         '("inside.org" . "b/inside.org")
                         root 'auto)
                        :type 'user-error)
          ;; Explicit numeric strip
          (should (equal (orgx-diff-resolve-target "foo/bar/inside.org" root 2)
                         (file-truename inside)))
          ;; ../ escape
          (should-error (orgx-diff-resolve-target "../outside.org" root 0)
                        :type 'user-error)
          ;; Absolute path outside root
          (should-error (orgx-diff-resolve-target outside root 0)
                        :type 'user-error)
          ;; Symlink inside root pointing outside
          (should-error (orgx-diff-resolve-target "escape.org" root 0)
                        :type 'user-error)
          ;; Missing file inside root
          (should-error (orgx-diff-resolve-target "missing.org" root 0)
                        :type 'user-error)
          ;; ~ path inside and outside root
          (let ((home-inside (abbreviate-file-name inside)))
            (should (equal (orgx-diff-resolve-target home-inside root 0)
                           (file-truename inside))))
          (should-error (orgx-diff-resolve-target "~/.bashrc" root 0)
                        :type 'user-error)
          ;; Buffer list untouched
          (should (equal (buffer-list) before-bufs)))
      (delete-directory base t))))

;;; Denote Identifier Targets

(ert-deftest orgx-diff-denote-identifier-targets-test ()
  (let* ((base (make-temp-file "orgx-diff-denote-" t))
         (denote-dir (expand-file-name "denote" base))
         (other-dir (expand-file-name "other" base))
         (note1 (expand-file-name "20261130T213449==7a--alpha__plan.org" denote-dir))
         (note-dup1 (expand-file-name "20261130T220000--dup-one__note.org" denote-dir))
         (note-dup2 (expand-file-name "20261130T220000--dup-two__note.org" denote-dir))
         (outside-note (expand-file-name "20261130T230000--out__note.org" other-dir))
         (sub-denote (expand-file-name "sub" denote-dir))
         (denote-directory denote-dir)
         (before-bufs (buffer-list)))
    (unwind-protect
        (cl-letf (((symbol-function 'denote-directories) nil))
          (make-directory denote-dir t)
          (make-directory other-dir t)
          (make-directory sub-denote t)
          (write-region "alpha\n" nil note1)
          (write-region "d1\n" nil note-dup1)
          (write-region "d2\n" nil note-dup2)
          (write-region "out\n" nil outside-note)
          ;; Match under denote-directory
          (should (equal (orgx-diff-resolve-target "20261130T213449" denote-dir 'auto)
                         (file-truename note1)))
          ;; Missing identifier
          (should-error (orgx-diff-resolve-target "20261130T000000" denote-dir 'auto)
                        :type 'user-error)
          ;; Ambiguous identifier
          (should-error (orgx-diff-resolve-target "20261130T220000" denote-dir 'auto)
                        :type 'user-error)
          ;; Identifier whose file is outside the requested root
          (should-error (orgx-diff-resolve-target "20261130T213449" sub-denote 'auto)
                        :type 'user-error)
          (should (equal (buffer-list) before-bufs)))
      (delete-directory base t))))

;;; Target Buffer Acquisition

(ert-deftest orgx-diff-acquire-target-test ()
  (let* ((f-unvisited (make-temp-file "orgx-diff-ro-" nil ".org" "hello\n"))
         (f-modified (make-temp-file "orgx-diff-mod-" nil ".org" "orig\n"))
         (before-bufs (buffer-list)))
    (unwind-protect
        (progn
          ;; Read-only call-with-target leaves buffer-list untouched
          (let ((seen nil))
            (orgx-diff--call-with-target
             f-unvisited t
             (lambda (info)
               (setq seen (list (buffer-string)
                                (plist-get info :already-visited)
                                (plist-get info :temporary)))))
            (should (equal seen '("hello\n" nil t)))
            (should (equal (buffer-list) before-bufs)))
          ;; Modified visiting buffer is reported as modified
          (let ((mod-buf (find-file-noselect f-modified)))
            (with-current-buffer mod-buf
              (insert "dirty "))
            (let ((acq (orgx-diff--acquire-target f-modified nil)))
              (should (eq (plist-get acq :buffer) mod-buf))
              (should (eq (plist-get acq :already-visited) t))
              (should (eq (plist-get acq :already-modified) t)))))
      (dolist (f (list f-unvisited f-modified))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b))
        (when (file-exists-p f) (delete-file f))))))

;;; Parsing & Unsupported Diff Kinds

(ert-deftest orgx-diff-parse-corpus-and-multi-test ()
  (let ((corpus (orgx-diff-test--load-corpus)))
    (dolist (diff-text (plist-get corpus :hunks))
      (dolist (variant (list diff-text
                             (orgx-diff-test--strip-blank-context diff-text)))
        (let ((entries (orgx-diff-parse variant)))
          (should (= 1 (length entries)))
          (should (eq 'ok (plist-get (car entries) :status)))
          (should (= 1 (length (plist-get (car entries) :hunks))))))))
  ;; Multi-file, multi-hunk without diff --git
  (let* ((multi (concat "--- a/one.txt\n+++ b/one.txt\n"
                        "@@ -1,1 +1,1 @@\n-a\n+b\n"
                        "@@ -5,1 +5,1 @@\n-c\n+d\n"
                        "--- a/two.txt\n+++ b/two.txt\n"
                        "@@ -2,1 +2,1 @@\n-x\n+y\n"))
         (entries (orgx-diff-parse multi)))
    (should (= 2 (length entries)))
    (should (equal (plist-get (nth 0 entries) :old-name) "a/one.txt"))
    (should (= 2 (length (plist-get (nth 0 entries) :hunks))))
    (should (equal (plist-get (nth 1 entries) :new-name) "b/two.txt"))
    (should (= 1 (length (plist-get (nth 1 entries) :hunks))))))

(ert-deftest orgx-diff-parse-unsupported-kinds-test ()
  (let* ((mixed (concat
                 "diff --git a/created.txt b/created.txt\n"
                 "new file mode 100644\n"
                 "--- /dev/null\n+++ b/created.txt\n"
                 "@@ -0,0 +1,1 @@\n+hi\n"
                 "diff --git a/deleted.txt b/deleted.txt\n"
                 "deleted file mode 100644\n"
                 "--- a/deleted.txt\n+++ /dev/null\n"
                 "@@ -1,1 +0,0 @@\n-bye\n"
                 "diff --git a/old.txt b/new.txt\n"
                 "similarity index 100%\n"
                 "rename from old.txt\n"
                 "rename to new.txt\n"
                 "diff --git a/img.png b/img.png\n"
                 "Binary files a/img.png and b/img.png differ\n"
                 "diff --git a/keep.txt b/keep.txt\n"
                 "--- a/keep.txt\n+++ b/keep.txt\n"
                 "@@ -1,1 +1,1 @@\n-foo\n+bar\n"))
         (entries (orgx-diff-parse mixed)))
    (should (= 5 (length entries)))
    (should (eq 'unsupported (plist-get (nth 0 entries) :status)))
    (should (eq 'new-file (plist-get (nth 0 entries) :reason)))
    (should (eq 'unsupported (plist-get (nth 1 entries) :status)))
    (should (eq 'deleted-file (plist-get (nth 1 entries) :reason)))
    (should (eq 'unsupported (plist-get (nth 2 entries) :status)))
    (should (eq 'rename (plist-get (nth 2 entries) :reason)))
    (should (eq 'unsupported (plist-get (nth 3 entries) :status)))
    (should (eq 'binary (plist-get (nth 3 entries) :reason)))
    (should (eq 'ok (plist-get (nth 4 entries) :status)))
    (should (= 1 (length (plist-get (nth 4 entries) :hunks))))))

;;; Candidate Location & Classification

(ert-deftest orgx-diff-classify-corpus-and-edge-cases-test ()
  ;; Full corpus: sequential classify + apply matches spike (41 pending -> 30 already-applied + 11 no-match)
  (let ((corpus (orgx-diff-test--load-corpus)))
    (with-temp-buffer
      (insert (plist-get corpus :target))
      (dolist (diff-text (plist-get corpus :hunks))
        (let* ((entry (car (orgx-diff-parse diff-text)))
               (hunk (car (plist-get entry :hunks)))
               (cls (car (orgx-diff-classify (list hunk) (current-buffer)))))
          (should (eq 'pending (plist-get cls :status)))
          (goto-char (plist-get cls :pos))
          (delete-region (plist-get cls :pos) (plist-get cls :end))
          (insert (plist-get cls :new-text))))
      (should (equal (buffer-string) (plist-get corpus :expected)))
      ;; Second pass without modifying buffer
      (let ((counts (make-hash-table :test #'eq)))
        (dolist (diff-text (plist-get corpus :hunks))
          (let* ((entry (car (orgx-diff-parse diff-text)))
                 (cls (car (orgx-diff-classify (plist-get entry :hunks)
                                               (current-buffer)))))
            (cl-incf (map-elt counts (plist-get cls :status) 0))))
        (should (= 30 (map-elt counts 'already-applied 0)))
        (should (= 11 (map-elt counts 'no-match 0))))))
  ;; Tie, duplicated region, reflowed context, altered word, both-present
  (with-temp-buffer
    (insert "alpha\nline\nomega\n"
            "dup\n"
            "alpha\nline\nomega\n")
    ;; Tie (line 3 vs line 7, hunk says line 5 -> offset != 0 and 2 candidates -> ambiguous)
    (let* ((h (car (plist-get (car (orgx-diff-parse
                                    "--- a/f\n+++ b/f\n@@ -4,3 +4,3 @@\n alpha\n-line\n+LINE\n omega\n"))
                              :hunks)))
           (cls (car (orgx-diff-classify (list h) (current-buffer)))))
      (should (eq 'ambiguous (plist-get cls :status)))
      (should (= 2 (plist-get cls :candidates))))
    ;; Duplicated region when nearest IS at offset 0 -> pending
    (let* ((h (car (plist-get (car (orgx-diff-parse
                                    "--- a/f\n+++ b/f\n@@ -1,3 +1,3 @@\n alpha\n-line\n+LINE\n omega\n"))
                              :hunks)))
           (cls (car (orgx-diff-classify (list h) (current-buffer)))))
      (should (eq 'pending (plist-get cls :status)))
      (should (= 0 (plist-get cls :offset)))))
  ;; Reflowed context line -> approximate
  (with-temp-buffer
    (insert "one two\nthree\nold\n")
    (let* ((h (car (plist-get (car (orgx-diff-parse
                                    "--- a/f\n+++ b/f\n@@ -1,3 +1,3 @@\n one\n two three\n-old\n+new\n"))
                              :hunks)))
           (cls-strict (car (orgx-diff-classify (list h) (current-buffer) 'none)))
           (cls-fuzz (car (orgx-diff-classify (list h) (current-buffer) 'whitespace))))
      (should (eq 'approximate (plist-get cls-strict :status)))
      (should-not (plist-get cls-strict :fuzz-allowed))
      (should (eq 'approximate (plist-get cls-fuzz :status)))
      (should (plist-get cls-fuzz :fuzz-allowed))))
  ;; Altered context word -> no-match
  (with-temp-buffer
    (insert "one altered three\nold\n")
    (let* ((h (car (plist-get (car (orgx-diff-parse
                                    "--- a/f\n+++ b/f\n@@ -1,2 +1,2 @@\n one two three\n-old\n+new\n"))
                              :hunks)))
           (cls (car (orgx-diff-classify (list h) (current-buffer)))))
      (should (eq 'no-match (plist-get cls :status)))))
  ;; Both present -> both-present
  (with-temp-buffer
    (insert "old\nnew\n")
    (let* ((h (car (plist-get (car (orgx-diff-parse
                                    "--- a/f\n+++ b/f\n@@ -1,1 +1,1 @@\n-old\n+new\n"))
                              :hunks)))
           (cls (car (orgx-diff-classify (list h) (current-buffer)))))
      (should (eq 'both-present (plist-get cls :status))))))

;;; Apply Engine, Save Policy, Babel Executor, Preview, Todo, Block Builder

(ert-deftest orgx-diff-apply-atomic-undo-and-corpus-test ()
  ;; One undo reverses a multi-hunk block; failing hunk leaves buffer byte-identical
  (let ((multi-diff (concat "--- a/f.txt\n+++ b/f.txt\n"
                            "@@ -1,1 +1,1 @@\n-one\n+ONE\n"
                            "@@ -4,1 +4,1 @@\n-four\n+FOUR\n"))
        (bad-diff (concat "--- a/f.txt\n+++ b/f.txt\n"
                          "@@ -1,1 +1,1 @@\n-one\n+ONE\n"
                          "@@ -4,1 +4,1 @@\n-missing\n+FOUR\n")))
    (with-temp-buffer
      (buffer-enable-undo)
      (insert "one\ntwo\nthree\nfour\n")
      (undo-boundary)
      (let* ((hunks (plist-get (car (orgx-diff-parse bad-diff)) :hunks))
             (before (buffer-string))
             (res (orgx-diff-apply hunks (current-buffer))))
        (should (equal (buffer-string) before))
        (should (eq 'no-match (plist-get (nth 1 res) :status)))
        (should-not (plist-get (nth 0 res) :applied)))
      (let* ((hunks (plist-get (car (orgx-diff-parse multi-diff)) :hunks))
             (before (buffer-string))
             (res (orgx-diff-apply hunks (current-buffer))))
        (should (equal (mapcar (lambda (r) (plist-get r :status)) res)
                       '(applied applied)))
        (should (equal (buffer-string) "ONE\ntwo\nthree\nFOUR\n"))
        (undo)
        (should (equal (buffer-string) before)))))
  ;; Full corpus applies in order to expected.org; second pass changes nothing
  (let ((corpus (orgx-diff-test--load-corpus)))
    (with-temp-buffer
      (insert (plist-get corpus :target))
      (dolist (diff-text (plist-get corpus :hunks))
        (let* ((hunks (plist-get (car (orgx-diff-parse diff-text)) :hunks))
               (res (orgx-diff-apply hunks (current-buffer))))
          (should (eq 'applied (plist-get (car res) :status)))))
      (should (equal (buffer-string) (plist-get corpus :expected)))
      (dolist (diff-text (plist-get corpus :hunks))
        (let* ((hunks (plist-get (car (orgx-diff-parse diff-text)) :hunks)))
          (orgx-diff-apply hunks (current-buffer))))
      (should (equal (buffer-string) (plist-get corpus :expected))))))

(ert-deftest orgx-diff-save-policy-test ()
  (let* ((dir (make-temp-file "orgx-diff-save-" t))
         (f-clean (expand-file-name "clean.org" dir))
         (f-dirty (expand-file-name "dirty.org" dir))
         (note (expand-file-name "note.org" dir)))
    (unwind-protect
        (progn
          (write-region "alpha\n" nil f-clean)
          (write-region "alpha\n" nil f-dirty)
          (write-region (concat "* TODO Apply clean\n"
                                "#+begin_src diff-apply :file clean.org\n"
                                "--- a/clean.org\n+++ b/clean.org\n"
                                "@@ -1,1 +1,1 @@\n-alpha\n+ALPHA\n"
                                "#+end_src\n"
                                "* TODO Apply dirty\n"
                                "#+begin_src diff-apply :file dirty.org\n"
                                "--- a/dirty.org\n+++ b/dirty.org\n"
                                "@@ -1,1 +1,1 @@\n-alpha\n+ALPHA\n"
                                "#+end_src\n")
                        nil note)
          ;; Dirty visiting buffer is NOT saved under default if-clean
          (with-current-buffer (find-file-noselect f-dirty)
            (goto-char (point-max))
            (insert "unsaved\n"))
          (with-current-buffer (find-file-noselect note)
            (let ((org-mode-hook nil)) (org-mode))
            (goto-char (point-min))
            (re-search-forward "^#\\+begin_src")
            (let ((r1 (orgx-diff-run-block (point-marker) :confirm (lambda (_) t))))
              (should (eq t (plist-get r1 :clean)))
              (should (eq t (plist-get r1 :saved)))
              (should (equal (orgx-diff-test--read f-clean) "ALPHA\n")))
            (re-search-forward "^#\\+begin_src")
            (let ((r2 (orgx-diff-run-block (point-marker) :confirm (lambda (_) t))))
              (should (eq t (plist-get r2 :clean)))
              (should-not (plist-get r2 :saved))
              (should (equal (orgx-diff-test--read f-dirty) "alpha\n"))
              (with-current-buffer (find-buffer-visiting f-dirty)
                (should (buffer-modified-p))
                (should (equal (buffer-string) "ALPHA\nunsaved\n"))))))
      (dolist (f (list f-clean f-dirty note))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest orgx-diff-babel-dry-run-confirm-todo-preview-test ()
  (let* ((dir (make-temp-file "orgx-diff-babel-" t))
         (target (expand-file-name "doc.org" dir))
         (note (expand-file-name "plan.org" dir)))
    (unwind-protect
        (progn
          (write-region "hello\nworld\n" nil target)
          (write-region
           (concat "* TODO Fix greeting\n"
                   "#+begin_src diff-apply :file doc.org :todo DONE\n"
                   "--- a/doc.org\n+++ b/doc.org\n"
                   "@@ -1,2 +1,2 @@\n"
                   "-hello\n+HELLO\n world\n"
                   "#+end_src\n"
                   "* TODO Missing target text\n"
                   "#+begin_src diff-apply :file doc.org :todo DONE\n"
                   "--- a/doc.org\n+++ b/doc.org\n"
                   "@@ -1,1 +1,1 @@\n-nonexistent\n+X\n"
                   "#+end_src\n")
           nil note)
          (with-current-buffer (find-file-noselect note)
            (let ((org-mode-hook nil)
                  (org-todo-keywords '((sequence "TODO" "|" "DONE")))
                  (org-confirm-babel-evaluate nil))
              (org-mode)
              ;; Dry-run returns table and leaves target & heading untouched
              (goto-char (point-min))
              (re-search-forward "^#\\+begin_src")
              (let ((dry (orgx-diff-run-block (point-marker) :dry-run t)))
                (should (eq t (plist-get dry :dry-run)))
                (should (eq 'pending (plist-get (car (plist-get dry :results)) :status)))
                (should (equal (orgx-diff-test--read target) "hello\nworld\n")))
              ;; Batch mode without orgx-diff-allow-unattended errors
              (let ((orgx-diff-allow-unattended nil))
                (should-error (org-babel-execute-src-block) :type 'user-error))
              ;; org-confirm-babel-evaluate nil still calls yes-or-no-p when unattended allowed?
              ;; Verify declining via yes-or-no-p (with noninteractive nil simulation) or confirm fn:
              (let ((declined (orgx-diff-run-block (point-marker) :confirm (lambda (_) nil))))
                (should (eq t (plist-get declined :aborted)))
                (should (equal (orgx-diff-test--read target) "hello\nworld\n")))
              ;; Preview builds exact would-be buffer before apply
              (let ((preview-text nil)
                    (preview-bufs nil)
                    (seen-prompt nil))
                (cl-letf (((symbol-function 'ediff-buffers)
                           (lambda (_a b)
                             (push b preview-bufs)
                             (setq preview-text (with-current-buffer b (buffer-string))))))
                  (let ((res (orgx-diff-run-block
                              (point-marker)
                              :preview t
                              :confirm (lambda (p) (setq seen-prompt p) t))))
                    (should (string-match-p "Apply 1 hunk to doc\\.org" seen-prompt))
                    (should (eq t (plist-get res :clean)))
                    (should (equal preview-text (orgx-diff-test--read target)))
                    (should (equal (orgx-diff-test--read target) "HELLO\nworld\n")))
                  (dolist (pb preview-bufs)
                    (when (buffer-live-p pb) (kill-buffer pb)))))
              ;; Heading flipped to DONE
              (save-excursion
                (org-back-to-heading t)
                (should (equal "DONE" (org-get-todo-state))))
              ;; Re-running reports already-applied and stays DONE
              (let ((again (orgx-diff-run-block (point-marker) :confirm (lambda (_) t))))
                (should (eq t (plist-get again :clean)))
                (should (eq 'already-applied
                            (plist-get (car (plist-get again :results)) :status))))
              ;; Block ending with a stripped blank context line executes cleanly
              (write-region "HELLO\n\nworld\n" nil target)
              (when-let* ((tb (find-buffer-visiting target)))
                (with-current-buffer tb (revert-buffer t t t)))
              (goto-char (point-max))
              (insert "* TODO Trailing blank context\n"
                      "#+begin_src diff-apply :file doc.org\n"
                      "--- a/doc.org\n+++ b/doc.org\n"
                      "@@ -1,2 +1,2 @@\n"
                      "-HELLO\n+HI\n"
                      "\n"
                      "#+end_src\n")
              (re-search-backward "^#\\+begin_src")
              (let ((trail (orgx-diff-run-block (point-marker) :confirm (lambda (_) t))))
                (should (eq t (plist-get trail :clean)))
                (should (equal (orgx-diff-test--read target) "HI\n\nworld\n")))
              ;; Execute via Org Babel with orgx-diff-allow-unattended t on failing block
              (goto-char (point-min))
              (search-forward "* TODO Missing target text")
              (re-search-forward "^#\\+begin_src")
              (let ((orgx-diff-allow-unattended t))
                (org-babel-execute-src-block))
              (save-excursion
                (org-back-to-heading t)
                (should (equal "TODO" (org-get-todo-state)))))))
      (dolist (f (list target note))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest orgx-diff-insert-block-executes-cleanly-test ()
  (let* ((dir (make-temp-file "orgx-diff-ins-" t))
         (sub (expand-file-name "sub" dir))
         (target (expand-file-name "target.org" sub))
         (note (expand-file-name "review.org" dir)))
    (unwind-protect
        (progn
          (make-directory sub t)
          (write-region "line1\nline2\nold line\nline4\nline5\n" nil target)
          (write-region "* TODO Update target\n" nil note)
          (with-current-buffer (find-file-noselect note)
            (let ((org-mode-hook nil)
                  (org-confirm-babel-evaluate nil)
                  (orgx-diff-allow-unattended t))
              (org-mode)
              (goto-char (point-max))
              (orgx-diff-insert-block target "old line" "new line")
              (should (string-match-p ":file target\\.org :dir sub" (buffer-string)))
              (goto-char (point-min))
              (re-search-forward "^#\\+begin_src")
              (org-babel-execute-src-block)
              (should (equal (orgx-diff-test--read target)
                             "line1\nline2\nnew line\nline4\nline5\n")))))
      (dolist (f (list target note))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

;;; HITL Plan Collector, Domain, Digest Guard, Ops, Review Loop, State Sync

(require 'orgx-custom-id)

(ert-deftest orgx-diff-plan-collect-and-missing-ids-test ()
  (let* ((dir (make-temp-file "orgx-diff-col-" t))
         (note (expand-file-name "review.org" dir))
         (target (expand-file-name "doc.org" dir))
         (before-bufs (buffer-list)))
    (unwind-protect
        (progn
          (write-region "a\nb\nc\n" nil target)
          (write-region
           (concat "* DONE Already done\n:PROPERTIES:\n:CUSTOM_ID: done-one\n:END:\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -1,1 +1,1 @@\n-a\n+A\n#+end_src\n"
                   "* TODO No id yet\n"
                   "Some prose.\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -2,1 +2,1 @@\n-b\n+B\n#+end_src\n"
                   "* TODO No blocks\n:PROPERTIES:\n:CUSTOM_ID: no-blk\n:END:\nJust prose.\n")
           nil note)
          (let ((col1 (orgx-diff-plan-collect note)))
            (should (null (plist-get col1 :steps)))
            (should (= 1 (length (plist-get col1 :missing-ids))))
            (should (equal "No id yet"
                           (plist-get (car (plist-get col1 :missing-ids)) :title)))
            (should (equal (buffer-list) before-bufs)))
          ;; Fill CUSTOM_IDs explicitly and re-collect
          (with-current-buffer (find-file-noselect note)
            (let ((org-mode-hook nil)
                  (org-todo-keywords '((sequence "TODO" "|" "DONE"))))
              (org-mode)
              (orgx-fill-custom-ids :only-todo t :prefix "task-")
              (save-buffer))
            (kill-buffer (current-buffer)))
          (let ((col2 (orgx-diff-plan-collect note)))
            (should (null (plist-get col2 :missing-ids)))
            (should (= 1 (length (plist-get col2 :steps))))
            (should (equal "task-no-id-yet"
                           (plist-get (car (plist-get col2 :steps)) :id)))
            (should (equal "Some prose."
                           (plist-get (car (plist-get col2 :steps)) :prose)))
            (should (equal (buffer-list) before-bufs))))
      (dolist (f (list note target))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest orgx-diff-hitl-domain-digest-guard-and-reuse-test ()
  (let* ((dir (make-temp-file "orgx-diff-dom-" t))
         (orgx-diff-plan-directory (expand-file-name "plans" dir))
         (hitl-plan--store (make-hash-table :test #'equal))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (target (expand-file-name "doc.org" dir))
         (note (expand-file-name "review.org" dir)))
    (unwind-protect
        (progn
          (write-region "alpha\nbeta\n" nil target)
          (write-region
           (concat "* TODO Fix alpha\n:PROPERTIES:\n:CUSTOM_ID: fix-alpha\n:END:\n"
                   "Prose for alpha.\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -1,1 +1,1 @@\n-alpha\n+ALPHA\n#+end_src\n"
                   "* TODO Fix beta\n:PROPERTIES:\n:CUSTOM_ID: fix-beta\n:END:\n"
                   "Prose for beta.\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -2,1 +2,1 @@\n-beta\n+BETA\n#+end_src\n")
           nil note)
          (let* ((plan (orgx-diff-plan-create note))
                 (reused (orgx-diff-plan-create note)))
            (should (eq plan reused))
            (should (= 2 (length (hitl-plan-steps plan))))
            ;; Ops all have read-args, validate, describe
            (dolist (op-name '(apply skip defer edit))
              (let ((spec (hitl-plan-get-op 'orgx-diff op-name)))
                (should spec)
                (should (functionp (hitl-plan-op-spec-read-args spec)))
                (should (functionp (hitl-plan-op-spec-validate spec)))
                (should (functionp (hitl-plan-op-spec-describe spec)))))
            ;; Sanitize target accepts valid and rejects forged
            (let ((valid (hitl-plan-step-target (car (hitl-plan-steps plan))))
                  (orgx-bulk-mcp-allowed-files (list note target)))
              (should (equal (orgx-diff--domain-sanitize-target valid) valid))
              (should-error (orgx-diff--domain-sanitize-target
                             (plist-put (copy-sequence valid) :digests '("forged")))))
            ;; Modify first block after plan creation -> step gets status changed
            (with-current-buffer (find-file-noselect note)
              (goto-char (point-min))
              (search-forward "+ALPHA")
              (replace-match "+TAMPERED")
              (save-buffer))
            ;; Remove second heading -> step gets status missing
            (with-current-buffer (find-file-noselect note)
              (goto-char (point-min))
              (search-forward "* TODO Fix beta")
              (delete-region (line-beginning-position) (point-max))
              (save-buffer))
            (let ((orgx-diff-allow-unattended t))
              (hitl-plan-execute plan))
            (should (eq 'changed (hitl-plan-step-status (nth 0 (hitl-plan-steps plan)))))
            (should (eq 'missing (hitl-plan-step-status (nth 1 (hitl-plan-steps plan)))))
            (should (equal (orgx-diff-test--read target) "alpha\nbeta\n"))
            ;; Regenerate rebuilds plan from fresh note
            (hitl-plan-regenerate plan)
            (should (= 1 (length (hitl-plan-steps plan))))
            (should (eq 'pending (hitl-plan-step-status (car (hitl-plan-steps plan)))))))
      (dolist (f (list note target))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest orgx-diff-hitl-review-loop-quit-resume-and-state-sync-test ()
  (let* ((dir (make-temp-file "orgx-diff-loop-" t))
         (orgx-diff-plan-directory (expand-file-name "plans" dir))
         (hitl-plan--store (make-hash-table :test #'equal))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (target (expand-file-name "doc.org" dir))
         (note (expand-file-name "review.org" dir)))
    (unwind-protect
        (progn
          (write-region "line1\nline2\nline3\n" nil target)
          (write-region
           (concat "* TODO Step one\n:PROPERTIES:\n:CUSTOM_ID: s1\n:END:\nFirst prose.\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -1,1 +1,1 @@\n-line1\n+ONE\n#+end_src\n"
                   "* TODO Step two\n:PROPERTIES:\n:CUSTOM_ID: s2\n:END:\nSecond prose.\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -2,1 +2,1 @@\n-line2\n+TWO\n#+end_src\n"
                   "* TODO Step three :question:\n:PROPERTIES:\n:CUSTOM_ID: s3\n:END:\nQuestion prose.\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -3,1 +3,1 @@\n-line3\n+THREE\n#+end_src\n")
           nil note)
          (let ((plan (orgx-diff-plan-create note))
                (decisions '(accept quit))
                (seen-ediff nil))
            ;; First run: accept step 1, quit on step 2
            (let ((orgx-diff-review-choice-function
                   (lambda (_summary) (pop decisions))))
              (ignore-errors (hitl-plan-execute plan)))
            (should (eq 'paused (hitl-plan-status plan)))
            (should (eq 'done (hitl-plan-step-status (nth 0 (hitl-plan-steps plan)))))
            (should (eq 'pending (hitl-plan-step-status (nth 1 (hitl-plan-steps plan)))))
            (should (equal (orgx-diff-test--read target) "ONE\nline2\nline3\n"))
            ;; Resume: show-in-ediff on step 2, then skip step 2; accept step 3 (:question: stays open)
            (setq decisions '(show-in-ediff (skip . "not wanted") accept))
            (cl-letf (((symbol-function 'ediff-buffers)
                       (lambda (_a b)
                         (setq seen-ediff (with-current-buffer b (buffer-string)))
                         (kill-buffer b))))
              (let ((orgx-diff-review-choice-function
                     (lambda (_summary) (pop decisions))))
                (hitl-plan-execute plan)))
            (should (equal seen-ediff "ONE\nTWO\nline3\n"))
            (should (eq 'complete (hitl-plan-status plan)))
            (should (equal (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))
                           '(done skipped done)))
            (should (equal (orgx-diff-test--read target) "ONE\nline2\nTHREE\n"))
            ;; Verify note write-back: s1 DONE + LOGBOOK, s2 TODO + LOGBOOK Skipped, s3 stays TODO (:question:)
            (with-current-buffer (find-file-noselect note)
              (goto-char (orgx-diff--find-heading-by-id "s1"))
              (should (equal "DONE" (org-get-todo-state)))
              (goto-char (orgx-diff--find-heading-by-id "s2"))
              (should (equal "TODO" (org-get-todo-state)))
              (goto-char (orgx-diff--find-heading-by-id "s3"))
              (should (equal "TODO" (org-get-todo-state)))
              (should (string-match-p "Skipped: not wanted" (buffer-string)))
              (should (string-match-p "Applied diff-apply blocks" (buffer-string))))))
      (dolist (f (list note target))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (when-let* ((rb (get-buffer "*orgx-diff-review*")))
        (kill-buffer rb))
      (delete-directory dir t))))

(ert-deftest orgx-diff-hitl-needs-input-and-edit-test ()
  (let* ((dir (make-temp-file "orgx-diff-edit-" t))
         (orgx-diff-plan-directory (expand-file-name "plans" dir))
         (hitl-plan--store (make-hash-table :test #'equal))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (target (expand-file-name "doc.org" dir))
         (note (expand-file-name "review.org" dir)))
    (unwind-protect
        (progn
          (write-region "alpha\nbeta\n" nil target)
          (write-region
           (concat "* TODO Edit me\n:PROPERTIES:\n:CUSTOM_ID: s1\n:END:\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -1,1 +1,1 @@\n-alpha\n+WRONG\n#+end_src\n"
                   "* TODO Ask me\n:PROPERTIES:\n:CUSTOM_ID: s2\n:END:\n"
                   "#+begin_src diff-apply :file doc.org\n--- a/doc.org\n+++ b/doc.org\n@@ -2,1 +2,1 @@\n-beta\n+BETA\n#+end_src\n")
           nil note)
          (let* ((plan (orgx-diff-plan-create note))
                 (decisions '(edit accept (needs-input . "clarify beta")))
                 (orgx-diff-review-edit-function
                  (lambda (bmark)
                    (goto-char bmark)
                    (search-forward "+WRONG")
                    (replace-match "+EDITED")))
                 (orgx-diff-review-choice-function
                  (lambda (_summary) (pop decisions))))
            (hitl-plan-execute plan)
            (should (eq 'paused (hitl-plan-status plan)))
            (should (eq 'done (hitl-plan-step-status (nth 0 (hitl-plan-steps plan)))))
            (should (eq 'pending (hitl-plan-step-status (nth 1 (hitl-plan-steps plan)))))
            (should (equal (orgx-diff-test--read target) "EDITED\nbeta\n"))
            (with-current-buffer (find-file-noselect note)
              (goto-char (orgx-diff--find-heading-by-id "s2"))
              (should (member "needs_input" (org-get-tags nil t))))))
      (dolist (f (list note target))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (when-let* ((rb (get-buffer "*orgx-diff-review*")))
        (kill-buffer rb))
      (delete-directory dir t))))

(provide 'orgx-diff-test)
;;; orgx-diff-test.el ends here
