;;; orgx-denote.el --- Denote note-taking integration for orgx -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, denote, convenience

;;; Commentary:
;; Denote integration for orgx:
;; - File discovery and filtering for active, completed, and plan notes
;; - Sequence-number (signature) sorting and category formatting in org-agenda
;; - Dedicated Denote agenda views (todos, questions, composite, completed plans)
;; - Standard Denote capture templates
;; - Capture of a linked heading per note with open TODOs
;;   (`orgx-denote-capture-open-items')

;;; Code:

(require 'seq)
(require 'map)
(require 'subr-x)
(require 'outline)
(require 'orgx)
(require 'orgx-capture)
(require 'org)
(require 'org-element)
(require 'org-agenda)
(require 'cl-lib)

(declare-function org-element--property "org-element-ast")
(autoload 'denote-directories "denote")
(declare-function denote-retrieve-filename-keywords-as-list "denote")
(declare-function denote-retrieve-filename-signature "denote")
(declare-function denote-org-capture "denote")
(declare-function denote-org-extract-org-subtree "denote")
(declare-function denote-format-link "denote")
(declare-function denote-journal-capture-entry-today "denote-journal-capture")
(declare-function denote-journal-capture-entry-for-date "denote-journal-capture")
(declare-function denote-journal-capture-timestamp "denote-journal-capture")

(declare-function orgx-skip-unless-open-question "orgx")
(declare-function orgx--ensure-agenda-file-buffer-mode "orgx")
(declare-function gen-mapc-async "gen")
(declare-function hitl-plan-restricted-p "hitl-plan")
(declare-function org-agenda-prepare "org-agenda")
(declare-function org-agenda-finalize "org-agenda")
(declare-function org-agenda-fit-window-to-buffer "org-agenda")
(declare-function org-get-agenda-file-buffer "org-agenda")

(defvar org-agenda-custom-commands)
(defvar org-agenda-overriding-header)
(defvar org-agenda-redo-command)
(defvar org-agenda-multi)
(defvar org-agenda-buffer-name)
(defvar org-agenda-use-tag-inheritance)
(defvar org-todo-keyword-faces)
(defvar orgx-todo-keywords)
(defvar uniquify-buffer-name-style)
(defvar orgx-shrink-tables)
(defvar denote-last-path)
(defvar org-done-keywords)
(defvar org-not-done-keywords)
(defvar org-todo-keywords-1)
(defvar org-capture-templates)
(defvar org-state)
(defvar org-last-state)

(defgroup orgx-denote nil
  "Denote integrations for orgx."
  :group 'orgx)

(defcustom orgx-denote-agenda-suppress-completed t
  "Suppress items from closed or completed notes in denote composite agenda."
  :type 'boolean
  :group 'orgx-denote)

(defcustom orgx-denote-agenda-suppress-halted t
  "Suppress items from halted, paused, or abandoned notes in composite agenda."
  :type 'boolean
  :group 'orgx-denote)

(defcustom orgx-denote-completed-statuses
  '("complete" "completed" "executed" "closed" "done" "finished")
  "Lowercase status strings marking a denote note as completed."
  :type '(repeat string)
  :group 'orgx-denote)

(defcustom orgx-denote-completed-tags '("x" "done")
  "Denote tags or filetags marking a note as completed."
  :type '(repeat string)
  :group 'orgx-denote)

(defcustom orgx-denote-halted-statuses
  '("abandoned" "abanoned" "aborted" "halted" "paused" "hold"
    "canceled" "cancelled" "stopped")
  "Lowercase status strings marking a denote note as halted or abandoned."
  :type '(repeat string)
  :group 'orgx-denote)

(defcustom orgx-denote-halted-tags
  '("abandoned" "halted" "paused" "canceled" "cancelled" "hold")
  "Denote tags or filetags marking a note as halted or abandoned."
  :type '(repeat string)
  :group 'orgx-denote)

(defcustom orgx-denote-agenda-warm-inhibit-vc t
  "When non-nil, disable VC probes while bulk-warming Denote buffers."
  :type 'boolean
  :group 'orgx-denote)

(defcustom orgx-denote-agenda-prefilter-with-rg t
  "When non-nil, use ripgrep (`rg') to skip Denote files with no active items.
Files with live modified buffers are always kept.  Falls back to full
file lists when `rg' is unavailable or reports an error."
  :type 'boolean
  :group 'orgx-denote)

(defcustom orgx-denote-agenda-use-tag-inheritance t
  "Value of `org-agenda-use-tag-inheritance' for Denote agenda views.
Setting this to nil speeds up scanning by skipping ancestor tag lookups,
but headings will only match their own local tags."
  :type 'boolean
  :group 'orgx-denote)

(defcustom orgx-denote-composite-single-pass t
  "When non-nil, render composite Denote views via single-pass collection.
When nil, fall back to the 5-block `tags'/`tags-todo' specification."
  :type 'boolean
  :group 'orgx-denote)

(defcustom orgx-denote-scope-exclude-tags
  '("fiction" "manuscript" "clippings" "journal" "knitting")
  "Default Denote tags excluded by the scoped work agenda view (`dw')."
  :type '(repeat string)
  :group 'orgx-denote)

(defvar orgx-denote--files-cache nil
  "Per-dispatch hash table caching Denote file lists and classifications.
Bound dynamically during a single agenda dispatch or redo.")

(defvar orgx-denote--frontmatter-read-limit 2048
  "Maximum number of leading bytes inspected for Denote frontmatter keywords.")

(defconst orgx-denote-agenda-category-width 8
  "Max width in characters for `orgx-denote-agenda-category'.")

;;; Denote link storage

(declare-function denote-file-is-in-denote-directory-p "denote")
(declare-function denote-file-has-denoted-filename-p "denote")
(declare-function denote-retrieve-filename-identifier "denote")
(declare-function denote-get-link-description "denote")
(defvar org-store-link-plist)

(defun orgx-denote--store-non-org-link (original &rest args)
  "Call ORIGINAL with ARGS, avoiding Org parsing in non-Org Denote files."
  (if (derived-mode-p 'org-mode)
      (apply original args)
    (when-let* ((file (buffer-file-name))
                ((file-regular-p file))
                ((denote-file-is-in-denote-directory-p file))
                ((denote-file-has-denoted-filename-p file))
                (identifier (denote-retrieve-filename-identifier file))
                (description (denote-get-link-description file)))
      (org-link-store-props :type "denote" :description description
                            :link (concat "denote:" identifier))
      org-store-link-plist)))

(advice-add 'denote-link-ol-store :around #'orgx-denote--store-non-org-link)

;;; File discovery and classification

(defun orgx-denote--cached-get (key compute)
  "Return cached value for KEY in `orgx-denote--files-cache', or call COMPUTE."
  (if (not orgx-denote--files-cache)
      (funcall compute)
    (let ((sentinel 'orgx-denote--cache-miss))
      (let ((val (map-elt orgx-denote--files-cache key sentinel)))
        (if (eq val sentinel)
            (let ((computed (funcall compute)))
              (setf (map-elt orgx-denote--files-cache key) computed)
              computed)
          val)))))

(defun orgx-denote--call-with-files-cache (fn)
  "Call FN with a fresh `orgx-denote--files-cache' if none is active."
  (if orgx-denote--files-cache
      (funcall fn)
    (let ((orgx-denote--files-cache (make-hash-table :test #'equal)))
      (funcall fn))))

(defun orgx-denote-files ()
  "Return every .org file across all directories in `denote-directories'.
Computed fresh on each call outside a cached agenda dispatch so newly
added notes are picked up."
  (when (fboundp 'denote-directories)
    (orgx-denote--cached-get
     'all-files
     (lambda ()
       (thread-last
         (denote-directories)
         (seq-mapcat (lambda (dir) (directory-files-recursively dir "\\.org\\'"))))))))

(defun orgx-denote--parse-frontmatter-keywords (keys)
  "Parse Org keyword values for KEYS from current buffer before first heading.
Returns an alist mapping uppercased key names to lists of raw value strings.
Avoids initializing `org-mode' or invoking `org-collect-keywords'."
  (let* ((key-re (regexp-opt keys t))
         (line-re (concat "^#\\+" key-re ":[ \t]*\\(.*\\)$"))
         (case-fold-search t)
         (limit (save-excursion
                  (goto-char (point-min))
                  ;; builder-lint: ignore-next style-org-raw-heading-regex -- fast pre-scan without org-mode
                  (if (re-search-forward "^\\*+ " nil t)
                      (match-beginning 0)
                    (point-max))))
         result)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward line-re limit t)
        (let* ((k (upcase (match-string-no-properties 1)))
               (v (string-trim (match-string-no-properties 2)))
               (entry (assoc k result)))
          (if entry
              (setcdr entry (cons v (cdr entry)))
            (push (list k v) result)))))
    (mapcar (lambda (entry) (cons (car entry) (nreverse (cdr entry)))) result)))

(defun orgx-denote--frontmatter-matches-p (statuses tags)
  "Return non-nil if current buffer matches STATUSES or TAGS in frontmatter."
  (let* ((kws (orgx-denote--parse-frontmatter-keywords
               '("EXECUTION_STATUS" "STATUS" "FILETAGS")))
         (status (or (car (alist-get "EXECUTION_STATUS" kws nil nil #'string-equal))
                     (car (alist-get "STATUS" kws nil nil #'string-equal))))
         (filetags (alist-get "FILETAGS" kws nil nil #'string-equal)))
    (or (and status (member (downcase (string-trim status)) statuses))
        (and filetags
             (seq-some (lambda (raw)
                         (let ((ft (split-string raw "[: \t]+" t)))
                           (seq-some (lambda (tag) (member tag ft)) tags)))
                       filetags)))))

(defun orgx-denote--file-keywords (file)
  "Return filename keywords for FILE without starting `org-mode'."
  (if (fboundp 'denote-retrieve-filename-keywords-as-list)
      (denote-retrieve-filename-keywords-as-list file)
    (when (string-match "__\\([a-zA-Z0-9_]+\\)\\."
                        (file-name-nondirectory file))
      (split-string (match-string 1 (file-name-nondirectory file)) "_"))))

(defun orgx-denote--file-signature (file)
  "Return denote signature string for FILE, or empty string if absent."
  (or (and (stringp file)
           (if (fboundp 'denote-retrieve-filename-signature)
               (denote-retrieve-filename-signature file)
             (when (string-match "==\\([0-9a-zA-Z]+\\)--"
                                 (file-name-nondirectory file))
               (match-string 1 (file-name-nondirectory file)))))
      ""))

(defun orgx-denote--file-matches-p (file statuses tags)
  "Return non-nil if FILE matches TAGS in filename or STATUSES/TAGS frontmatter."
  (when (and file (file-exists-p file))
    (orgx-denote--cached-get
     (list 'file-matches file statuses tags)
     (lambda ()
       (let ((kws (orgx-denote--file-keywords file)))
         (or (seq-some (lambda (tag) (member tag kws)) tags)
             (if-let* ((buf (get-file-buffer file)))
                 (with-current-buffer buf
                   (org-with-wide-buffer
                    (orgx-denote--frontmatter-matches-p statuses tags)))
               (with-temp-buffer
                 (insert-file-contents file nil 0 orgx-denote--frontmatter-read-limit)
                 (orgx-denote--frontmatter-matches-p statuses tags)))))))))

(defun orgx-denote-file-completed-p (file)
  "Return non-nil if FILE represents a closed or completed denote note.
Checks filename keywords against `orgx-denote-completed-tags', and note
frontmatter against `orgx-denote-completed-statuses' and those tags."
  (orgx-denote--file-matches-p
   file orgx-denote-completed-statuses orgx-denote-completed-tags))

(defun orgx-denote-file-halted-p (file)
  "Return non-nil if FILE represents a halted, paused, or abandoned note.
Checks filename keywords against `orgx-denote-halted-tags', and note
frontmatter against `orgx-denote-halted-statuses' and those tags."
  (orgx-denote--file-matches-p
   file orgx-denote-halted-statuses orgx-denote-halted-tags))

(defun orgx-denote-file-suppressed-p (file)
  "Return non-nil if FILE should be suppressed from denote composite agendas.
Honors `orgx-denote-agenda-suppress-completed' and
`orgx-denote-agenda-suppress-halted'."
  (or (and orgx-denote-agenda-suppress-completed
           (orgx-denote-file-completed-p file))
      (and orgx-denote-agenda-suppress-halted
           (orgx-denote-file-halted-p file))))

(defun orgx-denote--buffer-plan-p ()
  "Return non-nil if current buffer is tagged as a plan or tracker."
  (when-let* ((filetags (alist-get "FILETAGS"
                                   (orgx-denote--parse-frontmatter-keywords '("FILETAGS"))
                                   nil nil #'string-equal)))
    (seq-some (lambda (raw)
                (let ((tags (split-string raw "[: \t]+" t)))
                  (or (member "plan" tags) (member "tracker" tags))))
              filetags)))

(defun orgx-denote-plan-file-p (file)
  "Return non-nil if FILE represents a plan or tracker note."
  (when (and file (file-exists-p file))
    (let ((kws (orgx-denote--file-keywords file))
          (base (file-name-nondirectory file)))
      (or (member "plan" kws)
          (member "tracker" kws)
          (string-match-p "_plan" base)
          (string-match-p "_tracker" base)
          (if-let* ((buf (get-file-buffer file)))
              (with-current-buffer buf
                (org-with-wide-buffer
                 (orgx-denote--buffer-plan-p)))
            (with-temp-buffer
              (insert-file-contents file nil 0 orgx-denote--frontmatter-read-limit)
              (orgx-denote--buffer-plan-p)))))))

(defun orgx-denote-active-files ()
  "Return all denote files that are neither completed nor halted."
  (orgx-denote--cached-get
   'active-files
   (lambda ()
     (seq-remove (lambda (f)
                   (or (orgx-denote-file-completed-p f)
                       (orgx-denote-file-halted-p f)))
                 (orgx-denote-files)))))

(defun orgx-denote-closed-files ()
  "Return closed Denote files, including notes tagged x.
Computed on each call so agenda redo picks up newly closed notes."
  (orgx-denote--cached-get
   'closed-files
   (lambda ()
     (seq-filter #'orgx-denote-file-completed-p (orgx-denote-files)))))

(defun orgx-denote-composite-files ()
  "Return files to include in the denote composite agenda view.
Honors `orgx-denote-agenda-suppress-completed' and
`orgx-denote-agenda-suppress-halted'."
  (orgx-denote--cached-get
   (list 'composite-files
         orgx-denote-agenda-suppress-completed
         orgx-denote-agenda-suppress-halted)
   (lambda ()
     (seq-remove #'orgx-denote-file-suppressed-p (orgx-denote-files)))))

(defun orgx-denote-completed-plan-files ()
  "Return all denote files that are completed plans or trackers."
  (orgx-denote--cached-get
   'completed-plan-files
   (lambda ()
     (seq-filter (lambda (f)
                   (and (orgx-denote-plan-file-p f)
                        (orgx-denote-file-completed-p f)))
                 (orgx-denote-files)))))

(defun orgx-denote-halted-plan-files ()
  "Return denote plan or tracker files that are halted, paused, or abandoned."
  (orgx-denote--cached-get
   'halted-plan-files
   (lambda ()
     (seq-filter (lambda (f)
                   (and (orgx-denote-plan-file-p f)
                        (orgx-denote-file-halted-p f)))
                 (orgx-denote-files)))))

(cl-defun orgx-denote-scoped-files (&key signature-prefixes exclude-tags include-tags
                                         (suppress t) prefilter)
  "Return Denote files filtered by signature prefixes and tags.
SIGNATURE-PREFIXES is a list of leading signature strings (e.g. (\"2\" \"7\")).
When non-nil, only notes whose signature starts with a prefix match.
EXCLUDE-TAGS drops notes having any listed filename keyword.
INCLUDE-TAGS keeps only notes having at least one listed filename keyword.
When SUPPRESS is non-nil (default), exclude completed and halted notes.
When PREFILTER is non-nil, narrow via `orgx-denote-prefilter-active-files'."
  (let* ((cache-key (list 'scoped-files
                          signature-prefixes exclude-tags include-tags suppress
                          orgx-denote-agenda-suppress-completed
                          orgx-denote-agenda-suppress-halted))
         (files
          (orgx-denote--cached-get
           cache-key
           (lambda ()
             (seq-filter
              (lambda (file)
                (let ((sig (and signature-prefixes (orgx-denote--file-signature file)))
                      (kws (and (or exclude-tags include-tags)
                                (orgx-denote--file-keywords file))))
                  (and (or (null signature-prefixes)
                           (seq-some (lambda (prefix) (string-prefix-p prefix sig))
                                     signature-prefixes))
                       (or (null include-tags)
                           (seq-some (lambda (tag) (member tag kws)) include-tags))
                       (or (null exclude-tags)
                           (not (seq-some (lambda (tag) (member tag kws)) exclude-tags)))
                       (or (not suppress)
                           (not (orgx-denote-file-suppressed-p file))))))
              (orgx-denote-files))))))
    (if prefilter
        (orgx-denote-prefilter-active-files files)
      files)))

(defun orgx-denote--active-todo-keywords ()
  "Return deduplicated non-done TODO keyword names for agenda prefiltering."
  (orgx-not-done-keywords))

(defun orgx-denote--rg-active-pattern ()
  "Return ripgrep regex matching headings with active TODOs or `:question:'."
  (let ((kws (mapconcat #'regexp-quote (orgx-denote--active-todo-keywords) "|")))
    (concat "^\\*+ (?:(?:" kws ")(?:[ \\t]|$)|.*:question:)")))

(defun orgx-denote--rg-denote-hits ()
  "Return hash table of `.org' paths under `denote-directories' with matches.
Matches active TODOs or `:question:' tags via ripgrep.  Returns nil if `rg'
is unavailable, disabled, or exits with an error."
  (when (and orgx-denote-agenda-prefilter-with-rg
             (fboundp 'denote-directories)
             (executable-find "rg"))
    (let ((dirs (seq-filter #'file-directory-p
                            (mapcar #'expand-file-name (denote-directories)))))
      (when dirs
        (orgx-denote--cached-get
         (list 'rg-hits dirs (orgx-denote--rg-active-pattern))
         (lambda ()
           (let ((pattern (orgx-denote--rg-active-pattern)))
             (with-temp-buffer
               (let ((status (apply #'call-process
                                    "rg" nil t nil
                                    "-l" "--no-messages" "--glob" "*.org"
                                    "-e" pattern dirs)))
                 (cond
                  ((memq status '(0 1))
                   (let ((table (make-hash-table :test #'equal)))
                     (dolist (line (split-string (buffer-string) "\n" t))
                       (setf (map-elt table (expand-file-name line)) t))
                     table))
                  (t nil)))))))))))

(defun orgx-denote-prefilter-active-files (files)
  "Filter FILES using ripgrep to those likely to hold active TODOs or questions.
Files with live modified buffers and files outside `denote-directories' are
always retained.  Returns FILES unchanged if prefiltering is disabled or
unavailable."
  (let ((hits (orgx-denote--rg-denote-hits)))
    (if (not hits)
        files
      (let ((roots (when (fboundp 'denote-directories)
                     (mapcar (lambda (d) (file-name-as-directory (expand-file-name d)))
                             (denote-directories)))))
        (seq-filter
         (lambda (file)
           (let* ((expanded (expand-file-name file))
                  (buf (get-file-buffer expanded))
                  (in-denote (seq-some (lambda (r) (string-prefix-p r expanded)) roots)))
             (or (not in-denote)
                 (and buf (buffer-modified-p buf))
                 (map-elt hits expanded))))
         files)))))

(defun orgx-denote-composite-agenda-files ()
  "Return unsuppressed Denote files prefiltered for active composite items."
  (orgx-denote-prefilter-active-files (orgx-denote-composite-files)))

(defun orgx-denote-skip-if-completed-note ()
  "Skip the current heading if visiting a suppressed denote note."
  (when (orgx-denote-file-suppressed-p (buffer-file-name))
    (or (outline-next-heading) (point-max))))

;;; Agenda settings and signature sorting

(defun orgx-denote-agenda-category ()
  "Return sequence-number label for the denote agenda prefix."
  (let* ((file (buffer-file-name))
         (seq (or (and file (fboundp 'denote-retrieve-filename-signature)
                       (denote-retrieve-filename-signature file)) "")))
    (string-pad (truncate-string-to-width seq orgx-denote-agenda-category-width nil nil "…")
                orgx-denote-agenda-category-width)))

(defun orgx-denote-agenda-cmp-signature (a b)
  "Order agenda lines A and B by the denote signature of their source file."
  (let* ((file-a (get-text-property 0 'org-category a))
         (file-b (get-text-property 0 'org-category b))
         (sig-a (or (and file-a (fboundp 'denote-retrieve-filename-signature)
                         (denote-retrieve-filename-signature file-a)) ""))
         (sig-b (or (and file-b (fboundp 'denote-retrieve-filename-signature)
                         (denote-retrieve-filename-signature file-b)) "")))
    (cond ((string< sig-a sig-b) -1)
          ((string< sig-b sig-a) 1)
          (t 0))))

(defun orgx-denote-agenda-settings (header &optional files-form)
  "Return shared `org-agenda-custom-commands' settings for a denote view.
HEADER is the overriding agenda header.
Scopes to FILES-FORM (defaults to `(orgx-denote-files)'), sorts by denote
signature, and formats the sequence category."
  `((org-agenda-files ,(or files-form '(orgx-denote-files)))
    (org-agenda-skip-function-global nil)
    (org-agenda-overriding-header ,header)
    (org-agenda-use-tag-inheritance ,orgx-denote-agenda-use-tag-inheritance)
    (org-agenda-sorting-strategy '(user-defined-up))
    (org-agenda-cmp-user-defined #'orgx-denote-agenda-cmp-signature)
    (org-agenda-prefix-format '((todo . " %i %-8(orgx-denote-agenda-category) ")
                                (tags . " %i %-8(orgx-denote-agenda-category) ")))))

;;; Buffer warming and asynchronous agenda execution

(defcustom orgx-denote-agenda-warm-chunk-size 5
  "Number of denote buffers to open per timer tick during background warming."
  :type 'natnum
  :group 'orgx-denote)

(defcustom orgx-denote-agenda-warm-delay 0.005
  "Delay in seconds between buffer warming chunks."
  :type 'number
  :group 'orgx-denote)

(defvar orgx-denote--warm-buffer-table nil
  "Hash table mapping expanded file names to live buffers during bulk warming.")

(defun orgx-denote--build-buffer-table ()
  "Return a hash table mapping live visiting file names to buffers."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (buf (buffer-list))
      (when-let* ((name (buffer-file-name buf)))
        (setf (map-elt table (expand-file-name name)) buf)))
    table))

(defun orgx-denote--file-warmed-p (file)
  "Return non-nil if FILE is visited in a live buffer derived from `org-mode'."
  (when-let* ((buf (if orgx-denote--warm-buffer-table
                       (map-elt orgx-denote--warm-buffer-table (expand-file-name file))
                     (get-file-buffer file))))
    (and (buffer-live-p buf)
         (with-current-buffer buf
           (derived-mode-p 'org-mode)))))

(defun orgx-denote--call-in-fast-warm-env (fn)
  "Call FN with settings tuned for bulk background Denote file opening."
  (let ((vc-handled-backends (if orgx-denote-agenda-warm-inhibit-vc
                                 nil
                               vc-handled-backends))
        (uniquify-buffer-name-style nil)
        (orgx-shrink-tables nil)
        (gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024)))
        (orgx-denote--warm-buffer-table (or orgx-denote--warm-buffer-table
                                            (orgx-denote--build-buffer-table)))
        (orig-find-buffer-visiting (symbol-function 'find-buffer-visiting)))
    ;; Avoid O(N^2) linear scans across `buffer-list' during large batches.
    (cl-letf (((symbol-function 'find-buffer-visiting)
               (lambda (filename &optional predicate)
                 (if (or predicate find-file-visit-truename (null filename))
                     (funcall orig-find-buffer-visiting filename predicate)
                   (let ((buf (map-elt orgx-denote--warm-buffer-table
                                       (expand-file-name filename))))
                     (if (and buf (buffer-live-p buf))
                         buf
                       (let ((found (funcall orig-find-buffer-visiting filename)))
                         (when found
                           (setf (map-elt orgx-denote--warm-buffer-table
                                          (expand-file-name filename))
                                 found))
                         found)))))))
      (funcall fn))))

(defun orgx-denote--visit-file (file)
  "Safely visit FILE in the background and bury its buffer."
  (when (and file (stringp file) (file-exists-p file))
    (let* ((expanded (expand-file-name file))
           (buf (if orgx-denote--warm-buffer-table
                    (map-elt orgx-denote--warm-buffer-table expanded)
                  (get-file-buffer file))))
      (if (buffer-live-p buf)
          (with-current-buffer buf
            (unless (derived-mode-p 'org-mode)
              (org-mode)))
        (let ((enable-local-variables (if (and (fboundp 'hitl-plan-restricted-p)
                                               (hitl-plan-restricted-p))
                                          nil
                                        enable-local-variables))
              (enable-dir-local-variables (if (and (fboundp 'hitl-plan-restricted-p)
                                                   (hitl-plan-restricted-p))
                                              nil
                                            enable-dir-local-variables))
              (vc-handled-backends (if orgx-denote-agenda-warm-inhibit-vc
                                       nil
                                     vc-handled-backends))
              (uniquify-buffer-name-style nil)
              (orgx-shrink-tables nil))
          (when-let* ((new-buf (find-file-noselect file)))
            (when (buffer-live-p new-buf)
              (with-current-buffer new-buf
                (unless (derived-mode-p 'org-mode)
                  (org-mode)))
              (when orgx-denote--warm-buffer-table
                (setf (map-elt orgx-denote--warm-buffer-table expanded) new-buf))
              (bury-buffer new-buf))))))))

;;;###autoload
(cl-defun orgx-denote-warm-buffers-and-run (files on-done &key label
                                                  (chunk-size orgx-denote-agenda-warm-chunk-size)
                                                  (delay orgx-denote-agenda-warm-delay))
  "Warm unvisited FILES in yielding batches, then call ON-DONE.
LABEL names the batch job.
CHUNK-SIZE is the number of files per batch and DELAY the pause
between batches.
Batches run through `gen-mapc-async'.  If all FILES are already open in
buffers in `org-mode' (or in noninteractive batch mode), calls ON-DONE
immediately."
  (let* ((all (seq-filter #'stringp (mapcar #'expand-file-name files)))
         (buf-table (orgx-denote--build-buffer-table))
         (cold (let ((orgx-denote--warm-buffer-table buf-table))
                 (seq-filter (lambda (f) (not (orgx-denote--file-warmed-p f))) all))))
    (if (or noninteractive (null cold))
        (progn
          (when (and noninteractive cold)
            (let ((orgx-denote--warm-buffer-table buf-table))
              (orgx-denote--call-in-fast-warm-env
               (lambda () (mapc #'orgx-denote--visit-file cold)))))
          (when on-done (funcall on-done)))
      (message "Warming %d Denote file%s for %s..."
               (length cold) (if (= (length cold) 1) "" "s") (or label "agenda"))
      (let ((visit-one (lambda (f)
                         (let ((orgx-denote--warm-buffer-table buf-table))
                           (orgx-denote--call-in-fast-warm-env
                            (lambda () (orgx-denote--visit-file f)))))))
        (if (fboundp 'gen-mapc-async)
            (gen-mapc-async
             visit-one
             cold
             :chunk-size (max 1 (or chunk-size 5))
             :idle nil
             :delay (or delay 0.005)
             :name (format "orgx-denote-warm%s" (if label (format ":%s" label) ""))
             :on-progress (lambda (done total)
                            (when (or (= done total) (= (% done 25) 0))
                              (message "Warming Denote files for %s: %d/%d..."
                                       (or label "agenda") done total)))
             :on-done (lambda ()
                        (message "Denote files ready. Rendering %s..." (or label "agenda"))
                        (when on-done
                          (condition-case err
                              (funcall on-done)
                            (error
                             (display-warning 'orgx-denote
                                              (format "Error rendering %s: %s"
                                                      (or label "agenda")
                                                      (error-message-string err))
                                              :error))))))
          ;; Fallback when gen.el is not loaded
          (letrec ((rem cold)
                   (total (length cold))
                   (done-count 0)
                   (step
                    (lambda ()
                      (let ((count 0)
                            (limit (max 1 (or chunk-size 5)))
                            (orgx-denote--warm-buffer-table buf-table))
                        (orgx-denote--call-in-fast-warm-env
                         (lambda ()
                           (while (and rem (< count limit))
                             (condition-case err
                                 (orgx-denote--visit-file (pop rem))
                               (error (display-warning 'orgx-denote
                                                       (error-message-string err) :warning)))
                             (cl-incf count)
                             (cl-incf done-count))))
                        (message "Warming Denote files for %s: %d/%d..."
                                 (or label "agenda") done-count total)
                        (if (null rem)
                            (progn
                              (message "Denote files ready. Rendering %s..." (or label "agenda"))
                              (when on-done
                                (condition-case err
                                    (funcall on-done)
                                  (error
                                   (display-warning 'orgx-denote
                                                    (format "Error rendering %s: %s"
                                                            (or label "agenda")
                                                            (error-message-string err))
                                                    :error)))))
                          (run-at-time (or delay 0.005) nil step))))))
            (run-at-time (or delay 0.005) nil step)))))))

;;;###autoload
(defun orgx-denote-agenda-todos ()
  "Show all TODO items across the denote note tree."
  (interactive)
  (let ((files (orgx-denote-files)))
    (orgx-denote-warm-buffers-and-run
     files
     (lambda ()
       (let ((org-agenda-files files))
         (org-tags-view t (orgx-todo-match-expr (orgx-not-done-keywords) "+" "-question"))))
     :label "todos")))

;;;###autoload
(defun orgx-denote-agenda-questions ()
  "Show all human questions across the denote tree."
  (interactive)
  (let ((files (orgx-denote-files)))
    (orgx-denote-warm-buffers-and-run
     files
     (lambda ()
       (let ((org-agenda-files files))
         (org-tags-view t "+question|+TODO=\"QUESTION\"")))
     :label "questions")))

;;;###autoload
(defun orgx-denote-agenda-composite ()
  "Show composite denote agenda, suppressing closed/completed notes."
  (interactive)
  (let ((files (orgx-denote-composite-files)))
    (orgx-denote-warm-buffers-and-run
     files
     (lambda ()
       (let ((orgx-denote-agenda-suppress-completed t)
             (orgx-denote-agenda-suppress-halted t)
             (org-agenda-files files))
         (org-tags-view t (orgx-todo-match-expr (orgx-not-done-keywords) "+" "-question"))))
     :label "composite")))

;;;###autoload
(defun orgx-denote-agenda-completed-plans ()
  "Show all items from completed plans across the denote tree."
  (interactive)
  (let ((files (orgx-denote-completed-plan-files)))
    (orgx-denote-warm-buffers-and-run
     files
     (lambda ()
       (let ((org-agenda-files files))
         (org-tags-view t (orgx-todo-match-expr (orgx-done-keywords) "+"))))
     :label "completed-plans")))

(defun orgx-denote--file-active-todos (file)
  "Return active TODO summary plist for FILE, or nil if it has none.
Returned plist has keys :file, :name, :title, :signature, :marker,
:count, and :states.  MARKER points to the first active TODO heading."
  (when (and (stringp file)
             (string-suffix-p ".org" file)
             (file-readable-p file))
    (when-let* ((buf (org-get-agenda-file-buffer file)))
      (with-current-buffer buf
        (org-with-wide-buffer
         (let ((not-done (or org-not-done-keywords
                             (seq-remove (lambda (kw) (member kw org-done-keywords))
                                         org-todo-keywords-1)))
               (first-pos nil)
               (count 0)
               (states nil))
           (org-map-entries
            (lambda ()
              (when-let* ((state (org-get-todo-state)))
                (when (member state not-done)
                  (unless first-pos
                    (setq first-pos (point-marker)))
                  (cl-incf count)
                  (unless (member state states)
                    (push state states))))))
           (when (> count 0)
             (list :file file
                   :name (file-name-nondirectory file)
                   :title (or (car (alist-get "TITLE"
                                              (orgx-denote--parse-frontmatter-keywords '("TITLE"))
                                              nil nil #'string-equal))
                              (file-name-base file))
                   :signature (and (fboundp 'denote-retrieve-filename-signature)
                                   (denote-retrieve-filename-signature file))
                   :marker first-pos
                   :count count
                   :states (nreverse states)))))))))

;;;###autoload
(defun orgx-denote-agenda-todo-files-view (&optional match)
  "Render an `org-agenda' view listing files with active TODOs by title.
Scans `org-agenda-files' and inserts one line per file that has at
least one non-done TODO heading, sorted by file name.  A signature,
when present, appears before the title in brackets.  MATCH is
accepted for compatibility with `org-agenda-custom-commands' and ignored."
  (org-agenda-prepare "Denote Todo Files")
  (let* ((files (org-agenda-files nil 'ifmode))
         (entries (sort (seq-keep #'orgx-denote--file-active-todos files)
                        (lambda (a b)
                          (string< (plist-get a :name)
                                   (plist-get b :name)))))
         (default-header (propertize "Files with active TODOs\n"
                                     'face 'org-agenda-structure)))
    (let ((inhibit-read-only t))
      (org-agenda--insert-overriding-header default-header)
      (seq-do
       (lambda (entry)
        (let* ((file (plist-get entry :file))
               (title (plist-get entry :title))
                (signature (plist-get entry :signature))
               (marker (plist-get entry :marker))
               (count (plist-get entry :count))
               (states (string-join (plist-get entry :states) ", "))
               (summary (format "(%d: %s)" count states))
                (line (concat "  "
                              (when (and signature (not (string-empty-p signature)))
                                (format "[%s] " signature))
                              title "  "
                             (propertize summary 'face 'org-todo)
                             "\n")))
          (add-text-properties
           0 (length line)
           (list 'org-marker marker
                 'org-hd-marker marker
                 'org-category file
                 'type "todo"
                 'priority 0
                 'mouse-face 'highlight
                 'help-echo (format "%s - %s %s" file title summary))
           line)
          (insert line)))
       entries)
      (setq org-agenda-redo-command
            `(orgx-denote-agenda-todo-files-view ,match))
      (add-text-properties (point-min) (point-max)
                           `(org-redo-cmd ,org-agenda-redo-command))))
  (unless org-agenda-multi
    (goto-char (point-min))
    (org-agenda-fit-window-to-buffer)
    (org-agenda-finalize)))

;;;###autoload
(defun orgx-denote-agenda-todo-files (&optional arg)
  "Show an agenda list of titles with active TODOs sorted by file name.
By default scans active Denote files via `orgx-denote-composite-files'.
With prefix ARG, scans `org-agenda-files' instead."
  (interactive "P")
  (let* ((files (if arg
                    (org-agenda-files)
                  (orgx-denote-composite-files)))
         (lprops `((org-agenda-files ',files))))
    (orgx-denote-warm-buffers-and-run
     files
     (lambda ()
       (let ((org-agenda-files files))
         (orgx-denote-agenda-todo-files-view))
       (when-let* ((buf (get-buffer org-agenda-buffer-name)))
         (with-current-buffer buf
           (let ((inhibit-read-only t))
             (add-text-properties (point-min) (point-max)
                                  `(org-lprops ,lprops))))))
     :label "todo-files")))

(defconst orgx-denote--composite-headers
  '("Human questions"
    "Pending Considerations"
    "Active Tasks"
    "Tasks"
    "Agent tasks")
  "Section headers for the composite Denote agenda view.")

(defconst orgx-denote--composite-blocks
  '((tags "+question|TODO=\"QUESTION\""
          ((org-agenda-skip-function #'orgx-skip-unless-open-question)
           (org-agenda-overriding-header "Human questions")))
    (tags-todo "TODO=\"CONSIDER\"|TODO=\"MUST\""
               ((org-agenda-overriding-header "Pending Considerations")))
    (tags-todo "TODO=\"INPROGRESS\"|TODO=\"PAUSED\"|TODO=\"SCHEDULED\"|TODO=\"BLOCKED\""
               ((org-agenda-overriding-header "Active Tasks")))
    (tags-todo "-agent-question-TODO=\"QUESTION\""
               ((org-agenda-overriding-header "Tasks")))
    (tags-todo "+agent-question-TODO=\"QUESTION\"-TODO=\"CONSIDER\"-TODO=\"MUST\"-TODO=\"INPROGRESS\"-TODO=\"PAUSED\"-TODO=\"SCHEDULED\"-TODO=\"BLOCKED\""
               ((org-agenda-overriding-header "Agent tasks"))))
  "Shared agenda blocks for composite Denote views.")

(defun orgx-denote--composite-format-entry (file sig heading todo tags marker)
  "Format one composite agenda entry line with standard Org text properties.
FILE is the source path, SIG its Denote signature, HEADING raw text,
TODO keyword (or nil), TAGS list, and MARKER the heading marker."
  (let* ((cat (string-pad
               (truncate-string-to-width sig orgx-denote-agenda-category-width nil nil "…")
               orgx-denote-agenda-category-width))
         (todo-face (and todo
                         (or (cdr (assoc todo (bound-and-true-p org-todo-keyword-faces)))
                             'org-todo)))
         (todo-str (if todo (concat (propertize todo 'face todo-face) " ") ""))
         (tags-str (if tags
                       (concat "  " (propertize (concat ":" (string-join tags ":") ":")
                                                'face 'org-tag))
                     ""))
         (line (concat "  " cat " " todo-str heading tags-str "\n")))
    (add-text-properties
     0 (length line)
     (list 'org-marker marker
           'org-hd-marker marker
           'org-category file
           'tags tags
           'todo-state todo
           'type "tags"
           'priority 0
           'txt heading
           'mouse-face 'highlight
           'help-echo (format "%s - %s" file heading))
     line)
    line))

(defun orgx-denote--composite-collect-file (file buckets)
  "Scan FILE once and push matching heading records into vector BUCKETS."
  (when (and (stringp file) (string-suffix-p ".org" file) (file-readable-p file))
    (when-let* ((buf (org-get-agenda-file-buffer file)))
      (let ((sig (orgx-denote--file-signature file))
            (local-only (not orgx-denote-agenda-use-tag-inheritance)))
        (with-current-buffer buf
          (org-with-wide-buffer
           (let ((not-done (or org-not-done-keywords
                               (seq-remove (lambda (kw) (member kw org-done-keywords))
                                           org-todo-keywords-1))))
             (goto-char (point-min))
             (while (outline-next-heading)
               (let* ((todo (org-get-todo-state))
                      (open-p (and todo (member todo not-done)))
                      (tags (org-get-tags nil local-only))
                      (has-q (or (equal todo "QUESTION") (member "question" tags)))
                      (has-agent (member "agent" tags)))
                 (when (or open-p has-q)
                   (let* ((marker nil)
                          (entry nil)
                          (push-to
                           (lambda (idx)
                             (unless entry
                               (setq marker (point-marker)
                                     entry (cons sig
                                                 (orgx-denote--composite-format-entry
                                                  file sig
                                                  (org-get-heading t t t t)
                                                  todo tags marker))))
                             (push entry (aref buckets idx)))))
                     ;; 0: Human questions
                     (when (and has-q
                                (null (save-excursion (orgx-skip-unless-open-question))))
                       (funcall push-to 0))
                     ;; 1: Pending Considerations
                     (when (and open-p (member todo '("CONSIDER" "MUST")))
                       (funcall push-to 1))
                     ;; 2: Active Tasks
                     (when (and open-p
                                (member todo '("INPROGRESS" "PAUSED" "SCHEDULED" "BLOCKED")))
                       (funcall push-to 2))
                     ;; 3: Tasks (non-agent, non-question)
                     (when (and open-p (not has-agent) (not has-q))
                       (funcall push-to 3))
                     ;; 4: Agent tasks
                     (when (and open-p has-agent (not has-q)
                                (not (member todo '("CONSIDER" "MUST" "INPROGRESS"
                                                    "PAUSED" "SCHEDULED" "BLOCKED"))))
                       (funcall push-to 4)))))))))))))

;;;###autoload
(defun orgx-denote-agenda-composite-view (&optional match)
  "Render the 5-section Denote composite agenda in a single pass over files.
Scans `org-agenda-files' once per file and buckets entries under
`orgx-denote--composite-headers', sorted by Denote signature.
MATCH is accepted for compatibility with `org-agenda-custom-commands'."
  (org-agenda-prepare "Denote Composite Agenda")
  (orgx-denote--call-with-files-cache
   (lambda ()
     (let* ((files (org-agenda-files nil 'ifmode))
            (buckets (make-vector 5 nil)))
       (seq-do (lambda (f) (orgx-denote--composite-collect-file f buckets)) files)
       (let ((inhibit-read-only t))
         (dotimes (i 5)
           (let ((header (nth i orgx-denote--composite-headers))
                 (items (sort (aref buckets i)
                              (lambda (a b) (string< (car a) (car b))))))
             (insert (propertize header 'face 'org-agenda-structure) "\n")
             (seq-do (lambda (item) (insert (cdr item))) items)))
         (setq org-agenda-redo-command `(orgx-denote-agenda-composite-view ,match))
         (add-text-properties (point-min) (point-max)
                              `(org-redo-cmd ,org-agenda-redo-command))))))
  (unless org-agenda-multi
    (goto-char (point-min))
    (org-agenda-fit-window-to-buffer)
    (org-agenda-finalize)))

(defconst orgx-denote-agenda-commands
  `(("d" . "denote database files")
    ("da" "Denote Agenda" todo ""
     ,(orgx-denote-agenda-settings "Denote Agenda: All"))
    ("df" "Denote Files with Active TODOs" orgx-denote-agenda-todo-files-view ""
     ,(orgx-denote-agenda-settings "Denote Files with Active TODOs"
                                   '(orgx-denote-composite-agenda-files)))
    ("dz" "Closed Denote Files with Unresolved TODOs"
     orgx-denote-agenda-todo-files-view ""
     ,(orgx-denote-agenda-settings "Closed Denote Files with Unresolved TODOs"
                                   '(orgx-denote-closed-files)))
    ("dt" "Denote Agenda Tasks (without agent or questions)"
     ((tags-todo "-agent-question-TODO=\"QUESTION\""
                 ((org-agenda-overriding-header "Denote Agenda"))))
     ,(orgx-denote-agenda-settings "Denote Agenda: Tasks"))
    ("dn" "Denote Agenda (without agent)"
     ((tags-todo "-agent"
                 ((org-agenda-overriding-header "Denote (non) Agent Tasks"))))
     ,(orgx-denote-agenda-settings "Denote Agenda: Non-agent tasks"))
    ("dg" "Denote Agenda (agent only)"
     ((tags-todo "+agent-question-TODO=\"QUESTION\""
                 ((org-agenda-overriding-header "Denote Agent Tasks"))))
     ,(orgx-denote-agenda-settings "Denote Agenda: Agent tasks"))
    ("dq" "Human Questions"
     ((tags "+question|TODO=\"QUESTION\""
            ((org-agenda-skip-function #'orgx-skip-unless-open-question)
             (org-agenda-overriding-header "Human Questions"))))
     ,(orgx-denote-agenda-settings nil))
    ("dc" "Denote Composite Agenda"
     orgx-denote-agenda-composite-view ""
     ,(orgx-denote-agenda-settings nil '(orgx-denote-composite-agenda-files)))
    ("d7" "Denote Agent & Plans (sig 7*)"
     orgx-denote-agenda-composite-view ""
     ,(orgx-denote-agenda-settings "Agent & Plans (sig 7*)"
                                   '(orgx-denote-scoped-files :signature-prefixes '("7")
                                                              :prefilter t)))
    ("d2" "Denote Engineering & Scope (sig 2*)"
     orgx-denote-agenda-composite-view ""
     ,(orgx-denote-agenda-settings "Engineering & Scope (sig 2*)"
                                   '(orgx-denote-scoped-files :signature-prefixes '("2")
                                                              :prefilter t)))
    ("dw" "Denote Work Scoped (sig 2*,7*, filtered)"
     orgx-denote-agenda-composite-view ""
     ,(orgx-denote-agenda-settings
       "Work Scoped (sig 2*,7*)"
       '(orgx-denote-scoped-files :signature-prefixes '("2" "7")
                                  :exclude-tags orgx-denote-scope-exclude-tags
                                  :prefilter t)))
    ("dp" "Denote Writing & Manuscripts (sig 4*,5*)"
     orgx-denote-agenda-composite-view ""
     ,(orgx-denote-agenda-settings "Writing & Manuscripts (sig 4*,5*)"
                                   '(orgx-denote-scoped-files :signature-prefixes '("4" "5")
                                                              :prefilter t)))
    ("de" "Denote Essays & Research (sig 1*,3*, no clippings)"
     orgx-denote-agenda-composite-view ""
     ,(orgx-denote-agenda-settings
       "Essays & Research (sig 1*,3*)"
       '(orgx-denote-scoped-files :signature-prefixes '("1" "3")
                                  :exclude-tags '("clippings")
                                  :prefilter t)))
    ("dx" "Completed Plans"
     ((tags "+question|TODO=\"QUESTION\""
            ((org-agenda-skip-function #'orgx-skip-unless-open-question)
             (org-agenda-overriding-header "Open Questions in Completed Plans")))
      (tags-todo "TODO=\"INPROGRESS\"|TODO=\"PAUSED\"|TODO=\"SCHEDULED\"|TODO=\"BLOCKED\""
                 ((org-agenda-overriding-header "Active/Incomplete Tasks in Completed Plans")))
      (tags-todo "-agent-question-TODO=\"QUESTION\""
                 ((org-agenda-overriding-header "Tasks in Completed Plans")))
      (tags-todo "+agent-question-TODO=\"QUESTION\""
                 ((org-agenda-overriding-header "Agent Tasks in Completed Plans")))
      (tags ,(orgx-todo-match-expr (orgx-done-keywords))
            ((org-agenda-overriding-header "Completed Tasks in Completed Plans"))))
     ,(orgx-denote-agenda-settings "Completed Plans" '(orgx-denote-completed-plan-files)))
    ("dh" "Halted/Abandoned Plans"
     ((tags-todo "-agent-question-TODO=\"QUESTION\""
                 ((org-agenda-overriding-header "Open Tasks in Halted/Abandoned Plans")))
      (tags-todo "+agent-question-TODO=\"QUESTION\""
                 ((org-agenda-overriding-header "Agent Tasks in Halted/Abandoned Plans")))
      (tags "+question|TODO=\"QUESTION\""
            ((org-agenda-skip-function #'orgx-skip-unless-open-question)
             (org-agenda-overriding-header "Open Questions in Halted/Abandoned Plans"))))
     ,(orgx-denote-agenda-settings "Halted/Abandoned Plans" '(orgx-denote-halted-plan-files))))
  "List of Denote agenda commands for `org-agenda-custom-commands'.")

;;;###autoload
(defun orgx-denote-agenda-for-signature (prefixes &optional exclude-tags)
  "Open a composite Denote agenda restricted to signature PREFIXES.
PREFIXES is a list of leading signature strings.  Optional EXCLUDE-TAGS
drops notes matching those filename keywords.  Interactively, prompt for
comma-separated signature prefixes and optional excluded tags."
  (interactive
   (let* ((all-sigs (delete-dups
                     (seq-filter (lambda (s) (not (string-empty-p s)))
                                 (mapcar #'orgx-denote--file-signature
                                         (orgx-denote-files)))))
          (choices (delete-dups
                    (append (seq-map (lambda (s) (substring s 0 1)) all-sigs)
                            (seq-map (lambda (s) (substring s 0 (min 2 (length s)))) all-sigs))))
          (selected (completing-read-multiple "Signature prefix(es): " (sort choices #'string<)))
          (excluded (completing-read-multiple "Exclude tag(s) (optional): " nil)))
     (list selected (seq-remove #'string-empty-p excluded))))
  (orgx-denote--call-with-files-cache
   (lambda ()
     (let* ((files (orgx-denote-scoped-files :signature-prefixes prefixes
                                             :exclude-tags exclude-tags
                                             :prefilter t))
            (label (format "sig:%s" (string-join (or prefixes '("all")) ","))))
       (orgx-denote-warm-buffers-and-run
        files
        (lambda ()
          (let ((org-agenda-files files)
                (org-agenda-skip-function-global nil)
                (org-agenda-sorting-strategy '(user-defined-up))
                (org-agenda-cmp-user-defined #'orgx-denote-agenda-cmp-signature)
                (org-agenda-prefix-format '((todo . " %i %-8(orgx-denote-agenda-category) ")
                                            (tags . " %i %-8(orgx-denote-agenda-category) "))))
            (org-tags-view t (orgx-todo-match-expr (orgx-not-done-keywords) "+" "-question"))))
        :label label)))))

(defun orgx-denote--resolve-agenda-command (cmd composite-keys)
  "Resolve custom agenda command CMD using live config and COMPOSITE-KEYS."
  (cond
   ((and (not orgx-denote-composite-single-pass)
         (member (car cmd) composite-keys))
    (list (car cmd) (cadr cmd)
          orgx-denote--composite-blocks
          (nth 4 cmd)))
   ((equal (car cmd) "dx")
    (let ((blocks (seq-map
                   (lambda (blk)
                     (pcase blk
                       (`(tags ,_match ,settings)
                        (let ((header (cadr (assq 'org-agenda-overriding-header settings))))
                          (if (and (stringp header)
                                   (string-prefix-p "Completed Tasks" header))
                              (list 'tags (orgx-todo-match-expr (orgx-done-keywords))
                                    settings)
                            blk)))
                       (_ blk)))
                   (nth 2 cmd))))
      (list (car cmd) (cadr cmd) blocks (nth 3 cmd))))
   (t cmd)))

;;;###autoload
(defun orgx-denote-setup-agenda-commands ()
  "Register Denote custom commands into `org-agenda-custom-commands'."
  (interactive)
  (when (boundp 'org-agenda-custom-commands)
    (let ((composite-keys '("dc" "d7" "d2" "dw" "dp" "de")))
      (seq-do (lambda (cmd)
                (let ((entry (orgx-denote--resolve-agenda-command cmd composite-keys)))
                  (setq org-agenda-custom-commands
                        (cons entry (seq-remove (lambda (c) (equal (car c) (car entry)))
                                                org-agenda-custom-commands)))))
              orgx-denote-agenda-commands))))

(defun orgx-denote--extract-command-files (entry)
  "Extract the list of files specified by custom command ENTRY, if any."
  (let* ((settings (if (listp (nth 2 entry))
                       (nth 3 entry)
                     (nth 4 entry)))
         (files-binding (assq 'org-agenda-files settings)))
    (when files-binding
      (condition-case nil
          (eval (cadr files-binding) t)
        (error nil)))))

(defun orgx-denote--agenda-dispatcher-advice (orig-fn &optional arg keys restriction)
  "Warm custom agenda files before calling ORIG-FN with ARG, KEYS, RESTRICTION."
  (let* ((key-str (and keys (format "%s" keys))))
    (if key-str
        (orgx-denote--call-with-files-cache
         (lambda ()
           (let* ((custom (assoc key-str (and (boundp 'org-agenda-custom-commands)
                                              org-agenda-custom-commands)))
                  (files (and (proper-list-p custom)
                              custom (orgx-denote--extract-command-files custom)))
                  (cold (and (consp files)
                             (seq-filter (lambda (f)
                                           (and (stringp f)
                                                (not (orgx-denote--file-warmed-p f))))
                                         files)))
                  (cache orgx-denote--files-cache))
             (if cold
                 (let ((origin (current-buffer))
                       (origin-window (selected-window))
                       (commands org-agenda-custom-commands)
                       (agenda-files org-agenda-files))
                   (orgx-denote-warm-buffers-and-run
                    files
                    (lambda ()
                      (if (buffer-live-p origin)
                          (let ((org-agenda-custom-commands commands)
                                (org-agenda-files agenda-files)
                                (orgx-denote--files-cache cache))
                            (if (window-live-p origin-window)
                                (with-selected-window origin-window
                                  (with-current-buffer origin
                                    (funcall orig-fn arg keys restriction)))
                              (with-current-buffer origin
                                (funcall orig-fn arg keys restriction))))
                        (display-warning 'orgx-denote
                                         "Agenda cancelled: the originating buffer was killed"
                                         :warning)))
                    :label key-str))
               (funcall orig-fn arg keys restriction)))))
      (funcall orig-fn arg keys restriction))))

(advice-add 'org-agenda :around #'orgx-denote--agenda-dispatcher-advice)

(defun orgx-denote--ensure-agenda-file-buffer-mode (buf)
  "Ensure buffer BUF returned by `org-get-agenda-file-buffer' is in `org-mode'."
  (when (and (buffer-live-p buf)
             (when-let* ((file (buffer-file-name buf)))
               (string-match-p "\\.org\\'" file))
             (with-current-buffer buf (not (derived-mode-p 'org-mode))))
    (let ((enable-local-variables (if (and (fboundp 'hitl-plan-restricted-p)
                                           (hitl-plan-restricted-p))
                                      nil
                                    enable-local-variables))
          (enable-dir-local-variables (if (and (fboundp 'hitl-plan-restricted-p)
                                               (hitl-plan-restricted-p))
                                          nil
                                        enable-dir-local-variables)))
      (with-current-buffer buf
        (org-mode))))
  buf)

(unless (advice-member-p #'orgx--ensure-agenda-file-buffer-mode
                         'org-get-agenda-file-buffer)
  (advice-add 'org-get-agenda-file-buffer :filter-return
              #'orgx-denote--ensure-agenda-file-buffer-mode))


;;; Capture template integration

;;; Open-items capture

(defcustom orgx-denote-capture-dedupe 'prompt
  "How `orgx-denote-capture-open-items' treats notes already linked at the target.
`prompt' asks each time, `skip' drops them silently, and `include' keeps
them.  A note is already linked when a child heading of the target
contains a `denote:ID' link to it."
  :type '(choice (const prompt) (const skip) (const include))
  :group 'orgx-denote)

(defun orgx-denote--file-id (file)
  "Return the denote identifier of FILE, or nil if its name has none."
  (let ((name (file-name-nondirectory file)))
    (when (string-match "\\`\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" name)
      (match-string 1 name))))

(defun orgx-denote--file-title (file)
  "Return the `#+title:' of FILE, falling back to its base name."
  (with-temp-buffer
    (insert-file-contents file nil 0 orgx-denote--frontmatter-read-limit)
    (or (car (alist-get "TITLE" (orgx-denote--parse-frontmatter-keywords '("TITLE"))
                        nil nil #'string-equal))
        (file-name-base file))))

(defun orgx-denote--has-open-items-p (file keywords)
  "Return non-nil if FILE has a heading whose TODO keyword is in KEYWORDS."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((org-todo-keywords (list (cons 'sequence (append keywords '("|" "DONE"))))))
      (org-mode)
      (catch 'found
        (org-map-entries
         (lambda ()
           (when-let* ((state (org-get-todo-state)))
             (when (member state keywords)
               (throw 'found t)))))
        nil))))

(defun orgx-denote--open-note-files (files tags keywords)
  "Return the denote notes in FILES that fit TAGS and KEYWORDS.
A note needs every tag in TAGS and a heading in one of KEYWORDS."
  (seq-filter (lambda (file)
                (and (orgx-denote--file-id file)
                     (seq-every-p (lambda (tag)
                                    (member tag (denote-retrieve-filename-keywords-as-list file)))
                                  tags)
                     (orgx-denote--has-open-items-p file keywords)))
              files))

(defun orgx-denote--peer-linked-ids ()
  "Return denote IDs linked from headings that would peer new children at point.
When point is on a heading these are its direct children; otherwise
they are the top-level headings of the buffer."
  (save-excursion
    (save-restriction
      (widen)
      (let* ((heading-p (org-at-heading-p))
             (level (if heading-p (1+ (org-outline-level)) 1))
             (end (if heading-p (save-excursion (org-end-of-subtree t t)) (point-max)))
             (ids nil)
             (continue (if heading-p
                           (progn (forward-line 1)
                                  (if (org-at-heading-p) t (outline-next-heading)))
                         (goto-char (point-min))
                         (if (org-at-heading-p) t (outline-next-heading)))))
        (while (and continue (< (point) end))
          (when (= (org-current-level) level)
            (when-let* ((prop-id (org-entry-get (point) "DENOTE_ID")))
              (push prop-id ids))
            (let* ((title (org-get-heading t t t t))
                   (links (org-element-map
                              (org-element-parse-secondary-string title '(link))
                              'link #'identity)))
              (dolist (l links)
                (let ((raw (or (org-element-property :path l)
                               (org-element-property :raw-link l))))
                  (when (string-match "\\(?:denote:\\)?\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" raw)
                    (push (match-string 1 raw) ids))))))
          (setq continue (outline-next-heading)))
        (delete-dups (nreverse ids))))))

(defun orgx-denote--existing-done-or-archived-ids ()
  "Return denote IDs of any headings in current buffer that are DONE or archived."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((ids nil)
            (done-kws (orgx-done-keywords)))
        (while (not (eobp))
          (when (org-at-heading-p)
            (let* ((done-p (or (org-entry-is-done-p)
                               (member (org-get-todo-state) done-kws)))
                   (archived-p (or (and (fboundp 'org-in-archived-heading-p)
                                        (org-in-archived-heading-p))
                                   (member org-archive-tag (org-get-tags))))
                   (id (org-entry-get (point) "DENOTE_ID")))
              (unless id
                (let ((title (org-get-heading t t t t)))
                  (when (and title (string-match "\\(?:denote:\\)?\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" title))
                    (setq id (match-string 1 title)))))
              (when (and id (or done-p archived-p))
                (push id ids))))
          (unless (outline-next-heading)
            (goto-char (point-max))))
        (delete-dups (nreverse ids))))))

(defun orgx-denote--target-marker (target)
  "Return a marker at the heading of refile TARGET, or at the start of its file."
  (with-current-buffer (find-file-noselect (nth 1 target))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (or (nth 3 target) (point-min)))
        (point-marker)))))

(defun orgx-denote--unlinked-files (files linked)
  "Return FILES to capture, given the denote IDs LINKED already under the target.
Notes in LINKED are dropped, kept, or chosen per `orgx-denote-capture-dedupe'."
  (let ((dups (seq-filter (lambda (file) (member (orgx-denote--file-id file) linked))
                          files)))
    (pcase (if dups orgx-denote-capture-dedupe 'include)
      ('include files)
      ('skip (seq-difference files dups))
      (_ (pcase (completing-read
                 (format "%d note(s) already linked here: " (length dups))
                 '("skip" "include" "choose") nil t nil nil "skip")
           ("include" files)
           ("choose"
            (let ((readd (completing-read-multiple
                          "Add anyway: " (seq-map #'file-name-nondirectory dups))))
              (seq-difference
               files
               (seq-remove (lambda (file) (member (file-name-nondirectory file) readd))
                           dups))))
           (_ (seq-difference files dups)))))))

(defun orgx-denote--link-headings (files)
  "Return org text with one top-level `denote:' link heading per file in FILES.
Brackets are stripped from titles and `%' is escaped for `org-capture'.
Sets the DENOTE_ID property for idempotency."
  (string-join
   (seq-map (lambda (file)
              (let ((id (orgx-denote--file-id file))
                    (title (thread-last
                             (orgx-denote--file-title file)
                             (replace-regexp-in-string "[][]" "")
                             (replace-regexp-in-string "%" "\\\\%"))))
                (format "* [[denote:%s][%s]]\n:PROPERTIES:\n:DENOTE_ID: %s\n:END:"
                        id title id)))
            files)
   "\n"))

;;;###autoload
(defun orgx-denote-capture-open-items (&optional files)
  "Capture one linked heading per denote note that has open TODO items.
FILES defaults to every active note, filtered by tags prompted for.
When FILES is given, as from a `denote-dash' view, it is used as is.
Prompts for which TODO keywords count as open, then for a target
heading via `org-refile'.  Notes already linked from a child of the
target are handled per `orgx-denote-capture-dedupe'.  The headings land
in an `org-capture' buffer under the target."
  (interactive)
  (let* ((candidates (or files (orgx-denote-active-files)))
         (tags (unless files
                 (completing-read-multiple
                  "Tags (empty for any): "
                  (delete-dups (seq-mapcat #'denote-retrieve-filename-keywords-as-list candidates)))))
         (known (with-temp-buffer
                  (org-mode)
                  (seq-remove (lambda (kw) (member kw org-done-keywords)) org-todo-keywords-1)))
         (keywords (or (seq-remove #'string-empty-p
                                   (completing-read-multiple "TODO keywords (empty for all open): " known nil t))
                       known))
         (open-files (orgx-denote--open-note-files candidates tags keywords)))
    (when (null open-files)
      (user-error "No notes with open items matching %s" (string-join keywords ", ")))
    (let* ((marker (orgx-denote--target-marker
                    (org-refile-get-location "Capture open denote items under")))
           (target-buf (marker-buffer marker))
           (done-or-archived-ids
            (with-current-buffer target-buf
              (orgx-denote--existing-done-or-archived-ids)))
           (active-files (seq-remove (lambda (file)
                                       (member (orgx-denote--file-id file)
                                               done-or-archived-ids))
                                     open-files))
           (kept (orgx-denote--unlinked-files
                  active-files
                  (with-current-buffer target-buf
                    (save-excursion
                      (goto-char marker)
                      (orgx-denote--peer-linked-ids))))))
      (when (null kept)
        (user-error "Every matching note is already linked or done/archived under the target"))
      (let ((org-capture-templates
             `(("o" "denote open items" entry
                (function ,(lambda ()
                             (set-buffer (marker-buffer marker))
                             (goto-char marker)))
                ,(orgx-denote--link-headings kept)
                :empty-lines 0))))
        (org-capture nil "o")))))

(autoload 'orgx-refile-denote "orgx-refile-denote" nil t)

;;;###autoload
(defalias 'orgx-denote-refile #'orgx-refile-denote)

(defalias 'orgx-refile-to-denote #'orgx-refile-denote)

(provide 'orgx-denote)
;;; orgx-denote.el ends here
