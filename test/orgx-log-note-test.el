;;; orgx-log-note-test.el --- LOGBOOK note filling tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Regression tests for native and programmatic notes.
;;; Code:
(require 'ert)
(require 'orgx)

(ert-deftest orgx-log-note-fills-native-insertion ()
  (with-temp-buffer
    (org-mode)
    (let ((fill-column 48))
      (insert "This deliberately long note has many words that should wrap to fit the configured width in the destination buffer.")
      (orgx--fill-log-note)
      (should (string-match-p "\\n" (buffer-string)))
      (should-not (string-match-p "words that should wrap to fit the configured width in the destination" (buffer-string))))))

(ert-deftest orgx-log-note-fills-programmatic-insertion ()
  (with-temp-buffer
    (org-mode)
    (let ((fill-column 48))
      (insert "* TODO Task\n")
      (goto-char (point-min))
      (orgx-entry-log-note "This deliberately long note has many words that should wrap to fit the configured width in the destination buffer.")
      (should-not (string-match-p "words that should wrap to fit the configured width in the destination" (buffer-string))))))

(ert-deftest orgx-log-note-preserves-source-blocks ()
  (with-temp-buffer
    (org-mode)
    (let ((fill-column 30)
          (code "this source line stays untouched even though it is long"))
      (insert "Prose that should be filled because it is much longer than the configured column.\n\n#+begin_example\n" code "\n#+end_example\n")
      (orgx--fill-log-note)
      (should (string-match-p (regexp-quote code) (buffer-string)))
      (should (string-match-p "\n" (buffer-substring-no-properties (point-min) (save-excursion (goto-char (point-min)) (search-forward "#+begin_example") (match-beginning 0))))))))

(provide 'orgx-log-note-test)
;;; orgx-log-note-test.el ends here
