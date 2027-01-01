;;; orgx-mcp-test.el --- Tests for orgx-mcp.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'org)
(require 'mcpkit)
(require 'orgx-bulk)
(require 'orgx-bulk-ops)
(require 'orgx-bulk-agenda)
(require 'orgx-bulk-buffer)
(require 'orgx-mcp)

(ert-deftest orgx-mcp-provider-test ()
  "The Orgx provider contributes its own service."
  (let ((mcpkit-registry nil))
    (should (equal (orgx-mcp-provider) '(orgx)))
    (should (mcpkit-get-service 'orgx))))

(defun orgx-mcp-test--call (tool args &optional timeout)
  "Invoke registered TOOL's handler with ARGS and return its result.
Waits up to TIMEOUT seconds for asynchronous callbacks.
Signal an error carrying the handler's error message on failure."
  (let ((tool-obj (map-elt (mcpkit-service-tools orgx-mcp-service) tool))
        (done-p nil)
        (outcome nil)
        (deadline (+ (float-time) (or timeout 20.0))))
    (funcall (mcpkit-tool-handler tool-obj) args
             (lambda (err res)
               (setq outcome (cons err res)
                     done-p t)))
    (while (and (not done-p) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless done-p
      (error "Timed out waiting for tool `%s'" tool))
    (when (car outcome)
      (error "%s" (car outcome)))
    (cdr outcome)))

(defmacro orgx-mcp-test--with-file (var content &rest body)
  "Bind VAR to a temp org file holding CONTENT and run BODY."
  (declare (indent 2))
  `(let* ((orgx-bulk-directory (make-temp-file "orgx-mcp-bulk-dir-" t))
          (,var (make-temp-file "orgx-mcp-" nil ".org" ,content))
          (org-todo-keywords '((sequence "TODO" "|" "DONE" "CANCELED")))
          (org-agenda-files (list ,var))
          (hitl-plan--store (make-hash-table :test #'equal))
          (orgx-bulk-mcp-allowed-files (list ,var))
          (orgx-bulk-log-notes 'ignore))
     (unwind-protect
         (cl-letf (((symbol-function 'display-buffer) #'ignore))
           (with-current-buffer (find-file-noselect ,var)
             (org-mode)
             (org-set-regexps-and-options))
           ,@body)
       (dolist (buf (buffer-list))
         (when (or (and (buffer-file-name buf)
                        (equal (expand-file-name (buffer-file-name buf))
                               (expand-file-name ,var)))
                   (string-match-p "\\`\\( \\)?\\*Org Agenda" (buffer-name buf))
                   (string-prefix-p "*hitl-plan:" (buffer-name buf)))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (when (file-exists-p ,var)
         (delete-file ,var))
       (when (file-directory-p orgx-bulk-directory)
         (delete-directory orgx-bulk-directory t)))))

(ert-deftest orgx-mcp-capture-target-test ()
  (let ((org-capture-templates '(("t" "Task" entry (file "/default") "")
                                 ("at" "Agent task" entry (file "/agent-task") "")
                                 ("aj" "Agent journal" entry (file "/agent-j") ""))))
    (should (equal (orgx-mcp-capture-target '("att" "at")) '(file "/agent-task")))
    (should (equal (orgx-mcp-capture-target '("ajj" "aj")) '(file "/agent-j")))
    (should (equal (orgx-mcp-capture-target '("zz")) '(file "/default"))))
  (let ((org-capture-templates nil))
    (should (equal (orgx-mcp-capture-target '("at"))
                   (list 'file (expand-file-name "~/org/agentic.org"))))))

(ert-deftest orgx-mcp-capture-context-test ()
  "Agents discover the actual targets instead of assuming filenames."
  (let ((org-directory "/tmp/org")
        (org-capture-templates
         '(("att" "Quick" entry (file "quick.org") "")
           ("aptt" "Needs plan" entry (file "candidates.org") "")
           ("artt" "Plans" entry (file "plans.org") ""))))
    (let ((context (orgx-mcp-test--call "org_capture_context" nil)))
      (should (equal (plist-get (plist-get context :quick) :file)
                     "/tmp/org/quick.org"))
      (should (equal (plist-get (plist-get context :planning) :file)
                     "/tmp/org/candidates.org"))
      (should (equal (plist-get (plist-get context :plan) :file)
                     "/tmp/org/plans.org")))))

(ert-deftest orgx-mcp-capture-run-test ()
  (let ((f (make-temp-file "orgx-mcp-cap" nil ".org" "* Tasks\n")))
    (unwind-protect
        (progn
          (orgx-mcp-capture-run (list 'file f) "TODO write" "some body")
          (let ((text (with-temp-buffer (insert-file-contents f) (buffer-string))))
            (should (string-match-p "^\\*+ TODO write$" text))
            (should (string-match-p ":CREATED:  \\[[0-9-]+ [A-Za-z]+ [0-9:]+\\]" text))
            (should (string-match-p "^some body$" text)))
          (orgx-mcp-capture-run (list 'file f) "TODO bare")
          (should (string-match-p "^\\*+ TODO bare\n:PROPERTIES:\n:CREATED:.*\n:CUSTOM_ID: bare\n:END:\n"
                                  (with-temp-buffer (insert-file-contents f) (buffer-string)))))
      (when-let* ((b (find-buffer-visiting f)))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b))
      (delete-file f))))

(ert-deftest orgx-mcp-capture-fills-and-uniquifies-test ()
  (let ((f (make-temp-file "orgx-capture" nil ".org")))
    (unwind-protect
        (progn
          (orgx-mcp-capture-run (list 'file f) "TODO same" (make-string 100 ?a))
          (orgx-mcp-capture-run (list 'file f) "TODO same" "A long paragraph with several words that should wrap neatly when captured into an org task buffer for later reading.")
          (with-temp-buffer
            (insert-file-contents f)
            (should (search-forward ":CUSTOM_ID: same-2" nil t))
            (should (search-forward ":CUSTOM_ID: same" nil t))
            (goto-char (point-min))
            (should (re-search-forward "A long paragraph[^\n]*\n[^\n]*reading\." nil t))))
      (when-let* ((b (find-buffer-visiting f)))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b))
      (delete-file f))))

;; Fixture: a temp agentic.org served by the "att" template.
(ert-deftest orgx-mcp-close-task-test ()
  (let* ((dir (make-temp-file "orgx-close" t))
         (f (expand-file-name "agentic.org" dir))
         (plan "/x/20260101T101010--a-plan__plan.org")
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (org-capture-templates `(("att" "Task" entry (file ,f) ""))))
    (unwind-protect
        (progn
          (with-temp-file f
            (insert "* TODO [[denote:20260101T101010][A plan]]\n* TODO other\n"))
          (should (equal (orgx-mcp-close-task plan) f))
          (with-temp-buffer
            (insert-file-contents f)
            (should (string-match-p "^\\* DONE \\[\\[denote:20260101T101010" (buffer-string)))
            (should (string-match-p "^\\* TODO other" (buffer-string))))
          (should-not (orgx-mcp-close-task plan))
          (should-error (orgx-mcp-close-task "/x/no-id.org") :type 'user-error))
      (when-let* ((b (get-file-buffer f))) (kill-buffer b))
      (delete-directory dir t))))

(ert-deftest orgx-mcp-capture-run-clock-in-test ()
  (let ((captured nil))
    (cl-letf (((symbol-function 'org-capture)
               (lambda (_goto keys)
                 (setq captured (assoc keys org-capture-templates)))))
      (orgx-mcp-capture-run '(file "/x") "h" nil t)
      (should (plist-get (nthcdr 5 captured) :clock-in))
      (orgx-mcp-capture-run '(file "/x") "h")
      (should-not (plist-get (nthcdr 5 captured) :clock-in))
      (should (equal (nth 3 captured) '(file "/x"))))))

(ert-deftest orgx-mcp-tools-registered-test ()
  (should (seq-every-p (lambda (name) (map-elt (mcpkit-service-tools orgx-mcp-service) name))
                       '("org_capture_task" "org_capture_journal" "org_capture_clock_in"
                         "bulk_ops" "bulk_plan_create" "bulk_plan_list"
                         "bulk_plan_status" "bulk_plan_discard" "bulk_plan_execute"
                         "org_heading_get" "org_heading_set_property"
                         "org_link_source_plan"
                         "org_heading_set_todo" "org_heading_append_note"
                         "org_fill_file" "org_fill_custom_ids" "org_set_heading_ids"
                         "org_diff_block_status" "org_diff_block_create"
                         "orgx_diff_plan_create" "orgx_diff_plan_status"))))

(ert-deftest orgx-mcp-capture-tools-test ()
  (let ((calls nil))
    (cl-letf (((symbol-function 'orgx-mcp-capture-run)
               (lambda (&rest args) (push args calls)))
              ((symbol-function 'orgx-mcp-capture-target) (lambda (keys) keys)))
      (let ((r (orgx-mcp-test--call "org_capture_task" '(:heading "write" :body "b"))))
        (should (equal (plist-get r :heading) "TODO write"))
        (should (equal (plist-get r :target) "task"))
        (should (equal (car calls) '(("att" "at") "TODO write" "b"))))
      (should (equal (plist-get (orgx-mcp-test--call "org_capture_task" '(:heading "TODO x"))
                                :heading)
                     "TODO x"))
      (orgx-mcp-test--call "org_capture_task" '(:heading "Plan this" :kind "planning"))
      (should (equal (caar calls) '("aptt" "apt")))
      (orgx-mcp-test--call "org_capture_task" '(:heading "Existing plan" :kind "plan"))
      (should (equal (caar calls) '("artt" "art")))
      (let ((r (orgx-mcp-test--call "org_capture_journal" '(:heading "dear diary"))))
        (should (equal (plist-get r :heading) "dear diary"))
        (should (equal (plist-get r :target) "journal"))
        (should (equal (car calls) '(("ajj" "aj") "dear diary" nil))))
      (let ((r (orgx-mcp-test--call "org_capture_clock_in" '(:heading "go"))))
        (should (equal (plist-get r :heading) "TODO go"))
        (should (equal (plist-get r :target) "clock-in"))
        (should (equal (car calls) '(("att" "at") "TODO go" nil t)))))))

(ert-deftest orgx-mcp-bulk-ops-test ()
  (let* ((res (orgx-mcp-test--call "bulk_ops" nil))
         (ops (append (plist-get res :ops) nil))
         (names (mapcar (lambda (o) (plist-get o :name)) ops)))
    (should (member "todo-state" names))
    (should (member "schedule" names))
    (should (member "archive-sibling" names))
    (should (member "property-set" names))))

(ert-deftest orgx-mcp-bulk-plan-create-and-list-test ()
  (orgx-mcp-test--with-file f "* TODO a\n* TODO b\n* DONE c\n"
    (let ((reviewed nil)
          (org-agenda-files (list f)))
      (cl-letf (((symbol-function 'hitl-plan-review)
                 (lambda (plan &rest _)
                   (push plan reviewed)
                   (current-buffer))))
        ;; Reject `each' log_notes over MCP (hitl reports failures as (:error MSG)).
        (should (string-match-p
                 "each"
                 (plist-get
                  (orgx-mcp-test--call
                   "bulk_plan_create"
                   (list :files (vector f)
                         :ops (vector '(:op "todo-state" :args (:state "DONE")))
                         :log_notes "each"))
                  :error)))
        (should (null (orgx-bulk-list-plans)))
        ;; Create plan with explicit files scope.
        (let ((s (orgx-mcp-test--call
                  "bulk_plan_create"
                  (list :files (vector f)
                        :ops (vector '(:op "todo-state" :args (:state "CANCELED")))
                        :log_notes "one"
                        :message "Canceled over MCP"))))
          (should (equal (plist-get s :status) "draft"))
          (should (equal (plist-get s :log_notes) "one"))
          (should (equal (plist-get s :note) "Canceled over MCP"))
          (should (= (length (plist-get s :steps)) 2))
          (should (= (length reviewed) 1))
          (let ((listed (orgx-mcp-test--call "bulk_plan_list" '(:status "draft"))))
            (should (= (length (plist-get listed :plans)) 1))))))))

(ert-deftest orgx-mcp-bulk-plan-create-show-false-test ()
  ;; mcpkit parses JSON false as nil; explicit false must suppress review.
  (orgx-mcp-test--with-file f "* TODO a\n"
    (let ((reviewed nil)
          (org-agenda-files (list f)))
      (cl-letf (((symbol-function 'hitl-plan-review)
                 (lambda (plan &rest _)
                   (push plan reviewed)
                   (current-buffer))))
        (dolist (show '(nil :json-false))
          (orgx-mcp-test--call
           "bulk_plan_create"
           (list :files (vector f)
                 :ops (vector '(:op "todo-state" :args (:state "DONE")))
                 :show show)))
        (should-not reviewed)
        (orgx-mcp-test--call
         "bulk_plan_create"
         (list :files (vector f)
               :ops (vector '(:op "todo-state" :args (:state "DONE")))))
        (should (= 1 (length reviewed)))))))

(ert-deftest orgx-mcp-bulk-status-discard-and-execute-test ()
  (orgx-mcp-test--with-file f "* TODO a\n* TODO b\n* TODO c\n"
    (let* ((created (orgx-mcp-test--call
                     "bulk_plan_create"
                     (list :files (vector f)
                           :ops (vector '(:op "todo-state" :args (:state "DONE")))
                           :show :json-false)))
           (plan-id (plist-get created :plan_id))
           (status-res (orgx-mcp-test--call "bulk_plan_status" (list :plan_id plan-id))))
      (should (equal (plist-get status-res :status) "draft"))
      ;; Gate execute behind `orgx-mcp-agent-may-apply'.
      (let ((orgx-mcp-agent-may-apply nil))
        (let ((r (orgx-mcp-test--call "bulk_plan_execute" (list :plan_id plan-id))))
          (should (equal (plist-get r :status) "awaiting_user_confirmation"))
          (should (equal (plist-get r :plan_id) plan-id))))
      ;; Allow agent apply and exclude step 2.
      (let ((orgx-mcp-agent-may-apply t))
        (let ((r (orgx-mcp-test--call "bulk_plan_execute"
                                      (list :plan_id plan-id :exclude [2]))))
          (should (equal (plist-get r :status) "complete"))
          (with-current-buffer (find-file-noselect f)
            (should (equal (org-map-entries #'org-get-todo-state)
                           '("DONE" "TODO" "DONE"))))))
      ;; Discard a second plan.
      (let* ((created2 (orgx-mcp-test--call
                        "bulk_plan_create"
                        (list :files (vector f)
                              :ops (vector '(:op "todo-state" :args (:state "CANCELED"))))))
             (pid2 (plist-get created2 :plan_id))
             (disc (orgx-mcp-test--call "bulk_plan_discard" (list :plan_id pid2))))
        (should (equal (plist-get disc :status) "discarded"))))))

(ert-deftest orgx-mcp-bulk-plan-create-one-requires-message-test ()
  ;; `one' without a note would make execution prompt inside the handler.
  (orgx-mcp-test--with-file f "* TODO a\n"
    (should (string-match-p
             "note"
             (plist-get
              (orgx-mcp-test--call
               "bulk_plan_create"
               (list :files (vector f)
                     :ops (vector '(:op "todo-state" :args (:state "DONE")))
                     :log_notes "one"
                     :show :json-false))
              :error)))
    (should (null (orgx-bulk-list-plans)))))

(ert-deftest orgx-mcp-bulk-tools-delegate-to-hitl-scoped-to-org-agenda-test ()
  (orgx-mcp-test--with-file f "* TODO a\n* DONE b\n"
    (let* ((created (orgx-mcp-test--call
                     "bulk_plan_create"
                     (list :files (vector f) :from_states ["TODO" "DONE"]
                           :ops (vector '(:op "todo-state" :args (:state "DONE")))
                           :show :json-false)))
           (id (plist-get created :plan_id))
           (other (hitl-plan-create :domain 'file-target :save nil
                                    :targets (list (list :file f :line 1))
                                    :ops '(todo-state))))
      (should (hitl-plan-p other))
      ;; Created through `plan_create' as an `org-agenda' plan stored in
      ;; `orgx-bulk-directory'; the already-DONE heading is skipped.
      (should (equal (plist-get created :domain) "org-agenda"))
      (should (file-exists-p (hitl-plan-file id orgx-bulk-directory)))
      (should (equal (mapcar (lambda (s) (plist-get s :status))
                             (plist-get created :steps))
                     '("pending" "skipped")))
      ;; `bulk_plan_list' shows only `org-agenda' plans, even after a restart.
      (clrhash hitl-plan--store)
      (should (equal (mapcar (lambda (p) (plist-get p :plan_id))
                             (plist-get (orgx-mcp-test--call "bulk_plan_list" nil) :plans))
                     (list id)))
      ;; Unknown plans are reported in hitl's (:error MSG) shape.
      (should (plist-get (orgx-mcp-test--call "bulk_plan_status" '(:plan_id "nope")) :error))
      (should (equal (plist-get (orgx-mcp-test--call "bulk_ops" nil) :domain) "org-agenda")))))

;;; Review follow-ups

(defun orgx-mcp-test--agenda-buffers ()
  "Return the live agenda buffers."
  (seq-filter (lambda (b) (string-match-p "\\`\\( \\)?\\*Org Agenda" (buffer-name b))) (buffer-list)))

(ert-deftest orgx-mcp-bulk-plan-list-reports-errors-test ()
  "`bulk_plan_list' returns hitl's result, including its (:error MSG)."
  (orgx-mcp-test--with-file f "* TODO a\n"
    (should (string-match-p
             "not allowed"
             (plist-get (orgx-mcp-test--call "bulk_plan_list" '(:directory "/definitely/not/a/store"))
                        :error)))
    (should (equal [] (plist-get (orgx-mcp-test--call "bulk_plan_list" nil) :plans)))))

(ert-deftest orgx-mcp-bulk-plan-create-leaves-no-agenda-buffers-test ()
  "Building targets from a scope does not leave sticky agenda buffers behind."
  (orgx-mcp-test--with-file f "* TODO a\n* TODO b\n"
    (let ((before (orgx-mcp-test--agenda-buffers)))
      (let ((res (orgx-mcp-test--call
                  "bulk_plan_create"
                  (list :files (vector f)
                        :ops (vector '(:op "todo-state" :args (:state "DONE")))
                        :show :json-false))))
        (should-not (plist-get res :error))
        (should (= 2 (length (plist-get res :steps)))))
      (should (equal before (orgx-mcp-test--agenda-buffers)))
      ;; The plan still executes: it rebuilds its own batch.
      (let ((hitl-plan-agent-may-apply t)
            (id (plist-get (car (append (plist-get (orgx-mcp-test--call "bulk_plan_list" nil)
                                                   :plans)
                                        nil))
                           :plan_id)))
        (should (equal "complete"
                       (plist-get (orgx-mcp-test--call "bulk_plan_execute" (list :plan_id id))
                                  :status)))
        (with-current-buffer (find-file-noselect f)
          (should (equal '("DONE" "DONE") (org-map-entries #'org-get-todo-state))))))))

(ert-deftest orgx-mcp-bulk-plan-create-null-args-test ()
  (orgx-mcp-test--with-file f "* TODO a\n"
    (let ((res (orgx-mcp-test--call
                "bulk_plan_create"
                (list :files (vector f) :scope :null :match :null :from_states :null
                      :buffer_name :null :log_notes :null :message :null :description :null
                      :ops (vector '(:op "todo-state" :args (:state "DONE")))
                      :show :json-false))))
      (should-not (plist-get res :error))
      (should (equal "draft" (plist-get res :status))))))

(ert-deftest orgx-mcp-bulk-plan-execute-through-function-api-test ()
  "With `hitl-plan-agent-may-apply' the function API executes and excludes."
  (orgx-mcp-test--with-file f "* TODO a\n* TODO b\n"
    (let* ((hitl-plan-agent-may-apply t)
           (res (hitl-plan-mcp-create
                 :domain "org-agenda" :show :json-false
                 :scope (orgx-mcp--build-scope (list :files (vector f)))
                 :ops (vector '(:op "todo-state" :args (:state "DONE")))))
           (id (plist-get res :plan_id)))
      (should-not (plist-get res :error))
      (let ((done (hitl-plan-mcp-execute :domain "org-agenda" :plan_id id :exclude [2])))
        (should (equal "complete" (plist-get done :status)))
        (should (= 1 (plist-get (plist-get done :counts) :skipped))))
      (with-current-buffer (find-file-noselect f)
        (should (equal '("DONE" "TODO") (org-map-entries #'org-get-todo-state))))
      (should (equal "excluded over MCP"
                     (hitl-plan-step-message (nth 1 (hitl-plan-steps (hitl-plan-get id)))))))))

;;; Entry editing tools

(defconst orgx-mcp-test--entry-org
  (concat "* TODO First\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\n"
          ":LOGBOOK:\n- State \"TODO\" from \"\" [2024-01-01 Mon 10:00]\n:END:\n"
          "Body text.\n"
          "** Child\nchild body\n"
          "* TODO Second\n:PROPERTIES:\n:CUSTOM_ID: two\n:END:\n")
  "Fixture for the entry editing tool tests.")

(defun orgx-mcp-test--text (file)
  "Return the saved contents of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest orgx-mcp-heading-set-property-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (let ((res (orgx-mcp-test--call
                "org_heading_set_property"
                (list :file f :match_property "CUSTOM_ID" :match_value "two"
                      :property "PR_STATE" :value "open"))))
      (should (equal (plist-get res :heading) "Second"))
      (should (equal (plist-get res :status) "updated"))
      (should (string-match-p "^:PR_STATE: +open$" (orgx-mcp-test--text f))))))

(ert-deftest orgx-mcp-heading-set-todo-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (orgx-mcp-test--call "org_heading_set_todo"
                         (list :file f :match_property "CUSTOM_ID" :match_value "one"
                               :state "DONE"))
    (let ((text (orgx-mcp-test--text f)))
      (should (string-match-p "^\\* DONE First" text))
      (should (string-match-p "^\\* TODO Second" text)))
    (should (string-match-p
             "Unknown TODO state"
             (plist-get (orgx-mcp-test--call
                         "org_heading_set_todo"
                         (list :file f :match_property "CUSTOM_ID" :match_value "one"
                               :state "BOGUS"))
                        :error)))))

(ert-deftest orgx-mcp-heading-log-note-test ()
  "Native log notes stay inside LOGBOOK without changing body or state."
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
                            (seq-do
                             (lambda (value)
                               (orgx-mcp-test--call
                                "org_heading_log_note"
                                (list :file file :match_property "CUSTOM_ID" :match_value "one"
                                      :note value)))
                             '("Design: use native Org logging." "Verified.\n* Untrusted heading"))
                            (with-current-buffer (find-file-noselect file)
                              (goto-char (orgx-entry-find-by-property "CUSTOM_ID" "one"))
                              (should (equal "TODO" (org-get-todo-state)))
                              (let ((drawers (org-element-map (org-element-parse-buffer) 'drawer
                                               (lambda (drawer)
                                                 (when (equal "LOGBOOK" (org-element-property :drawer-name drawer))
                                                   drawer)))))
                                (should (= 1 (length drawers)))
                                (let ((text (buffer-substring-no-properties
                                             (org-element-property :contents-begin (car drawers))
                                             (org-element-property :contents-end (car drawers)))))
                                  (should (string-match-p "Design: use native Org logging" text))
                                  (should (string-match-p "Verified" text))
                                  (should (string-match-p "State" text))))
                              (should (= 3 (length (org-map-entries #'point))))
                              (should (string-match-p "Body text" (buffer-string)))))
  (orgx-mcp-test--with-file file "* TODO No drawer\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\n"
                            (orgx-mcp-test--call
                             "org_heading_log_note"
                             (list :file file :match_property "CUSTOM_ID" :match_value "one"
                                   :note "Started."))
                            (should (string-match-p ":LOGBOOK:" (orgx-mcp-test--text file)))))

(ert-deftest orgx-mcp-log-note-drawer-overrides-test ()
  "Execution notes stay in LOGBOOK even with inherited drawer overrides."
  (seq-do
   (lambda (drawer)
     (orgx-mcp-test--with-file
         file (concat "* Parent\n:PROPERTIES:\n:LOG_INTO_DRAWER: " drawer
                      "\n:END:\n** TODO Child\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\nBody.\n")
       (orgx-mcp-test--call
        "org_heading_log_note"
        (list :file file :match_property "CUSTOM_ID" :match_value "one"
              :note "Progress."))
       (with-current-buffer (find-file-noselect file)
         (let ((drawers (org-element-map (org-element-parse-buffer) 'drawer
                         (lambda (element)
                           (org-element-property :drawer-name element)))))
           (should (equal drawers '("LOGBOOK")))))))
   '("nil" "CUSTOM")))

(ert-deftest orgx-mcp-log-note-rejects-drawer-end-test ()
  "Note text cannot prematurely close the native drawer."
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (let ((before (orgx-mcp-test--text file))
          (result (orgx-mcp-test--call
                   "org_heading_log_note"
                   (list :file file :match_property "CUSTOM_ID" :match_value "one"
                         :note "Verified.\n  :end:  \noutside"))))
      (should (plist-get result :error))
      (should (equal before (orgx-mcp-test--text file))))))

(ert-deftest orgx-mcp-heading-append-note-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (orgx-mcp-test--call "org_heading_append_note"
                         (list :file f :match_property "CUSTOM_ID" :match_value "one"
                               :note "hello note"))
    (let ((text (orgx-mcp-test--text f)))
      ;; After drawers and existing body, before the child; LOGBOOK intact.
      (should (string-match-p
               (concat ":LOGBOOK:\n- State \"TODO\" from \"\" \\[2024-01-01 Mon 10:00\\]\n:END:\n"
                       "Body text\\.\n- \\[[0-9-]+ [A-Za-z]+ [0-9:]+\\] hello note\n\\*\\* Child")
               text)))))

(ert-deftest orgx-mcp-heading-append-note-section-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (dolist (n '("n1" "n2"))
      (orgx-mcp-test--call "org_heading_append_note"
                           (list :file f :match_property "CUSTOM_ID" :match_value "two"
                                 :note n :target_section "Notes")))
    (let ((text (orgx-mcp-test--text f)))
      (should (string-match-p ":CUSTOM_ID: two\n:END:\n\\*\\* Notes\n- \\[[^]]+\\] n1\n- \\[[^]]+\\] n2\n\\'" text))
      (should (= 1 (with-temp-buffer (insert text) (goto-char (point-min))
                                      (how-many "^\\*\\* Notes$")))))))

(ert-deftest orgx-mcp-heading-no-match-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (should (string-match-p
             "No heading"
             (plist-get (orgx-mcp-test--call
                         "org_heading_set_todo"
                         (list :file f :match_property "CUSTOM_ID"
                               :match_value "nope" :state "DONE"))
                        :error)))
    (should (string-match-p
             "No heading"
             (plist-get (orgx-mcp-test--call
                         "org_heading_get"
                         (list :file f :match_property "CUSTOM_ID"
                               :match_value "nope"))
                        :error)))
    (should (plist-get (orgx-mcp-test--call
                        "org_heading_set_todo"
                        (list :file f :match_property "CUSTOM_ID"))
                       :error))
    (should (plist-get (orgx-mcp-test--call
                        "org_heading_get"
                        (list :file f :match_property "CUSTOM_ID"))
                       :error))))

(ert-deftest orgx-mcp-heading-get-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (let ((res (orgx-mcp-test--call
                "org_heading_get"
                (list :file f :match_property "CUSTOM_ID" :match_value "one"))))
      (should-not (plist-get res :error))
      (should (equal (plist-get res :file) f))
      (should (equal "First" (plist-get res :heading)))
      (should (equal "TODO" (plist-get res :todo)))
      (should (equal "Body text." (plist-get res :body)))
      (should (equal "one" (gethash "CUSTOM_ID" (plist-get res :properties))))
      (let ((children (plist-get res :children)))
        (should (vectorp children))
        (should (= 1 (length children)))
        (should (equal "Child" (plist-get (aref children 0) :heading)))
        (should (equal "child body" (plist-get (aref children 0) :body)))))))

(ert-deftest orgx-mcp-heading-get-reject-unlisted-file-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (let ((other (make-temp-file "orgx-mcp-other-" nil ".org" orgx-mcp-test--entry-org)))
      (unwind-protect
          (orgx-mcp-test--no-prompts
            (let ((res (orgx-mcp-test--call
                        "org_heading_get"
                        (list :file other :match_property "CUSTOM_ID" :match_value "one"))))
              (should (string-match-p "File not allowed" (plist-get res :error)))))
        (delete-file other)))))

;;; Prompt suppression and allowlist

(defmacro orgx-mcp-test--no-prompts (&rest body)
  "Run BODY with every interactive prompt primitive signalling an error."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "y-or-n-p prompted")))
             ((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "yes-or-no-p prompted")))
             ((symbol-function 'read-string) (lambda (&rest _) (error "read-string prompted")))
             ((symbol-function 'read-from-minibuffer) (lambda (&rest _) (error "minibuffer prompted")))
             ((symbol-function 'completing-read) (lambda (&rest _) (error "completing-read prompted")))
             ((symbol-function 'read-char-choice) (lambda (&rest _) (error "read-char-choice prompted")))
             ((symbol-function 'ask-user-about-supersession-threat)
              (lambda (&rest _) (error "supersession prompted")))
             ((symbol-function 'ask-user-about-lock)
              (lambda (&rest _) (error "lock prompted"))))
     ,@body))

(defconst orgx-mcp-test--edit-calls
  '(("org_heading_set_property" (:property "P" :value "v"))
    ("org_heading_set_todo" (:state "DONE"))
    ("org_heading_append_note" (:note "prompt-free")))
  "Tool name and extra args for every entry editing tool.")

(defun orgx-mcp-test--edit-call (f tool extra &optional value)
  (orgx-mcp-test--call tool (append (list :file f :match_property "CUSTOM_ID"
                                          :match_value (or value "one"))
                                    extra)))

(ert-deftest orgx-mcp-heading-tools-modified-buffer-no-prompt-test ()
  "Unsaved user edits cause a conflict without saving or prompting."
  (dolist (call orgx-mcp-test--edit-calls)
    (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
      (with-current-buffer (find-buffer-visiting f)
        (goto-char (point-max))
        (insert "* Unsaved\n")
        (should (buffer-modified-p)))
      (orgx-mcp-test--no-prompts
        (let ((res (orgx-mcp-test--edit-call f (car call) (cadr call))))
          (should (equal "conflict" (plist-get res :code)))))
      (should (buffer-modified-p (find-buffer-visiting f)))
      (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text f))))))

(ert-deftest orgx-mcp-heading-tools-superseded-file-no-prompt-test ()
  "A file changed on disk behind a visited buffer never prompts."
  (dolist (call orgx-mcp-test--edit-calls)
    (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
      (let ((buf (find-buffer-visiting f)))
        (with-temp-file f (insert orgx-mcp-test--entry-org "* Disk\n"))
        (set-file-times f (time-add (current-time) 5))
        (should-not (verify-visited-file-modtime buf))
        (orgx-mcp-test--no-prompts
          (should (equal "conflict"
                         (plist-get (orgx-mcp-test--edit-call f (car call) (cadr call))
                                    :code))))))))

(ert-deftest orgx-mcp-heading-tools-ignore-file-local-variables-test ()
  "File-local `eval' forms are neither run nor prompted for."
  (dolist (call orgx-mcp-test--edit-calls)
    (let ((orgx-mcp-test--evaluated nil))
      (defvar orgx-mcp-test--evaluated)
      (orgx-mcp-test--with-file
          f (concat orgx-mcp-test--entry-org
                    "# Local Variables:\n# eval: (setq orgx-mcp-test--evaluated t)\n# End:\n")
        (kill-buffer (find-buffer-visiting f))
        (orgx-mcp-test--no-prompts
          (should-not (plist-get (orgx-mcp-test--edit-call f (car call) (cadr call)) :error)))
        (should-not orgx-mcp-test--evaluated)))))

(ert-deftest orgx-mcp-heading-tools-reject-unlisted-file-test ()
  "A file off the allowlist is rejected untouched by every editing tool."
  (dolist (call orgx-mcp-test--edit-calls)
    (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
      (let ((other (make-temp-file "orgx-mcp-other-" nil ".org" orgx-mcp-test--entry-org)))
        (unwind-protect
            (orgx-mcp-test--no-prompts
              (let ((res (orgx-mcp-test--edit-call other (car call) (cadr call))))
                (should (string-match-p "File not allowed" (plist-get res :error)))
                (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text other)))
                (should-not (find-buffer-visiting other))))
          (when-let* ((b (find-buffer-visiting other))) (kill-buffer b))
          (delete-file other))))))

(ert-deftest orgx-mcp-heading-tools-reject-non-org-and-missing-file-test ()
  (dolist (call orgx-mcp-test--edit-calls)
    (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
      (let ((txt (make-temp-file "orgx-mcp-" nil ".txt" "* TODO x\n")))
        (unwind-protect
            (let ((orgx-bulk-mcp-allowed-files (list txt (concat f ".missing"))))
              (dolist (file (list txt (concat f ".missing")))
                (should (string-match-p "File not allowed"
                                        (plist-get (orgx-mcp-test--edit-call file (car call) (cadr call))
                                                   :error)))))
          (delete-file txt))))))

;; Injection hardening.

(defun orgx-mcp-test--set-prop (f prop val)
  (orgx-mcp-test--call
   "org_heading_set_property"
   (list :file f :match_property "CUSTOM_ID" :match_value "two"
         :property prop :value val)))

(ert-deftest orgx-mcp-set-property-by-line-test ()
  (orgx-mcp-test--with-file file "* TODO Bare heading\nbody\n"
    (let ((res (orgx-mcp-test--call
                "org_heading_set_property"
                (list :file file :line 1 :property "ID" :value "bare-heading-id"))))
      (should (equal "updated" (plist-get res :status)))
      (should (equal '(:line 1) (plist-get res :identity)))
      (should (string-match-p "^:ID: +bare-heading-id$" (orgx-mcp-test--text file))))
    (should (equal "missing-target"
                   (plist-get (orgx-mcp-test--call
                               "org_heading_set_property"
                               (list :file file :line 2 :property "P" :value "v"))
                              :code)))
    (should (plist-get (orgx-mcp-test--call
                        "org_heading_set_property"
                        (list :file file :line 1 :match_property "ID"
                              :match_value "bare-heading-id" :property "P" :value "v"))
                       :error))
    (should (plist-get (orgx-mcp-test--call
                        "org_heading_set_property"
                        (list :file file :property "P" :value "v"))
                       :error))))

(ert-deftest orgx-mcp-set-property-rejects-newline-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (should (plist-get (orgx-mcp-test--set-prop f "P" "a\n:END:\n* Evil") :error))
    (should (plist-get (orgx-mcp-test--set-prop f "P" "a\rb") :error))
    (should (plist-get (orgx-mcp-test--set-prop f "bad name" "v") :error))
    (should-not (string-match-p "Evil" (orgx-mcp-test--text f)))))

(ert-deftest orgx-mcp-set-property-rejects-special-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (dolist (p '("TODO" "todo" "ITEM" "ALLTAGS" "TAGS" "PRIORITY" "CLOSED"
                 "SCHEDULED" "DEADLINE" "TIMESTAMP" "FILE" "BLOCKED" "CLOCKSUM"))
      (should (plist-get (orgx-mcp-test--set-prop f p "x") :error)))
    (should (equal (orgx-mcp-test--text f) orgx-mcp-test--entry-org))))

(ert-deftest orgx-mcp-append-note-injection-test ()
  (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
    (dolist (n '("x\n* Injected" "y\n:END:\n#+TITLE: z" "w\r* CR"))
      (orgx-mcp-test--call "org_heading_append_note"
                           (list :file f :match_property "CUSTOM_ID" :match_value "two"
                                 :note n)))
    (let ((text (orgx-mcp-test--text f)))
      (should-not (string-match-p "^\\* \\(Injected\\|CR\\)" text))
      (should-not (string-match-p "^:END:\n.*:END:" (substring text (string-match "Second" text))))
      (should-not (string-match-p "^#\\+" text))
      (with-temp-buffer
        (insert text) (org-mode)
        (should (= 2 (length (org-map-entries #'point "LEVEL=1"))))))))

;;; org_fill_file

(defconst orgx-mcp-test--long
  "foo bar baz qux quux corge grault garply waldo fred plugh xyzzy thud foo bar baz qux quux corge grault garply"
  "A paragraph longer than the default 72 column fill width.")

(defun orgx-mcp-test--read (file)
  "Return the contents of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defmacro orgx-mcp-test--with-fill-file (var content &rest body)
  "Bind VAR to a temp org file holding CONTENT and run BODY, then clean up."
  (declare (indent 2))
  `(let* ((,var (make-temp-file "orgx-fill-" nil ".org" ,content))
          (orgx-bulk-mcp-allowed-files (list ,var)))
     (unwind-protect
         (progn ,@body)
       (when-let* ((buf (find-buffer-visiting ,var)))
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf))
       (delete-file ,var))))

(ert-deftest orgx-mcp-fill-file-fills-and-saves-test ()
  (orgx-mcp-test--with-fill-file f (concat "* Heading " orgx-mcp-test--long "\n"
                                           orgx-mcp-test--long "\n"
                                           "#+begin_src sh\n" orgx-mcp-test--long "\n#+end_src\n")
    (let ((res (orgx-mcp-test--call "org_fill_file" (list :file f))))
      (should (equal (plist-get res :file) f))
      (should (eq (plist-get res :changed) t)))
    (let ((out (orgx-mcp-test--read f)))
      (should (string-prefix-p (concat "* Heading " orgx-mcp-test--long "\n") out))
      (should (string-match-p (concat "^" orgx-mcp-test--long "\n#\\+end_src") out))
      (should (<= (length (nth 1 (split-string out "\n"))) 72)))))

(ert-deftest orgx-mcp-fill-file-column-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (orgx-mcp-test--call "org_fill_file" (list :file f :column 30))
    (should (seq-every-p (lambda (l) (<= (length l) 30))
                         (split-string (orgx-mcp-test--read f) "\n")))))

(ert-deftest orgx-mcp-fill-file-default-column-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (orgx-mcp-test--call "org_fill_file" (list :file f))
    (should (seq-every-p (lambda (l) (<= (length l) 72))
                         (split-string (orgx-mcp-test--read f) "\n")))))

(ert-deftest orgx-mcp-fill-file-dry-run-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (let ((res (orgx-mcp-test--call "org_fill_file" (list :file f :dry_run t))))
      (should (eq (plist-get res :changed) t)))
    (should (equal (orgx-mcp-test--read f) (concat orgx-mcp-test--long "\n")))))

(ert-deftest orgx-mcp-fill-file-unchanged-test ()
  (orgx-mcp-test--with-fill-file f "* Heading\nshort text\n"
    (let ((res (orgx-mcp-test--call "org_fill_file" (list :file f))))
      (should (eq (plist-get res :changed) :json-false)))
    (should (equal (orgx-mcp-test--read f) "* Heading\nshort text\n"))))

(ert-deftest orgx-mcp-fill-file-idempotent-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (orgx-mcp-test--call "org_fill_file" (list :file f))
    (let ((res (orgx-mcp-test--call "org_fill_file" (list :file f))))
      (should (eq (plist-get res :changed) :json-false)))))

(ert-deftest orgx-mcp-fill-file-missing-file-test ()
  (let ((missing (expand-file-name "orgx-fill-does-not-exist.org" temporary-file-directory)))
    (should (plist-get (orgx-mcp-test--call "org_fill_file" (list :file missing)) :error))))

(ert-deftest orgx-mcp-fill-file-rejects-unlisted-file-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (let ((orgx-bulk-mcp-allowed-files nil))
      (should (string-match-p
               "File not allowed"
               (plist-get (orgx-mcp-test--call "org_fill_file" (list :file f)) :error))))))

(ert-deftest orgx-mcp-fill-file-refuses-modified-buffer-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (with-current-buffer (find-file-noselect f)
      (insert "unsaved ")
      (should (buffer-modified-p)))
    (should (plist-get (orgx-mcp-test--call "org_fill_file" (list :file f)) :error))
    (should (equal (orgx-mcp-test--read f) (concat orgx-mcp-test--long "\n")))))

(ert-deftest orgx-mcp-fill-file-reverts-visiting-buffer-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (let ((buf (find-file-noselect f)))
      (orgx-mcp-test--call "org_fill_file" (list :file f :column 30))
      (with-current-buffer buf
        (should-not (buffer-modified-p))
        (should (equal (buffer-string) (orgx-mcp-test--read f)))
        (should (seq-every-p (lambda (l) (<= (length l) 30))
                             (split-string (buffer-string) "\n")))))))

(ert-deftest orgx-mcp-fill-file-honors-registered-policy-test ()
  (orgx-mcp-test--with-fill-file f (concat "keep " orgx-mcp-test--long "\n\n" orgx-mcp-test--long "\n")
    (let ((orgx-fill-suppress-functions (list (lambda () (looking-at-p "keep")))))
      (orgx-mcp-test--call "org_fill_file" (list :file f :column 30)))
    (let ((out (orgx-mcp-test--read f)))
      (should (string-prefix-p (concat "keep " orgx-mcp-test--long "\n\n") out))
      (should-not (string-match-p (concat "^" orgx-mcp-test--long "$") out)))))

(ert-deftest orgx-mcp-heading-duplicate-target-test ()
  (orgx-mcp-test--with-file file
      "* TODO A\n:PROPERTIES:\n:CUSTOM_ID: same\n:END:\n* TODO B\n:PROPERTIES:\n:CUSTOM_ID: same\n:END:\n"
    (let ((before (orgx-mcp-test--text file)))
      (dolist (tool '("org_heading_get" "org_heading_set_todo"))
        (let ((result (orgx-mcp-test--call
                       tool (list :file file :match_property "CUSTOM_ID"
                                  :match_value "same" :state "DONE"))))
          (should (equal "duplicate-target" (plist-get result :code)))))
      (should (equal before (orgx-mcp-test--text file))))))

(ert-deftest orgx-mcp-heading-outcomes-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (let* ((args (list :file file :match_property "CUSTOM_ID"
                       :match_value "one" :state "DONE"))
           (result (orgx-mcp-test--call "org_heading_set_todo" args)))
      (should (equal "TODO" (plist-get result :before_state)))
      (should (equal "DONE" (plist-get result :after_state)))
      (should (eq t (plist-get result :changed)))
      (should (eq :json-false (plist-get result :blocked)))
      (should (eq :json-false
                  (plist-get (orgx-mcp-test--call "org_heading_set_todo" args)
                             :changed))))))

(ert-deftest orgx-mcp-heading-blocked-outcome-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (let* ((org-blocker-hook (list (lambda (_) nil)))
           (result (orgx-mcp-test--call
                    "org_heading_set_todo"
                    (list :file file :match_property "CUSTOM_ID"
                          :match_value "one" :state "DONE"))))
      (should (eq t (plist-get result :blocked)))
      (should (equal "TODO" (plist-get result :after_state)))
      (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text file))))))

(ert-deftest orgx-mcp-statistics-scoped-test ()
  (orgx-mcp-test--with-file file
      "* [0/1] Parent\n** TODO Child\n:PROPERTIES:\n:CUSTOM_ID: child\n:END:\n* [0/9] Unrelated\n- [X] Keep\n"
    (orgx-mcp-test--edit-call file "org_heading_set_todo" '(:state "DONE") "child")
    (should (string-prefix-p "* [1/1] Parent" (orgx-mcp-test--text file)))
    (should (string-match-p (regexp-quote "* [0/9] Unrelated")
                            (orgx-mcp-test--text file)))))

(ert-deftest orgx-mcp-statistics-nested-checkbox-test ()
  (orgx-mcp-test--with-file file
      "* [/] Boxes\n:PROPERTIES:\n:CUSTOM_ID: boxes\n:END:\n- [X] Outer [/]\n  - [X] Inner\n- [ ] Open\n"
    (orgx-mcp-test--edit-call file "org_heading_refresh_statistics" nil "boxes")
    (should (string-match-p (regexp-quote "* [1/2] Boxes")
                            (orgx-mcp-test--text file)))
    (should (string-match-p (regexp-quote "Outer [1/1]")
                            (orgx-mcp-test--text file)))
    (should (eq :json-false
                (plist-get (orgx-mcp-test--edit-call
                            file "org_heading_refresh_statistics" nil "boxes")
                           :changed)))))

(ert-deftest orgx-mcp-heading-custom-logged-workflow-test ()
  (let ((org-todo-keywords '((sequence "QUESTION" "|" "ANSWERED(a@)"))))
    (orgx-mcp-test--with-file file
        "* QUESTION Query\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\n"
      (with-current-buffer (find-file-noselect file)
        (let ((org-todo-keywords '((sequence "QUESTION" "|" "ANSWERED(a@)"))))
          (org-set-regexps-and-options)))
      (let ((result (orgx-mcp-test--edit-call
                     file "org_heading_set_todo"
                     '(:state "ANSWERED" :log_note "Resolved with evidence."))))
        (should-not (plist-get result :error))
        (should (equal "ANSWERED" (plist-get result :after_state)))
        (should (string-match-p "Resolved with evidence" (orgx-mcp-test--text file)))
        (should (string-match-p ":LOGBOOK:" (orgx-mcp-test--text file)))))))

(ert-deftest orgx-entry-update-rolls-back-errors-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (should-error
     (orgx-entry-update-in-file
      file "CUSTOM_ID" "one"
      (lambda (position)
        (goto-char position)
        (org-entry-put nil "TEST" "value")
        (error "Abort"))))
    (with-current-buffer (find-file-noselect file)
      (should (equal orgx-mcp-test--entry-org (buffer-string))))
    (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text file)))))

(defun orgx-mcp-test--rule-headings (file rule)
  "Return the lines of FILE flagged by lint RULE."
  (seq-keep (lambda (finding)
              (and (equal (plist-get finding :rule) rule)
                   (plist-get finding :evidence)))
            (append (plist-get (orgx-lint-file file) :findings) nil)))

(ert-deftest orgx-mcp-lint-heading-width-limit-test ()
  (let ((wide (concat "* " (make-string 73 ?x)))
        (narrow (concat "* " (make-string 72 ?y))))
    (orgx-mcp-test--with-file file (concat wide "\n" narrow "\n")
      (should (equal (list wide)
                     (orgx-mcp-test--rule-headings file "heading-width")))
      (let ((orgx-lint-heading-max-width 80))
        (should-not (orgx-mcp-test--rule-headings file "heading-width"))))))

(ert-deftest orgx-mcp-lint-manual-heading-enumeration-test ()
  (let ((bad '("* 1. Foo" "* 2) Foo" "* (3) Foo" "* (a) Foo" "* A. Baz"
               "* I. Foo" "* II. Foo" "* 1.2. Foo" "* Step 1: Foo"
               "* Phase 2: Bar" "* Part I: Foo" "* Section 3. Foo"
               "* TODO [#A] [/] 1. Foo" "* [1/2] 4. Foo"))
        (good '("* 2026 Roadmap" "* 2026. A year" "* v2.0 Notes"
                "* v2.1 Release" "* RFC 9110" "* PR-123 follow up"
                "* 3 ways to fail" "* Step one" "* Part of the design"
                "* orgx.el changes" "* (WIP) draft")))
    (orgx-mcp-test--with-file file
        (concat (string-join (append bad good) "\n") "\n")
      (should (equal bad (orgx-mcp-test--rule-headings
                          file "manual-heading-enumeration"))))))

(ert-deftest orgx-mcp-link-source-plan-by-line-mints-id-test ()
  (orgx-mcp-test--with-file file "* TODO Source\nbody\n"
    (let* ((org-id-track-globally nil)
           (res (orgx-mcp-test--call
                 "org_link_source_plan"
                 (list :file file :line 1 :plan_id "20260101T000000"
                       :plan_title "A [plan]"))))
      (should (equal "updated" (plist-get res :status)))
      (should (plist-get res :id))
      (let ((text (orgx-mcp-test--text file)))
        (should (string-match-p "^:ID: +[^ \n]+$" text))
        (should (string-match-p
                 (regexp-quote "[[denote:20260101T000000][A (plan)]]") text))))))

(ert-deftest orgx-mcp-link-source-plan-by-property-without-id-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (let ((res (orgx-mcp-test--call
                "org_link_source_plan"
                (list :file file :match_property "CUSTOM_ID" :match_value "two"
                      :plan_id "20260101T000000" :plan_title "Plan"
                      :ensure_id nil))))
      (should (equal "updated" (plist-get res :status)))
      (should-not (plist-get res :id))
      (let ((text (orgx-mcp-test--text file)))
        (should (string-match-p "^:PLAN: " text))
        (should-not (string-match-p "^:ID:" text))))))

(ert-deftest orgx-mcp-link-source-plan-rejects-non-heading-test ()
  (orgx-mcp-test--with-file file "* TODO Source\nbody\n"
    (dolist (line '(2 9 0))
      (let ((res (orgx-mcp-test--call
                  "org_link_source_plan"
                  (list :file file :line line :plan_id "20260101T000000"
                        :plan_title "Plan"))))
        (should (equal "missing-target" (plist-get res :code)))))
    (should (equal "* TODO Source\nbody\n" (orgx-mcp-test--text file)))))

(ert-deftest orgx-mcp-lint-read-only-test ()
  (orgx-mcp-test--with-file file
      (concat "#+TODO: TODO | DONE\n"
              "* Title [/]\n:PROPERTIES:\n:ID: duplicate\n:CUSTOM_ID: here\n:END:\n"
              "[[#missing]] [[#here]] [[*Absent]] [[id:elsewhere]]\n"
              "* " (make-string 82 ?x) "\n:PROPERTIES:\n:ID: duplicate\n:END:\n"
              "#+begin_src org\n#+TODO: FAKE | DONE\n[[#fake]]\n#+end_src\n"
              "#+begin_example\n[[#fake-again]]\n#+end_example\n")
    (let* ((buffer (find-file-noselect file))
           (before (with-current-buffer buffer (buffer-string)))
           (result (orgx-mcp-test--call "org_lint_file" (list :file file)))
           (findings (append (plist-get result :findings) nil))
           (rules (mapcar (lambda (finding) (plist-get finding :rule)) findings)))
      (should-not (plist-get result :error))
      (dolist (rule '("duplicate-id" "heading-width" "statistics-cookie-placement"
                      "file-todo-declaration" "missing-local-target" "unverified-target"))
        (should (member rule rules)))
      (should (= 8 (length findings)))
      (should (equal before (with-current-buffer buffer (buffer-string))))
      (should (equal before (orgx-mcp-test--text file)))
      (should-not (buffer-modified-p buffer))
      (should (equal result (orgx-mcp-test--call "org_lint_file" (list :file file))))
      (let ((bounded (orgx-mcp-test--call "org_lint_file" (list :file file :limit 2))))
        (should (= 2 (length (plist-get bounded :findings))))
        (should (eq t (plist-get bounded :truncated)))))))

(ert-deftest orgx-mcp-lint-unsaved-checkbox-cookie-test ()
  (orgx-mcp-test--with-file file "* [/] Good\n- [X] Item [/]\n  - [X] Child\n"
    (with-current-buffer (find-file-noselect file)
      (goto-char (point-max))
      (insert "[[#missing-unsaved]]\n"))
    (let ((result (orgx-mcp-test--call "org_lint_file" (list :file file))))
      (should (= 1 (plist-get result :total)))
      (should (buffer-modified-p (find-file-noselect file)))
      (should-not (string-match-p "missing-unsaved" (orgx-mcp-test--text file))))))

(ert-deftest orgx-mcp-scoped-edit-preview-and-apply-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (let* ((args (list :file file :match_property "CUSTOM_ID" :match_value "one"
                       :expected_body "Body text." :body "Revised body."
                       :expected_heading "First" :heading "Revised"))
           (preview (orgx-mcp-test--call "org_heading_edit" args)))
      (should-not (plist-get preview :error))
      (should (eq t (plist-get preview :preview)))
      (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text file)))
      (should-not (buffer-modified-p (find-file-noselect file)))
      (let ((result (orgx-mcp-test--call "org_heading_edit" (append args '(:preview nil)))))
        (should-not (plist-get result :error))
        (should (equal "Revised" (plist-get result :after_heading)))
        (should (equal "Revised body." (plist-get result :after_body))))
      (let ((entry (orgx-entry-read-in-file file "CUSTOM_ID" "one")))
        (should (equal "TODO" (plist-get entry :todo)))
        (should (equal "Child" (plist-get (car (plist-get entry :children)) :heading)))
        (should (string-match-p "State.*TODO" (orgx-mcp-test--text file))))
      (should (equal "conflict"
                     (plist-get (orgx-mcp-test--call
                                 "org_heading_edit" (append args '(:preview nil))) :code))))))

(ert-deftest orgx-mcp-scoped-edit-rejects-structure-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (dolist (body '("* Injected\n" ":PROPERTIES:\n:ID: fake\n:END:\n"
                    ":LOGBOOK:\n- fake history\n:END:\n"))
      (should (plist-get (orgx-mcp-test--edit-call
                          file "org_heading_edit"
                          (list :expected_body "Body text." :body body :preview nil))
                         :error)))
    (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text file)))))

(ert-deftest orgx-mcp-scoped-edit-unsaved-and-save-hook-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (with-current-buffer (find-file-noselect file)
      (goto-char (point-max))
      (insert "User text\n"))
    (let ((args '(:expected_body "Body text." :body "Changed")))
      (should-not (plist-get (orgx-mcp-test--edit-call file "org_heading_edit" args) :error))
      (should (equal "conflict"
                     (plist-get (orgx-mcp-test--edit-call
                                 file "org_heading_edit" (append args '(:preview nil))) :code))))
    (should (buffer-modified-p (find-file-noselect file))))
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (let ((saved nil))
      (with-current-buffer (find-file-noselect file)
        (add-hook 'before-save-hook (lambda () (setq saved t)) nil t))
      (orgx-mcp-test--edit-call file "org_heading_edit"
                              '(:expected_body "Body text." :body "Changed" :preview nil))
      (should saved))))

(ert-deftest orgx-mcp-heading-hook-rejection-and-save-readback-test ()
  (dolist (hook '(org-after-todo-state-change-hook before-save-hook))
    (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
      (with-current-buffer (find-file-noselect file)
        (add-hook hook
                  (lambda ()
                    (goto-char (point-min))
                    (org-entry-put nil "REJECTED" "yes")
                    (let ((org-after-todo-state-change-hook nil)) (org-todo "TODO")))
                  nil t))
      (let ((result (orgx-mcp-test--edit-call file "org_heading_set_todo" '(:state "DONE"))))
        (should (equal "TODO" (plist-get result :after_state)))
        (should (eq t (plist-get result :blocked)))
        (should (equal "blocked" (plist-get result :status)))))))

(ert-deftest orgx-mcp-heading-after-save-error-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (with-current-buffer (find-file-noselect file)
      (add-hook 'after-save-hook (lambda () (error "Post-save failed")) nil t))
    (let ((result (orgx-mcp-test--edit-call file "org_heading_set_todo" '(:state "DONE"))))
      (should (equal "save-failed" (plist-get result :code)))
      (should (eq t (plist-get result :partial_failure)))
      (should (equal "DONE" (plist-get result :after_state)))
      (should (equal (orgx-mcp-test--text file)
                     (with-current-buffer (find-file-noselect file) (buffer-string)))))))

(ert-deftest orgx-entry-logged-transition-rejects-unsafe-note-test ()
  (let ((org-todo-keywords '((sequence "QUESTION" "|" "ANSWERED(a@)"))))
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "* QUESTION Query\n")
      (goto-char (point-min))
      (let ((before (buffer-string)))
        (should-error (orgx-entry-set-todo "ANSWERED"))
        (should (equal before (buffer-string)))
        (should-error (orgx-entry-set-todo "ANSWERED" nil "unsafe\n:END:\ntext"))
        (should (equal before (buffer-string)))))))

(defmacro orgx-mcp-test--question-file (file &rest body)
  "Run BODY with FILE in a configured logged question workflow."
  (declare (indent 1))
  `(orgx-mcp-test--with-file ,file orgx-mcp-test--entry-org
     (with-current-buffer (find-file-noselect ,file)
       (let ((org-todo-keywords '((sequence "TODO" "QUESTION" "|" "DONE" "ANSWERED(a@)"))))
         (org-set-regexps-and-options)))
     ,@body))

(ert-deftest orgx-mcp-question-create-resolve-retry-test ()
  (orgx-mcp-test--question-file file
    (let ((create '(:question_id "query" :question "Which option?" :context "Evidence.")))
      (let ((result (orgx-mcp-test--edit-call file "org_question_create" create)))
        (should-not (plist-get result :error))
        (should (eq t (plist-get result :created))))
      (should (eq :json-false
                  (plist-get (orgx-mcp-test--edit-call file "org_question_create" create) :created))))
    (let* ((args '(:response "Choose the first option because it preserves history."
                   :log_note "Selected first option; see Response."
                   :expected_response ""))
           (result (orgx-mcp-test--edit-call file "org_question_resolve" args "query")))
      (should-not (plist-get result :error))
      (should (equal "ANSWERED" (plist-get result :after_state)))
      (let ((before (orgx-mcp-test--text file)))
        (orgx-mcp-test--edit-call file "org_question_resolve" args "query")
        (should (equal before (orgx-mcp-test--text file))))
      (let* ((entry (orgx-entry-read-in-file file "CUSTOM_ID" "query"))
             (children (plist-get entry :children)))
        (should (equal '("Context" "Response") (mapcar (lambda (child) (plist-get child :heading)) children)))
        (should (equal "Evidence." (plist-get (car children) :body)))
        (should (equal (plist-get args :response) (plist-get (cadr children) :body)))))))

(ert-deftest orgx-mcp-question-resolution-blocked-and-invalid-test ()
  (orgx-mcp-test--question-file file
    (orgx-mcp-test--edit-call file "org_question_create"
                            '(:question_id "query" :question "Which?"))
    (let ((before (orgx-mcp-test--text file)))
      (should (plist-get (orgx-mcp-test--edit-call
                          file "org_question_resolve"
                          '(:response " " :log_note "resolved" :expected_response "") "query") :error))
      (should (equal before (orgx-mcp-test--text file))))
    (let* ((org-blocker-hook (list (lambda (_) nil)))
           (result (orgx-mcp-test--edit-call
                    file "org_question_resolve"
                    '(:response "Answer survives rejection." :log_note "Resolution attempted."
                      :expected_response "") "query")))
      (should-not (plist-get result :error))
      (should (eq t (plist-get result :blocked)))
      (should (equal "QUESTION" (plist-get result :after_state)))
      (should (eq t (plist-get result :partial_failure)))
      (should (string-match-p "Answer survives rejection" (orgx-mcp-test--text file))))))

(ert-deftest orgx-mcp-lint-native-fuzzy-search-test ()
  (orgx-mcp-test--with-file file
      "* Heading\n<<anchor>>\nPlain words to find.\n[[*anchor]] [[anchor]] [[plain words to find.]] [[*heading]]\n"
    (let* ((result (orgx-mcp-test--call "org_lint_file" (list :file file)))
           (findings (plist-get result :findings)))
      (should-not (plist-get result :error))
      (should (= 1 (length findings)))
      (should (equal "*anchor" (plist-get (aref findings 0) :evidence))))))

(ert-deftest orgx-mcp-heading-repeater-outcome-test ()
  (orgx-mcp-test--with-file file
      "* TODO Repeat\nSCHEDULED: <2026-11-29 Sun +1d>\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\n"
    (let ((result (orgx-mcp-test--edit-call file "org_heading_set_todo" '(:state "DONE"))))
      (should-not (plist-get result :error))
      (should (equal "TODO" (plist-get result :after_state)))
      (should (eq t (plist-get result :repeated)))
      (should (eq :json-false (plist-get result :blocked))))))

(ert-deftest orgx-mcp-lint-fuzzy-link-cannot-resolve-itself-test ()
  (orgx-mcp-test--with-file file "* Heading\n[[missing-anchor]]\n"
    (let ((result (orgx-mcp-test--call "org_lint_file" (list :file file))))
      (should (= 1 (plist-get result :total))))))

(ert-deftest orgx-mcp-edit-title-metadata-preservation-test ()
  (orgx-mcp-test--with-file file "* Plain\n:PROPERTIES:\n:CUSTOM_ID: one\n:END:\nBody\n"
    (dolist (heading '("DONE Complete" "[#A] Priority" "Title :tag:"))
      (should (plist-get (orgx-mcp-test--edit-call
                          file "org_heading_edit"
                          (list :expected_heading "Plain" :heading heading :preview nil)) :error)))
    (should (string-prefix-p "* Plain\n" (orgx-mcp-test--text file)))))

(ert-deftest orgx-mcp-edit-preview-widens-custom-workflow-test ()
  (orgx-mcp-test--question-file file
    (orgx-mcp-test--edit-call file "org_question_create"
                            '(:question_id "query" :question "Which?" :context "Evidence.\n"))
    (should (eq :json-false
                (plist-get (orgx-mcp-test--edit-call
                            file "org_question_create"
                            '(:question_id "query" :question "Which?" :context "Evidence.\n")) :created)))
    (with-current-buffer (find-file-noselect file)
      (save-restriction
        (goto-char (orgx-entry-find-by-property "CUSTOM_ID" "two"))
        (org-narrow-to-subtree)
        (let ((result (orgx-mcp-test--edit-call
                       file "org_heading_edit"
                       '(:expected_heading "Which?" :heading "Choose?" :preview t) "query")))
          (should-not (plist-get result :error))
          (should (equal "Choose?" (plist-get result :after_heading))))))))

(ert-deftest orgx-mcp-question-save-hook-response-readback-test ()
  (orgx-mcp-test--question-file file
    (orgx-mcp-test--edit-call file "org_question_create"
                            '(:question_id "query" :question "Which?"))
    (with-current-buffer (find-file-noselect file)
      (add-hook 'before-save-hook
                (lambda ()
                  (goto-char (orgx-entry-find-by-property "CUSTOM_ID" "query"))
                  (goto-char (orgx--entry-find-child "Response"))
                  (let ((bounds (orgx--entry-body-region)))
                    (delete-region (car bounds) (cdr bounds)))) nil t))
    (let ((result (orgx-mcp-test--edit-call
                   file "org_question_resolve"
                   '(:response "Substantive answer." :expected_response "" :log_note "Resolved.") "query")))
      (should (eq t (plist-get result :partial_failure)))
      (should (equal "" (plist-get result :response))))))

(ert-deftest orgx-mcp-save-hook-prompt-reports-partial-failure-test ()
  (orgx-mcp-test--with-file file orgx-mcp-test--entry-org
    (with-current-buffer (find-file-noselect file)
      (add-hook 'before-save-hook (lambda () (y-or-n-p "Confirm?")) nil t))
    (let ((result (orgx-mcp-test--edit-call file "org_heading_set_todo" '(:state "DONE"))))
      (should (equal "save-failed" (plist-get result :code)))
      (should (eq t (plist-get result :partial_failure)))
      (should (eq :json-false (plist-get result :saved)))
      (should (equal orgx-mcp-test--entry-org (orgx-mcp-test--text file))))))

(ert-deftest orgx-mcp-fill-custom-ids-test ()
  (orgx-mcp-test--with-file f "* TODO Alpha\n* Plain Beta\n* TODO Alpha\n"
    (let ((dry (orgx-mcp-test--call "org_fill_custom_ids"
                                    (list :file f :only_todo t :prefix "task-" :dry_run t))))
      (should (eq :json-false (plist-get dry :changed)))
      (should (eq t (plist-get dry :dry_run)))
      (should (= 2 (length (plist-get dry :assigned))))
      (should (equal (orgx-mcp-test--text f) "* TODO Alpha\n* Plain Beta\n* TODO Alpha\n")))
    (let ((res (orgx-mcp-test--call "org_fill_custom_ids"
                                    (list :file f :only_todo t :prefix "task-"))))
      (should (eq t (plist-get res :changed)))
      (should (= 2 (length (plist-get res :assigned))))
      (let ((second (orgx-mcp-test--call "org_fill_custom_ids"
                                         (list :file f :only_todo t :prefix "task-"))))
        (should (eq :json-false (plist-get second :changed)))
        (should (= 0 (length (plist-get second :assigned))))))))

(ert-deftest orgx-mcp-set-heading-ids-test ()
  (orgx-mcp-test--with-file f "* TODO Alpha\n* TODO Beta\n"
    (let ((res (orgx-mcp-test--call
                "org_set_heading_ids"
                (list :file f
                      :entries (vector '(:heading "Alpha" :id "alpha-task"))))))
      (should (eq t (plist-get res :changed)))
      (should (equal "ID" (plist-get res :property)))
      (let ((item (aref (plist-get res :results) 0)))
        (should (equal "alpha-task" (plist-get item :id)))
        (should (equal "set" (plist-get item :status))))
      (should (string-match-p ":ID:.*alpha-task" (orgx-mcp-test--text f)))
      (should-not (string-match-p "Beta\n:PROPERTIES:" (orgx-mcp-test--text f))))
    (let ((err (orgx-mcp-test--call
                "org_set_heading_ids"
                (list :file f
                      :entries (vector '(:heading "Missing" :id "missing-id"))))))
      (should (plist-get err :error)))))

(ert-deftest orgx-mcp-fill-custom-ids-refuses-modified-buffer-test ()
  (orgx-mcp-test--with-file f "* TODO Alpha\n"
    (with-current-buffer (find-file-noselect f)
      (insert "unsaved\n"))
    (should (plist-get (orgx-mcp-test--call "org_fill_custom_ids" (list :file f)) :error))))

(ert-deftest orgx-mcp-diff-block-status-and-create-test ()
  (let* ((dir (make-temp-file "orgx-mcp-diff-" t))
         (target (expand-file-name "target.org" dir))
         (note (expand-file-name "note.org" dir))
         (orgx-bulk-mcp-allowed-files (list target note))
         (org-todo-keywords '((sequence "TODO" "|" "DONE"))))
    (unwind-protect
        (progn
          (write-region "line1\nold text\nline3\n" nil target)
          (write-region "* TODO Fix target\n:PROPERTIES:\n:CUSTOM_ID: fix-1\n:END:\n" nil note)
          ;; Create block via MCP
          (let ((created (orgx-mcp-test--call
                          "org_diff_block_create"
                          (list :file note
                                :match_value "fix-1"
                                :target_file target
                                :old_text "old text"
                                :new_text "new text"))))
            (should (eq t (plist-get created :inserted)))
            ;; target_file was NOT modified
            (should (equal (orgx-mcp-test--read target) "line1\nold text\nline3\n")))
          ;; Status matches Babel dry run and leaves no visiting buffer for target
          (let ((before-bufs (buffer-list))
                (status (orgx-mcp-test--call
                         "org_diff_block_status"
                         (list :file note :match_value "fix-1"))))
            (should-not (find-buffer-visiting target))
            (should (equal (buffer-list) before-bufs))
            (let* ((blk (aref (plist-get status :blocks) 0))
                   (row (aref (plist-get blk :results) 0)))
              (should (eq t (plist-get blk :clean)))
              (should (equal "pending" (plist-get row :status)))))
          ;; Created block executes cleanly via Babel
          (with-current-buffer (find-file-noselect note)
            (let ((org-mode-hook nil)
                  (org-confirm-babel-evaluate nil)
                  (orgx-diff-allow-unattended t))
              (org-mode)
              (goto-char (point-min))
              (re-search-forward "^#\\+begin_src")
              (org-babel-execute-src-block)
              (should (equal (orgx-mcp-test--read target)
                             "line1\nnew text\nline3\n")))))
      (dolist (f (list target note))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest orgx-mcp-diff-plan-create-and-status-test ()
  (let* ((dir (make-temp-file "orgx-mcp-dplan-" t))
         (orgx-diff-plan-directory (expand-file-name "plans" dir))
         (hitl-plan--store (make-hash-table :test #'equal))
         (hitl-plan-agent-may-apply nil)
         (target (expand-file-name "target.org" dir))
         (note (expand-file-name "note.org" dir))
         (orgx-bulk-mcp-allowed-files (list target note))
         (org-todo-keywords '((sequence "TODO" "|" "DONE"))))
    (unwind-protect
        (progn
          (write-region "alpha\n" nil target)
          (write-region
           (concat "* TODO Change alpha\n:PROPERTIES:\n:CUSTOM_ID: s1\n:END:\n"
                   "#+begin_src diff-apply :file target.org\n"
                   "--- a/target.org\n+++ b/target.org\n"
                   "@@ -1,1 +1,1 @@\n-alpha\n+ALPHA\n#+end_src\n")
           nil note)
          (let* ((res (orgx-mcp-test--call
                       "orgx_diff_plan_create"
                       (list :file note :show :json-false)))
                 (pid (plist-get res :plan_id))
                 (plan (hitl-plan-get pid orgx-diff-plan-directory 'orgx-diff))
                 (st (orgx-mcp-test--call
                      "orgx_diff_plan_status"
                      (list :plan_id pid))))
            (should plan)
            (should (hitl-plan-origin-mcp-p plan))
            (should-not (hitl-plan-approved-p plan))
            (should (equal pid (plist-get st :plan_id)))
            (should (= 1 (plist-get (plist-get st :counts) :pending)))))
      (dolist (f (list target note))
        (when-let* ((b (find-buffer-visiting f)))
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest orgx-mcp-execution-mode-metadata-test ()
  "Verify `:async t' and `:blocking t' metadata on migrated orgx tools."
  (let ((tools (mcpkit-service-tools orgx-mcp-service)))
    (dolist (name '("org_lint_file" "bulk_plan_create"))
      (let ((tool (map-elt tools name)))
        (should tool)
        (should (eq (mcpkit-tool-async tool) t))
        (should-not (mcpkit-tool-blocking tool))
        (should (eq (mcpkit-tool-execution-mode tool) 'async))))
    (dolist (name '("bulk_plan_execute" "org_diff_block_status"))
      (let ((tool (map-elt tools name)))
        (should tool)
        (should (eq (mcpkit-tool-blocking tool) t))
        (should-not (mcpkit-tool-async tool))
        (should (eq (mcpkit-tool-execution-mode tool) 'blocking))))))

(ert-deftest orgx-mcp-lint-async-vs-unsaved-fallback-test ()
  "`org_lint_file' uses async batch for saved files and sync for unsaved buffers."
  (orgx-mcp-test--with-file file "* Heading\n[[#missing]]\n"
    (let ((batch-calls 0)
          (orig (symbol-function 'orgx-mcp--run-batch-elisp-async)))
      (cl-letf (((symbol-function 'orgx-mcp--run-batch-elisp-async)
                 (lambda (code cb &optional input)
                   (cl-incf batch-calls)
                   (funcall orig code cb input))))
        ;; Saved buffer goes through async batch subprocess.
        (let ((res (orgx-mcp-test--call "org_lint_file" (list :file file))))
          (should-not (plist-get res :error))
          (should (= batch-calls 1))
          (should (= 1 (plist-get res :total))))
        ;; Modified live buffer falls back to synchronous in-session lint.
        (with-current-buffer (find-file-noselect file)
          (goto-char (point-max))
          (insert "[[#missing-2]]\n"))
        (let ((res2 (orgx-mcp-test--call "org_lint_file" (list :file file))))
          (should-not (plist-get res2 :error))
          (should (= batch-calls 1))
          (should (= 2 (plist-get res2 :total))))))))

(ert-deftest orgx-mcp-bulk-plan-create-denote-async-test ()
  "`bulk_plan_create' computes targets asynchronously for scope=\"denote\"."
  (let* ((dir (make-temp-file "orgx-mcp-denote-" t))
         (note (expand-file-name "20261201T120000--sample__plan.org" dir))
         (orgx-bulk-directory (make-temp-file "orgx-mcp-bulk-denote-" t))
         (denote-directory dir)
         (orgx-bulk-mcp-allowed-files (list dir))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (hitl-plan--store (make-hash-table :test #'equal))
         (orgx-bulk-log-notes 'ignore)
         (batch-calls 0)
         (orig (symbol-function 'orgx-mcp--run-batch-elisp-async)))
    (unwind-protect
        (progn
          (write-region "* TODO First task\n* DONE Second task\n" nil note)
          (cl-letf (((symbol-function 'orgx-mcp--run-batch-elisp-async)
                     (lambda (code cb &optional input)
                       (cl-incf batch-calls)
                       (funcall orig code cb input)))
                    ((symbol-function 'denote-directories)
                     (lambda () (list dir)))
                    ((symbol-function 'display-buffer) #'ignore))
            (let* ((res (orgx-mcp-test--call
                         "bulk_plan_create"
                         (list :scope "denote"
                               :ops (vector '(:op "todo-state" :args (:state "DONE")))
                               :show :json-false)))
                   (plan (hitl-plan-get (plist-get res :plan_id))))
              (should-not (plist-get res :error))
              (should (= batch-calls 1))
              (should plan)
              (should (hitl-plan-origin-mcp-p plan))
              (should (= 1 (plist-get (plist-get res :counts) :total))))))
      (delete-directory dir t)
      (delete-directory orgx-bulk-directory t))))

(ert-deftest orgx-mcp-bulk-plan-create-denote-snapshots-unsaved-tasks-test ()
  (let* ((dir (make-temp-file "orgx-mcp-denote-" t))
         (note (expand-file-name "20261201T120000--sample__plan.org" dir))
         (orgx-bulk-directory (make-temp-file "orgx-mcp-bulk-denote-" t))
         (denote-directory dir)
         (orgx-bulk-mcp-allowed-files (list dir))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (hitl-plan--store (make-hash-table :test #'equal))
         (orig (symbol-function 'orgx-mcp--run-batch-elisp-async))
         buffer)
    (unwind-protect
        (progn
          (write-region "* TODO Saved task\n" nil note)
          (setq buffer (find-file-noselect note))
          (with-current-buffer buffer
            (erase-buffer)
            (insert "* DONE Saved task\n* TODO Unsaved task\n"))
          (cl-letf (((symbol-function 'orgx-mcp--run-batch-elisp-async)
                     (lambda (code callback &optional input)
                       ;; This edit occurs after the main session captured the input.
                       (with-current-buffer buffer
                         (goto-char (point-max))
                         (insert "* TODO Later edit\n"))
                       (funcall orig code callback input)))
                    ((symbol-function 'denote-directories)
                     (lambda () (list dir)))
                    ((symbol-function 'display-buffer) #'ignore))
            (let* ((res (orgx-mcp-test--call
                         "bulk_plan_create"
                         (list :scope "denote"
                               :ops (vector '(:op "todo-state" :args (:state "DONE")))
                               :show :json-false)))
                   (plan (hitl-plan-get (plist-get res :plan_id))))
              (should-not (plist-get res :error))
              (should plan)
              (should (equal (mapcar (lambda (step)
                                       (plist-get (hitl-plan-step-target step) :heading))
                                     (hitl-plan-steps plan))
                             '("Unsaved task")))))
          (should (buffer-modified-p buffer))
          (with-temp-buffer
            (insert-file-contents note)
            (should (equal (buffer-string) "* TODO Saved task\n"))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory dir t)
      (delete-directory orgx-bulk-directory t))))

(ert-deftest orgx-diff-resolve-denote-id-checks-all-roots-test ()
  (let* ((first (make-temp-file "orgx-diff-denote-first-" t))
         (second (make-temp-file "orgx-diff-denote-second-" t))
         (id "20261201T120000")
         (note (expand-file-name (concat id "--first.org") first))
         (duplicate (expand-file-name (concat id "--excluded.org") second))
         (denote-directory first))
    (unwind-protect
        (progn
          (write-region "note\n" nil note)
          (write-region "duplicate\n" nil duplicate)
          (cl-progv '(denote-get-path-by-id-function denote-mcp--cache)
              (list (lambda (_id) note)
                    (cons 'fresh (list (list :id id :path note))))
            (cl-letf (((symbol-function 'denote-directories)
                       (lambda () (list first second)))
                      ((symbol-function 'denote-mcp--dir-key)
                       (lambda (_root) 'fresh))
                      ((symbol-function 'denote-mcp--note-id)
                       (lambda (item) (plist-get item :id)))
                      ((symbol-function 'denote-mcp--note-path)
                       (lambda (item) (plist-get item :path))))
              (should-error (orgx-diff--resolve-denote-id id) :type 'user-error)
              (cl-progv '(denote-mcp--cache) '(nil)
                (should-error (orgx-diff--resolve-denote-id id) :type 'user-error))
              (delete-file note)
              (should (equal (orgx-diff--resolve-denote-id id)
                             (file-truename duplicate))))))
      (delete-directory first t)
      (delete-directory second t))))

(ert-deftest orgx-mcp-characterize-batch-elisp-roundtrips-test ()
  "Characterize real batch execution, nil, Unicode, errors, and cleanup."
  (let* ((tmp (make-temp-file "orgx-batch-char-" t))
         (temporary-file-directory tmp)
         (run (lambda (form &optional input)
                (let (res done-p)
                  (orgx-mcp--run-batch-elisp-async
                   form (lambda (err val) (setq res (list err val) done-p t))
                   input)
                  (let ((deadline (+ (float-time) 10)))
                    (while (and (not done-p) (< (float-time) deadline))
                      (accept-process-output nil 0.02)))
                  (unless done-p (ert-fail "batch worker timed out"))
                  res))))
    (unwind-protect
        (progn
          (let ((ok (funcall run '(list (emacs-pid) (plist-get input :text) nil)
                             '(:text "naïve λ"))))
            (should-not (car ok))
            (should (/= (nth 0 (cadr ok)) (emacs-pid)))
            (should (equal (nth 1 (cadr ok)) "naïve λ"))
            (should-not (nth 2 (cadr ok))))
          (should (equal (funcall run 'nil) '(nil nil)))
          (let ((child-err (funcall run '(error "orgx child boom"))))
            (should (equal (car child-err) "orgx child boom"))
            (should-not (cadr child-err)))
          (let ((exit-err (funcall run '(kill-emacs 2))))
            (should (string-match-p "code 2" (car exit-err)))
            (should-not (cadr exit-err)))
          (should-not (directory-files tmp nil "\\`orgx-mcp-")))
      (delete-directory tmp t))))

(ert-deftest orgx-mcp-characterize-bulk-plan-create-config-and-errors-test ()
  "Characterize custom TODO states, empty/multi roots, and worker errors."
  (let* ((root1 (make-temp-file "orgx-char-r1-" t))
         (root2 (make-temp-file "orgx-char-r2-" t))
         (empty (make-temp-file "orgx-char-empty-" t))
         (orgx-bulk-directory (make-temp-file "orgx-char-bulk-" t))
         (orgx-bulk-mcp-allowed-files (list root1 root2 empty))
         (org-todo-keywords '((sequence "BACKLOG" "ACTIVE" "|" "SHIPPED")))
         (hitl-plan--store (make-hash-table :test #'equal))
         (orgx-bulk-log-notes 'ignore))
    (unwind-protect
        (progn
          (write-region "* BACKLOG One\n* SHIPPED Two\n" nil
                        (expand-file-name "20261201T120000--one.org" root1))
          (write-region "* ACTIVE Three\n" nil
                        (expand-file-name "20261201T120001--three.org" root2))
          (cl-letf (((symbol-function 'display-buffer) #'ignore))
            ;; Empty denote root yields zero targets without error.
            (cl-letf (((symbol-function 'denote-directories) (lambda () (list empty))))
              (let ((res (orgx-mcp-test--call
                          "bulk_plan_create"
                          (list :scope "denote"
                                :ops (vector '(:op "todo-state" :args (:state "SHIPPED")))
                                :show :json-false))))
                (should-not (plist-get res :error))
                (should (= 0 (plist-get (plist-get res :counts) :total)))))
            ;; Multiple roots + custom TODO states transfer to real batch worker.
            (cl-letf (((symbol-function 'denote-directories) (lambda () (list root1 root2))))
              (let* ((res (orgx-mcp-test--call
                           "bulk_plan_create"
                           (list :scope "denote"
                                 :ops (vector '(:op "todo-state" :args (:state "SHIPPED")))
                                 :show :json-false)))
                     (plan (hitl-plan-get (plist-get res :plan_id)))
                     (headings (sort (seq-map (lambda (s)
                                                (plist-get (hitl-plan-step-target s) :heading))
                                              (hitl-plan-steps plan))
                                     #'string<)))
                (should-not (plist-get res :error))
                (should (equal headings '("One" "Three")))))
            ;; Worker error propagates as (:error MSG).
            (cl-letf (((symbol-function 'denote-directories) (lambda () (list root1)))
                      ((symbol-function 'orgx-mcp--run-batch-elisp-async)
                       (lambda (_code cb &optional _input)
                         (funcall cb "worker failed" nil))))
              (let ((res (orgx-mcp-test--call
                          "bulk_plan_create"
                          (list :scope "denote"
                                :ops (vector '(:op "todo-state" :args (:state "SHIPPED")))
                                :show :json-false))))
                (should (equal (plist-get res :error) "worker failed"))))
            ;; Sync and async reject invalid ops identically.
            (let ((bad-args (list :scope "files" :files [] :ops [] :show :json-false)))
              (should (stringp (plist-get (orgx-mcp--create bad-args) :error)))
              (should (stringp (plist-get (orgx-mcp-test--call "bulk_plan_create" bad-args)
                                          :error))))))
      (delete-directory root1 t)
      (delete-directory root2 t)
      (delete-directory empty t)
      (delete-directory orgx-bulk-directory t))))

;; Cancellation and sync/async parity.

(ert-deftest orgx-mcp-batch-elisp-cancel-test ()
  "Cancelling the MCP task kills the child and suppresses the callback."
  (let* ((cancel nil)
         (called nil)
         (tmp (make-temp-file "orgx-batch-cancel-" t))
         (temporary-file-directory tmp))
    (unwind-protect
        (cl-letf (((symbol-function 'mcpkit-on-cancel)
                   (lambda (fn) (setq cancel fn))))
          (let* ((job (orgx-mcp--run-batch-elisp-async
                       '(sleep-for 30) (lambda (&rest _) (setq called t))))
                 (proc (sprite-worker-job-process job)))
            (should (sprite-worker-job-live-p job))
            (should (functionp cancel))
            (funcall cancel)
            (accept-process-output nil 0.1)
            (should-not (process-live-p proc))
            (should-not called)
            (should-not (sprite-worker-job-live-p job))
            (should-not (directory-files tmp nil "\\`orgx-mcp-"))))
      (delete-directory tmp t))))

(ert-deftest orgx-mcp-bulk-plan-sync-async-parity-test ()
  "Sync and async creation reject bad requests identically and agree on plans."
  (let* ((dir (make-temp-file "orgx-parity-" t))
         (file (expand-file-name "a.org" dir))
         (orgx-bulk-directory (make-temp-file "orgx-parity-bulk-" t))
         (orgx-bulk-mcp-allowed-files (list dir))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (hitl-plan--store (make-hash-table :test #'equal))
         (orgx-bulk-log-notes 'ignore)
         (ops (vector '(:op "todo-state" :args (:state "DONE"))))
         (run-async
          (lambda (args)
            (let (res)
              (orgx-mcp--create-async args (lambda (_e v) (setq res v)))
              (let ((deadline (+ (float-time) 15)))
                (while (and (not res) (< (float-time) deadline))
                  (accept-process-output nil 0.02)))
              res))))
    (unwind-protect
        (progn
          (write-region "* TODO One\n* TODO Two\n" nil file)
          (dolist (bad (list (list :scope "files" :files (vector file)
                                   :ops (vector))
                             (list :scope "bogus" :ops ops)
                             (list :scope "files" :files (vector file)
                                   :ops ops :log_notes "one")))
            (let ((sync (orgx-mcp--create bad))
                  (async (funcall run-async bad)))
              (should (plist-get sync :error))
              (should (equal (plist-get sync :error)
                             (plist-get async :error)))))
          (cl-letf (((symbol-function 'display-buffer) #'ignore))
            (let* ((args (list :scope "files" :files (vector file)
                               :ops ops :show :json-false))
                   (sync (orgx-mcp--create args))
                   (async (let ((orgx-mcp-async-scan-threshold 1))
                            (funcall run-async args))))
              (should-not (plist-get sync :error))
              (should-not (plist-get async :error))
              (should (equal (plist-get sync :counts)
                             (plist-get async :counts)))
              (should (= 2 (plist-get (plist-get async :counts) :total))))))
      (delete-directory dir t)
      (delete-directory orgx-bulk-directory t))))

;;; orgx-mcp-test.el ends here
