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

(defun orgx-mcp-test--call (tool args)
  "Invoke registered TOOL's handler with ARGS and return its result.
Signal an error carrying the handler's error message on failure."
  (let ((tool-obj (map-elt (mcpkit-service-tools orgx-mcp-service) tool))
        (outcome nil))
    (funcall (mcpkit-tool-handler tool-obj) args
             (lambda (err res) (setq outcome (cons err res))))
    (when (car outcome)
      (error "%s" (car outcome)))
    (cdr outcome)))

(defmacro orgx-mcp-test--with-file (var content &rest body)
  "Bind VAR to a temp org file holding CONTENT and run BODY."
  (declare (indent 2))
  `(let* ((orgx-bulk-directory (make-temp-file "orgx-mcp-bulk-dir-" t))
          (,var (make-temp-file "orgx-mcp-" nil ".org" ,content))
          (org-todo-keywords '((sequence "TODO" "|" "DONE" "CANCELED")))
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
          (should (string-match-p "^\\*+ TODO bare\n:PROPERTIES:\n:CREATED:.*\n:END:\n"
                                  (with-temp-buffer (insert-file-contents f) (buffer-string)))))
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
                         "org_heading_set_todo" "org_heading_append_note"
                         "org_fill_file"))))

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
      (cl-letf (((symbol-function 'orgx-bulk-review) (lambda (plan &rest _) (push plan reviewed))))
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
      (cl-letf (((symbol-function 'orgx-bulk-review) (lambda (plan &rest _) (push plan reviewed))))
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
  "A visited buffer with unsaved edits is saved without any prompt."
  (dolist (call orgx-mcp-test--edit-calls)
    (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
      (with-current-buffer (find-buffer-visiting f)
        (goto-char (point-max))
        (insert "* Unsaved\n")
        (should (buffer-modified-p)))
      (orgx-mcp-test--no-prompts
        (let ((res (orgx-mcp-test--edit-call f (car call) (cadr call))))
          (should-not (plist-get res :error))
          (should (equal "updated" (plist-get res :status)))))
      (should-not (buffer-modified-p (find-buffer-visiting f)))
      (should (string-match-p "^\\* Unsaved" (orgx-mcp-test--text f))))))

(ert-deftest orgx-mcp-heading-tools-superseded-file-no-prompt-test ()
  "A file changed on disk behind a visited buffer never prompts."
  (dolist (call orgx-mcp-test--edit-calls)
    (orgx-mcp-test--with-file f orgx-mcp-test--entry-org
      (let ((buf (find-buffer-visiting f)))
        (with-temp-file f (insert orgx-mcp-test--entry-org "* Disk\n"))
        (set-file-times f (time-add (current-time) 5))
        (should-not (verify-visited-file-modtime buf))
        (orgx-mcp-test--no-prompts
          (should (equal "updated"
                         (plist-get (orgx-mcp-test--edit-call f (car call) (cadr call))
                                    :status))))))))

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
  `(let ((,var (make-temp-file "orgx-fill-" nil ".org" ,content)))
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
      (should (eq (plist-get res :changed) :false)))
    (should (equal (orgx-mcp-test--read f) "* Heading\nshort text\n"))))

(ert-deftest orgx-mcp-fill-file-idempotent-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (orgx-mcp-test--call "org_fill_file" (list :file f))
    (let ((res (orgx-mcp-test--call "org_fill_file" (list :file f))))
      (should (eq (plist-get res :changed) :false)))))

(ert-deftest orgx-mcp-fill-file-missing-file-test ()
  (let ((missing (expand-file-name "orgx-fill-does-not-exist.org" temporary-file-directory)))
    (should-error (orgx-mcp-test--call "org_fill_file" (list :file missing)))))

(ert-deftest orgx-mcp-fill-file-refuses-modified-buffer-test ()
  (orgx-mcp-test--with-fill-file f (concat orgx-mcp-test--long "\n")
    (with-current-buffer (find-file-noselect f)
      (insert "unsaved ")
      (should (buffer-modified-p)))
    (should-error (orgx-mcp-test--call "org_fill_file" (list :file f)))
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

;;; orgx-mcp-test.el ends here
