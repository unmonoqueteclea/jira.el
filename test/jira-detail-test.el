;;; jira-detail-test.el --- Tests for jira-detail  -*- lexical-binding: t -*-

;;; Commentary:
;; Run with:
;;   emacs -Q --batch -f package-initialize -L . -l test/jira-detail-test.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'jira-detail)

(defun jira-detail-test--field-on-line (text)
  "Return the field at point on the line containing TEXT in a detail buffer."
  (with-temp-buffer
    (magit-section-mode)
    (let ((inhibit-read-only t))
      (insert (jira-detail--header "Status") "IN PROGRESS\n")
      (insert (jira-detail--header "Time") "1h (remaining: 1h)\n")
      (insert (jira-detail--header "Summary") "Fix the thing\n")
      (insert (jira-detail--header "Parent") "\n")
      (insert (jira-detail--header "Priority") "Medium\n")
      (insert "Priority is high, said a comment\n")
      (insert (jira-fmt-set-face "Labels" 'italic) " in an italic comment\n"))
    (goto-char (point-min))
    (search-forward text)
    (jira-detail--field-at-point)))

(ert-deftest jira-detail-test-field-at-point ()
  (should (equal (jira-detail-test--field-on-line "Fix the thing") "Summary"))
  (should (equal (jira-detail-test--field-on-line "Medium") "Priority"))
  ;; headers with a different field name
  (should (equal (jira-detail-test--field-on-line "Parent") "Parent Issue"))
  (should (equal (jira-detail-test--field-on-line "remaining") "Remaining Estimate")))

(ert-deftest jira-detail-test-no-field-at-point ()
  ;; a header that can't be updated
  (should-not (jira-detail-test--field-on-line "IN PROGRESS"))
  ;; text that only looks like a header
  (should-not (jira-detail-test--field-on-line "said a comment"))
  (should-not (jira-detail-test--field-on-line "italic comment")))

(ert-deftest jira-detail-test-path-key-resolves-custom-fields ()
  (let ((jira-fields '(("Start date" . "customfield_10015"))))
    (should (eq (jira-table-path-key 'fields) 'fields))
    (should (eq (jira-table-path-key '(custom "Start date")) 'customfield_10015))
    (should-not (jira-table-path-key '(custom "Unknown")))))

(ert-deftest jira-detail-test-format-value ()
  (should (equal (jira-detail--format-value nil) ""))
  (should (equal (jira-detail--format-value :null) ""))
  (should (equal (jira-detail--format-value 5) "5"))
  (should (equal (jira-detail--format-value "x") "x"))
  (should (equal (jira-detail--format-value '((displayName . "Ana") (accountId . "1"))) "Ana"))
  (should (equal (jira-detail--format-value '((value . "High") (id . "3"))) "High"))
  (should (equal (jira-detail--format-value ["a" ((name . "b"))]) "a, b")))

(ert-deftest jira-detail-test-extra-fields ()
  (let ((jira-fields '(("Start date" . "customfield_10015")))
        (jira-detail-extra-fields '("Start date" "Missing" :priority-name))
        (issue '((fields (customfield_10015 . "2026-12-01")
                         (priority (name . "Medium"))))))
    (with-temp-buffer
      (jira-detail--issue-extra-fields issue)
      (let ((text (buffer-string)))
        (should (string-match-p "Start date +2026-12-01" text))
        (should (string-match-p "Missing +(unknown field)" text))
        (should (string-match-p "Priority +Medium" text))))))

(ert-deftest jira-detail-test-worklogs ()
  (let* ((jira-datetime-format "%F")
         (entry (lambda (started spent text)
                  `((started . ,started) (timeSpent . ,spent)
                    (author (displayName . "Ana"))
                    (comment (type . "doc") (version . 1)
                             (content . [((type . "paragraph")
                                          (content . [((type . "text") (text . ,text))]))])))))
         (issue `((fields (worklog (total . 3)
                                   (worklogs . [,(funcall entry "2026-10-01T10:00:00.000+0000" "1h" "first")
                                                ,(funcall entry "2026-10-02T10:00:00.000+0000" "30m" "second")]))))))
    (cl-letf (((symbol-function 'jira-detail--get-issue-buffer) (lambda (_) (current-buffer))))
      (with-temp-buffer
        (magit-section-mode)
        (let ((inhibit-read-only t))
          (magit-insert-section (jira-issue-detail nil nil) (insert "root\n"))
          (set-marker-insertion-type (oref magit-root-section end) t)
          (jira-detail--show-worklogs "EX-1" issue))
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (should (string-match-p "Worklogs (2 of 3)" text))
          ;; newest first
          (should (string-match-p "2026-10-02  30m  Ana  second\n2026-10-01  1h  Ana  first" text)))))))

(ert-deftest jira-detail-test-no-worklogs ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'jira-detail--get-issue-buffer) (lambda (_) (current-buffer))))
      (jira-detail--show-worklogs "EX-1" '((fields (worklog (total . 0) (worklogs . []))))))
    (should (string-empty-p (buffer-string)))))

(ert-deftest jira-detail-test-create-issue ()
  (let ((jira-api-version 3) created)
    (cl-letf (((symbol-function 'jira-api-get-project-issue-types)
               (lambda (&rest _) '((issueTypes . [((id . "1") (name . "Task") (subtask . :json-false))
                                                  ((id . "2") (name . "Sub") (subtask . t))]))))
              ((symbol-function 'jira-api-get-create-metadata)
               (lambda (&rest _) '((fields . [((key . "project") (name . "Project") (required . t))
                                              ((key . "issuetype") (name . "Issue Type") (required . t))
                                              ((key . "summary") (name . "Summary") (required . t)
                                               (schema (type . "string")))
                                              ((key . "customfield_10020") (name . "Sprint")
                                               (required . :json-false)
                                               (schema (type . "array") (custom . "com.pyxis.greenhopper.jira:gh-sprint")))
                                              ((key . "description") (name . "Description")
                                               (required . :json-false))]))))
              ((symbol-function 'jira-api-get-project-sprints)
               (lambda (_) '(("S1 (future)" . 7))))
              ((symbol-function 'completing-read)
               (lambda (prompt choices &rest _)
                 (should-not (and (string-prefix-p "Issue type" prompt)
                                  (assoc "Sub" choices)))
                 (if (string-prefix-p "Issue type" prompt) "Task" "S1 (future)")))
              ((symbol-function 'read-string) (lambda (&rest _) "New issue"))
              ((symbol-function 'y-or-n-p) (lambda (_) nil))
              ((symbol-function 'jira-detail--create-issue-from-fields)
               (lambda (fields) (setq created fields))))
      (jira-create-issue "EX"))
    (should (equal (sort (copy-sequence created) (lambda (a b) (string< (car a) (car b))))
                   '(("customfield_10020" . 7)
                     ("issuetype" (id . "1"))
                     ("project" (key . "EX"))
                     ("summary" . "New issue"))))))

(ert-deftest jira-detail-test-project-sprints ()
  (cl-letf (((symbol-function 'jira-api-call)
             (lambda (_verb url &rest _)
               (make-request-response
                :data (if (string-suffix-p "/board" url)
                          '((values . [((id . 1)) ((id . 2))]))
                        ;; both boards show the same sprint
                        '((values . [((id . 7) (name . "S1") (state . "active"))])))))))
    (should (equal (jira-api-get-project-sprints "EX") '(("S1 (active)" . 7))))))

(ert-deftest jira-complete-test-metadata-shapes ()
  ;; Cloud (v2 and v3) uses `fields' with `key' and `fieldId';
  ;; Server and Data Center v2 use `values' with `fieldId'
  (let ((cloud '((fields . [((key . "summary") (fieldId . "summary") (required . t))])))
        (server '((values . [((fieldId . "summary") (required . t))]))))
    (dolist (metadata (list cloud server))
      (let ((jira-api-version 2) result)
        (cl-letf (((symbol-function 'jira-complete-ask-field) (lambda (_) "S")))
          (jira-complete--issue-from-metadata
           metadata :callback (lambda (values) (setq result values))))
        (should (equal result '(("summary" . "S"))))))))

(provide 'jira-detail-test)
;;; jira-detail-test.el ends here
