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

(provide 'jira-detail-test)
;;; jira-detail-test.el ends here
