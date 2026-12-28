;;; jira-utils-test.el --- Tests for jira-utils  -*- lexical-binding: t -*-

;;; Commentary:
;; Run with:
;;   emacs -Q --batch -f package-initialize -L . -l test/jira-utils-test.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'jira-detail)
(require 'jira-utils)

(defmacro jira-utils-test--in-detail-buffer (&rest body)
  "Run BODY in a detail buffer showing EX-1, point on a bulleted line."
  `(with-temp-buffer
     (jira-detail-mode)
     (setq jira-detail--current-key "EX-1")
     (let ((inhibit-read-only t))
       (insert "Description\n* a bullet\nmore text\n"))
     (goto-char (point-min))
     (forward-line 1)
     ,@body))

(ert-deftest jira-utils-test-detail-buffer-has-no-marked-items ()
  (jira-utils-test--in-detail-buffer
   (should-not (jira-utils-marked-items))
   (should-not (jira-utils-multiple-marked-items-p))
   (should (equal (jira-utils-marked-item) "EX-1"))))

(ert-deftest jira-utils-test-table-row-at-point ()
  (with-temp-buffer
    (tablist-mode)
    (setq tabulated-list-format [("Key" 10 nil)]
          tabulated-list-entries '(("EX-1" ["EX-1"]) ("EX-2" ["EX-2"])))
    (tabulated-list-init-header)
    (tabulated-list-print)
    (goto-char (point-min))
    (forward-line 1)
    (should (equal (jira-utils-marked-items) '("EX-2")))
    (should (equal (jira-utils-marked-item) "EX-2"))))

(provide 'jira-utils-test)
;;; jira-utils-test.el ends here
