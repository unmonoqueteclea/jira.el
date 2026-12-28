;;; jira-api-test.el --- Tests for jira-api  -*- lexical-binding: t -*-

;;; Commentary:
;; Run with:
;;   emacs -Q --batch -f package-initialize -L . -l test/jira-api-test.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'jira-api)

(defmacro jira-api-test--with-secret (secret &rest body)
  "Run BODY with `auth-source-search' returning SECRET for every host."
  (declare (indent 1))
  `(let ((jira-base-url "https://acme.atlassian.net")
         (jira-current-url nil)
         (jira-token "")
         (jira-tempo-token ""))
     (cl-letf (((symbol-function 'auth-source-search)
                (lambda (&rest _) (list (list :secret ,secret)))))
       ,@body)))

(ert-deftest jira-api-test-token-from-secret-function ()
  (jira-api-test--with-secret (lambda () "fn-token")
    (should (equal (jira-api--token) "fn-token"))
    (should (equal (jira-api--tempo-token) "fn-token"))))

(ert-deftest jira-api-test-token-from-secret-string ()
  ;; Some auth-source backends return the secret as a plain string
  (jira-api-test--with-secret "str-token"
    (should (equal (jira-api--token) "str-token"))
    (should (equal (jira-api--tempo-token) "str-token"))))

(ert-deftest jira-api-test-token-from-variable ()
  (let ((jira-token "var-token"))
    (should (equal (jira-api--token) "var-token"))))

(defun jira-api-test--transition-requests (issue-keys)
  "Return the (METHOD ENDPOINT) requests that list ISSUE-KEYS' transitions."
  (let ((jira-api-version 3) requests)
    (cl-letf (((symbol-function 'jira-api-call)
               (lambda (method endpoint &rest _)
                 (push (list method endpoint) requests))))
      (jira-api-get-transitions issue-keys))
    requests))

(ert-deftest jira-api-test-transitions-of-one-issue ()
  ;; The bulk endpoint leaves out transitions that have a screen
  (should (equal (jira-api-test--transition-requests '("EX-1"))
                 '(("GET" "issue/EX-1/transitions")))))

(ert-deftest jira-api-test-transitions-of-several-issues ()
  (should (equal (jira-api-test--transition-requests '("EX-1" "EX-2"))
                 '(("GET" "bulk/issues/transition")))))

(ert-deftest jira-api-test-transitions-callback-runs-after-update ()
  (let ((jira-api-version 3)
        (jira-active-issue-transitions nil)
        callback-transitions)
    (cl-letf (((symbol-function 'jira-api-call)
               (lambda (_verb _endpoint &rest args)
                 (funcall (plist-get args :callback)
                          '((transitions ((id . "51") (to (name . "Pending")))))
                          nil))))
      (jira-api-get-transitions
       '("TEST-1")
       (lambda () (setq callback-transitions jira-active-issue-transitions)))
      (should (equal callback-transitions '(("Pending" . "51")))))))

(defun jira-api-test--bulk-transitions (groups)
  "Return the transitions and whether the callback ran for bulk GROUPS."
  (let ((jira-api-version 3)
        (jira-active-issue-transitions nil)
        called)
    (cl-letf (((symbol-function 'jira-api-call)
               (lambda (_verb _endpoint &rest args)
                 (funcall (plist-get args :callback)
                          `((availableTransitions . ,(vconcat groups)))
                          nil))))
      (jira-api-get-transitions '("EX-1" "EX-2") (lambda () (setq called t))))
    (list jira-active-issue-transitions called)))

(ert-deftest jira-api-test-bulk-transitions-of-one-workflow ()
  (should (equal (jira-api-test--bulk-transitions
                  '(((transitions . [((transitionId . "41") (to (statusName . "Done")))]))))
                 '((("Done" . "41")) t))))

(ert-deftest jira-api-test-bulk-transitions-of-several-workflows ()
  ;; one group per workflow: a single transition id can't serve both
  (should (equal (jira-api-test--bulk-transitions
                  '(((transitions . [((transitionId . "21") (to (statusName . "Done")))]))
                    ((transitions . [((transitionId . "41") (to (statusName . "Done")))]))))
                 '(nil nil))))

(provide 'jira-api-test)
;;; jira-api-test.el ends here
