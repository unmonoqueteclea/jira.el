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

(ert-deftest jira-api-test-transitions-callback-runs-after-update ()
  (let ((jira-api-version 3)
        (jira-active-issue-transitions nil)
        callback-transitions
        (transition-data
         (list
          (cons 'availableTransitions
                (list
                  (list
                   (cons 'transitions
                         (list
                           (list
                            (cons 'to
                                  (list (cons 'statusName "Work in Progress")))
                            (cons 'transitionId "31"))))))))))
    (cl-letf (((symbol-function 'jira-api-call)
               (lambda (_verb _endpoint &rest args)
                 (funcall (plist-get args :callback)
                          transition-data
                          nil))))
      (jira-api-get-transitions
       '("TEST-1" "TEST-2")
       (lambda () (setq callback-transitions jira-active-issue-transitions)))
      (should (equal jira-active-issue-transitions
                     '( ("Work in Progress" . "31"))))
      (should (equal callback-transitions jira-active-issue-transitions)))))

(ert-deftest jira-api-test-single-v3-transition-uses-issue-endpoint ()
  (let ((jira-api-version 3)
        (jira-active-issue-transitions nil)
        requested-endpoint)
    (cl-letf (((symbol-function 'jira-api-call)
               (lambda (_verb endpoint &rest args)
                 (setq requested-endpoint endpoint)
                 (funcall (plist-get args :callback)
                          '((transitions
                             . (((name . "Pending") (id . "51")))))
                          nil))))
      (jira-api-get-transitions '("TEST-1"))
      (should (equal requested-endpoint "issue/TEST-1/transitions"))
      (should (equal jira-active-issue-transitions
                     '(("Pending" . "51")))))))

(provide 'jira-api-test)
;;; jira-api-test.el ends here
