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

(defun jira-api-test--fake-call (responses)
  "Return a `jira-api-call' stub answering from RESPONSES.
RESPONSES maps an endpoint prefix to a status code; 200 runs :callback,
anything else runs :error, and :complete always runs afterwards."
  (lambda (_verb endpoint &rest args)
    (let* ((status (or (cdr (seq-find (lambda (r) (string-prefix-p (car r) endpoint))
                                      responses))
                       200))
           (response (make-request-response :status-code status)))
      (if (= status 200)
          (when-let* ((cb (plist-get args :callback))) (funcall cb nil response))
        (when-let* ((err (plist-get args :error)))
          (funcall err :response response :error-thrown '(error http))))
      (when-let* ((complete (plist-get args :complete)))
        (funcall complete :response response)))))

(ert-deftest jira-api-test-filters-callback-once-with-fallback ()
  (let ((calls 0) (jira-filters nil))
    (cl-letf (((symbol-function 'jira-api-call)
               (jira-api-test--fake-call '(("filter/my" . 404)))))
      (jira-api-get-filters :force t :callback (lambda () (cl-incf calls))))
    (should (= calls 1))))

(ert-deftest jira-api-test-filters-callback-once-on-error ()
  (let ((calls 0) (jira-filters nil))
    (cl-letf (((symbol-function 'jira-api-call)
               (jira-api-test--fake-call '(("filter/my" . 500))))
              ((symbol-function 'jira-api--callback-error-log) #'ignore))
      (jira-api-get-filters :force t :callback (lambda () (cl-incf calls))))
    (should (= calls 1))))

(ert-deftest jira-api-test-versions-callback-once ()
  (dolist (projects '(nil (("A" . "a")) (("A" . "a") ("B" . "b") ("C" . "c"))))
    (let ((calls 0) (jira-projects projects) (jira-projects-versions nil))
      (cl-letf (((symbol-function 'jira-api-call)
                 (jira-api-test--fake-call '(("project/B" . 404)))))
        (jira-api-get-versions :force t :callback (lambda () (cl-incf calls))))
      (should (= calls 1)))))

(ert-deftest jira-api-test-projects-callback-once-on-error ()
  (let ((calls 0) (jira-projects nil))
    (cl-letf (((symbol-function 'jira-api-call)
               (jira-api-test--fake-call '(("project" . 500))))
              ((symbol-function 'jira-api--callback-error-log) #'ignore))
      (jira-api-get-projects :force t :callback (lambda () (cl-incf calls))))
    (should (= calls 1))))

(ert-deftest jira-api-test-transition-fields-stored ()
  (let ((jira-api-version 3) jira-active-issue-transition-fields params)
    (cl-letf (((symbol-function 'jira-api-call)
               (lambda (_verb _endpoint &rest args)
                 (setq params (plist-get args :params))
                 (funcall (plist-get args :callback)
                          '((transitions ((id . "11") (to (name . "In Progress"))
                                          (fields (duedate (name . "Due date") (required . :json-false))))))
                          nil))))
      (jira-api-get-transitions '("EX-1")))
    (should (equal params '(("expand" . "transitions.fields"))))
    (should (equal jira-active-issue-transition-fields
                   '(("11" ((fieldId . "duedate") (name . "Due date") (required . :json-false))))))))

(ert-deftest jira-api-test-error-summary ()
  (should (equal (jira-api-error-summary
                  '((errorMessages . ["Needs a reason"]) (errors (duedate . "Due date is required"))))
                 "Needs a reason; Due date is required"))
  (should (equal (jira-api-error-summary nil) "unknown error"))
  (should (equal (jira-api-error-summary "<html>") "unknown error")))

(provide 'jira-api-test)
;;; jira-api-test.el ends here
