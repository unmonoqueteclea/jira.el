;;; jira-actions-test.el --- Tests for jira-actions  -*- lexical-binding: t -*-

;;; Commentary:
;; Run with:
;;   emacs -Q --batch -f package-initialize -L . -l test/jira-actions-test.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'jira-actions)

(ert-deftest jira-actions-test-change-status-of-one-issue ()
  ;; The bulk endpoint can't run transitions that have a screen
  (let ((jira-api-version 3)
        (jira-active-issue-transitions '(("In Progress" . "131")))
        requests)
    (cl-letf (((symbol-function 'transient-args)
               (lambda (_) '("--status=In Progress")))
              ((symbol-function 'jira-utils-marked-items) (lambda () nil))
              ((symbol-function 'jira-utils-marked-item) (lambda () "EX-1"))
              ((symbol-function 'jira-api-call)
               (lambda (method endpoint &rest args)
                 (push (list method endpoint (plist-get args :data)) requests))))
      (jira-actions--change-issue))
    (should (equal requests
                   '(("POST" "issue/EX-1/transitions"
                      (("transition" ("id" . "131")))))))))


(ert-deftest jira-actions-test-change-menu-waits-for-transitions ()
  (let (requested-items requested-callback setup-buffer)
    (cl-letf (((symbol-function 'jira-utils-marked-items) (lambda () nil))
              ((symbol-function 'jira-utils-marked-item) (lambda () "TEST-1"))
              ((symbol-function 'jira-api-get-transitions)
               (lambda (items &optional callback)
                 (setq requested-items items
                       requested-callback callback)))
              ((symbol-function 'transient-setup)
               (lambda (&rest _) (setq setup-buffer (current-buffer)))))
      (with-temp-buffer
        (let ((menu-buffer (current-buffer)))
          (jira-actions-change-issue-menu)
          (should (equal requested-items '("TEST-1")))
          (should-not setup-buffer)
          ;; the response arrives while another buffer is current
          (with-temp-buffer (funcall requested-callback))
          (should (eq setup-buffer menu-buffer)))))))

(ert-deftest jira-actions-test-change-uses-menu-scope ()
  ;; point may have moved to another issue while the transitions loaded
  (let ((jira-api-version 3)
        (jira-active-issue-transitions '(("Done" . "41")))
        requests)
    (cl-letf (((symbol-function 'transient-args) (lambda (_) '("--status=Done")))
              ((symbol-function 'transient-scope) (lambda (&rest _) '("EX-1")))
              ((symbol-function 'jira-utils-marked-items) (lambda () '("EX-2")))
              ((symbol-function 'jira-api-call)
               (lambda (method endpoint &rest _) (push (list method endpoint) requests))))
      (jira-actions--change-issue))
    (should (equal requests '(("POST" "issue/EX-1/transitions"))))))

(ert-deftest jira-actions-test-change-status-of-several-issues-v2 ()
  ;; API v2 has no bulk endpoint, so each issue is changed on its own
  (let ((jira-api-version 2)
        (jira-active-issue-transitions '(("Done" . "41")))
        requests refreshed)
    (cl-letf (((symbol-function 'transient-args) (lambda (_) '("--status=Done")))
              ((symbol-function 'transient-scope) (lambda (&rest _) '("EX-1" "EX-2")))
              ((symbol-function 'run-hooks) (lambda (&rest _) (setq refreshed t)))
              ((symbol-function 'derived-mode-p) (lambda (&rest _) t))
              ((symbol-function 'jira-api-call)
               (lambda (method endpoint &rest args)
                 (push (list method endpoint) requests)
                 (should-not refreshed)
                 (funcall (plist-get args :callback) nil nil))))
      (jira-actions--change-issue))
    (should (equal (reverse requests) '(("POST" "issue/EX-1/transitions")
                                        ("POST" "issue/EX-2/transitions"))))
    (should refreshed)))

(ert-deftest jira-actions-test-change-refreshes-its-buffer ()
  ;; the response may arrive while another buffer is current
  (let ((jira-api-version 3)
        (jira-active-issue-transitions '(("Done" . "41")))
        callback shown)
    (cl-letf (((symbol-function 'transient-args) (lambda (_) '("--status=Done")))
              ((symbol-function 'transient-scope) (lambda (&rest _) '("EX-1")))
              ((symbol-function 'jira-detail-show-issue) (lambda (key) (setq shown key)))
              ((symbol-function 'jira-api-call)
               (lambda (_method _endpoint &rest args)
                 (setq callback (plist-get args :callback)))))
      (with-temp-buffer
        (jira-detail-mode)
        (setq jira-detail--current-key "EX-1")
        (jira-actions--change-issue))
      (with-temp-buffer (funcall callback nil nil)))
    (should-not shown)                  ; that buffer is gone
    (cl-letf (((symbol-function 'transient-args) (lambda (_) '("--status=Done")))
              ((symbol-function 'transient-scope) (lambda (&rest _) '("EX-1")))
              ((symbol-function 'jira-detail-show-issue) (lambda (key) (setq shown key)))
              ((symbol-function 'jira-api-call)
               (lambda (_method _endpoint &rest args)
                 (setq callback (plist-get args :callback)))))
      (let ((detail (generate-new-buffer "detail")))
        (unwind-protect
            (progn
              (with-current-buffer detail
                (jira-detail-mode)
                (setq jira-detail--current-key "EX-1")
                (jira-actions--change-issue))
              (with-temp-buffer (funcall callback nil nil))
              (should (equal shown "EX-1")))
          (kill-buffer detail))))))

(defmacro jira-actions-test--with-transition (fields responses &rest body)
  "Run BODY changing EX-1 to Done, a transition whose screen has FIELDS.
RESPONSES is a list of error bodies (nil for success) for each POST in
turn.  Bind `requests' to the POSTed data, most recent first."
  (declare (indent 2))
  `(let ((jira-api-version 3)
         (jira-active-issue-transitions '(("Done" . "41")))
         (jira-active-issue-transition-fields (list (cons "41" ,fields)))
         (responses ,responses)
         requests)
     (cl-letf (((symbol-function 'transient-args) (lambda (_) '("--status=Done")))
               ((symbol-function 'transient-scope) (lambda (&rest _) '("EX-1")))
               ((symbol-function 'jira-api-call)
                (lambda (_method _endpoint &rest args)
                  (push (plist-get args :data) requests)
                  (let ((err (pop responses)))
                    (if err
                        (funcall (plist-get args :error)
                                 :response (make-request-response :data err))
                      (funcall (plist-get args :callback) nil nil))))))
       ,@body)))

(defconst jira-actions-test--due-date
  '((fieldId . "duedate") (name . "Due date") (required . :json-false)
    (schema (type . "date") (system . "duedate"))))

(ert-deftest jira-actions-test-asks-required-transition-fields ()
  (jira-actions-test--with-transition
      `(((fieldId . "customfield_1") (name . "Reason") (required . t)
         (schema (type . "string")))
        ,jira-actions-test--due-date)
      nil
    (cl-letf (((symbol-function 'jira-complete-ask-field)
               (lambda (f) (should (equal (alist-get 'name f) "Reason")) "late")))
      (jira-actions--change-issue))
    (should (equal requests '((("transition" ("id" . "41"))
                               ("fields" ("customfield_1" . "late"))))))))

(ert-deftest jira-actions-test-retries-with-screen-fields ()
  ;; a validator needs a field that the API does not flag as required
  (jira-actions-test--with-transition (list jira-actions-test--due-date)
      '(((errorMessages . ["Due date required to start"])))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt)
                                             (should (string-match-p "Due date required" prompt))
                                             t))
              ((symbol-function 'completing-read-multiple) (lambda (&rest _) '("Due date")))
              ((symbol-function 'jira-complete-ask-field) (lambda (_) "2026-12-31")))
      (jira-actions--change-issue))
    (should (equal (car requests) '(("transition" ("id" . "41"))
                                    ("fields" ("duedate" . "2026-12-31")))))
    (should (= (length requests) 2))))

(ert-deftest jira-actions-test-reports-rejected-change ()
  (jira-actions-test--with-transition (list jira-actions-test--due-date)
      '(((errorMessages . ["Due date required to start"])))
    (let (shown)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
        (jira-actions--change-issue))
      (should (equal shown "Could not change EX-1: Due date required to start"))
      (should (= (length requests) 1)))))

(ert-deftest jira-actions-test-refuses-several-issues-with-required-fields ()
  (jira-actions-test--with-transition
      '(((fieldId . "customfield_1") (name . "Reason") (required . t)
         (schema (type . "string"))))
      nil
    (let ((jira-api-version 2))
      (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) '("EX-1" "EX-2")))
                ((symbol-function 'message) #'ignore))
        (jira-actions--change-issue)))
    (should-not requests)))

(provide 'jira-actions-test)
;;; jira-actions-test.el ends here
