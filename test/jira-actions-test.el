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

(provide 'jira-actions-test)
;;; jira-actions-test.el ends here
