;;; jira-actions-test.el --- Tests for Jira actions  -*- lexical-binding: t; -*-

(require 'ert)
(require 'jira-actions)

(ert-deftest jira-actions-test-change-menu-waits-for-transitions ()
  (let (requested-items requested-callback setup-called)
    (cl-letf (((symbol-function 'jira-utils-marked-items)
               (lambda () nil))
              ((symbol-function 'jira-utils-marked-item)
               (lambda () "LDS-19"))
              ((symbol-function 'jira-api-get-transitions)
               (lambda (items &optional callback)
                 (setq requested-items items
                       requested-callback callback)))
              ((symbol-function 'transient-setup)
               (lambda (&rest _args)
                 (setq setup-called t))))
      (jira-actions-change-issue-menu)
      (should (equal requested-items '("LDS-19")))
      (should (functionp requested-callback))
      (should-not setup-called)
      (funcall requested-callback)
      (should setup-called))))

(provide 'jira-actions-test)
;;; jira-actions-test.el ends here
