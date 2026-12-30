;;; jira-issues.el ---  Actions on items  -*- lexical-binding: t -*-

;; Copyright (C) 2025 Pablo González Carrizo
;; Created: 2025-02-16

;; Author: Pablo González Carrizo <unmonoqueteclea@gmail.com>

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;; Manage actions on Jira objects

;;; Code:

(require 'transient)
(require 'tablist)

(require 'jira-api)
(require 'jira-complete)
(require 'jira-doc)
(require 'jira-tempo)
(require 'jira-utils)
(require 'jira-users)

(defvar jira-issues-key-summary-map)

(defun jira-actions--marked-issue-description ()
  "Get the summary of the marked issue, or of the issue in the detail view."
  (let ((issue-key (jira-utils-marked-item)))
    (or (and (boundp 'jira-issues-key-summary-map)
             (hash-table-p jira-issues-key-summary-map)
             (gethash issue-key jira-issues-key-summary-map))
        (alist-get 'summary (alist-get 'fields (bound-and-true-p jira-detail--current))))))

(defun jira-actions--add-worklog ()
  "Add a worklog to marked issue."
  (let* ((args (transient-args 'jira-actions-add-worklog-menu))
         (notify (transient-arg-value "--notify-users" args))
         (comment (transient-arg-value "--comment=" args))
         (estimate (transient-arg-value "--new-estimate=" args))
         (date (transient-arg-value "--date=" args))
         (time (transient-arg-value "--time=" args))
         (adjust-estimate
          (if (and estimate (not (string-empty-p estimate))) "new" "auto"))
         (issue-key (jira-utils-marked-item))
         (buffer (current-buffer)))
    (jira-api-call
     "POST" (concat "issue/" issue-key "/worklog")
     :params `(("notifyUsers" . ,(if notify "true" "false"))
               ("adjustEstimate" . ,adjust-estimate)
               ,@(when (string= adjust-estimate "new")
                   `(("newEstimate" . ,estimate))))
     :data `(("started" . ,date)
             ("comment" . (("type" . "doc")
                           ("version" . 1)
                           ("content" . ((("type" . "paragraph")
                                          ("content" . ((("type" . "text")
                                                         ("text" . ,comment)))))))))
             ("timeSpent" . ,time))
     :callback (lambda (_data _response)
                 (message "Added %s worklog to %s" time issue-key)
                 (cond
                  ;; added from the detail view: show it there
                  ((and (buffer-live-p buffer)
                        (with-current-buffer buffer (derived-mode-p 'jira-detail-mode)))
                   (with-current-buffer buffer (run-hooks 'jira-detail-changed-hook)))
                  ;; Tempo worklogs can only be listed with a Tempo token
                  ((jira-api--tempo-token)
                   (kill-buffer "*Jira Issues*")
                   (jira-tempo))
                  ((get-buffer "*Jira Issues*")
                   (with-current-buffer "*Jira Issues*"
                     (run-hooks 'jira-issues-changed-hook))))))))

(transient-define-prefix jira-actions-add-worklog-menu ()
  "Show menu for adding a Worklog to a Jira Issue."
  :value (lambda () `
           (,(concat "--comment=" (jira-utils-marked-item)
                     ": " (jira-actions--marked-issue-description))
            ,(concat "--date="
                     (format-time-string "%FT%T.%3N%z" (current-time)))
            "--time=1h"))
  ["Arguments"
   ("n" "Notify users" "--notify-users")
   ("e" "New estimate" "--new-estimate=")
   ("c" "Comment" "--comment=")
   ("d" "Date" "--date="
    :reader (lambda (&rest _)
	      (completing-read
	       "Choose an option: "
	       (jira-utils-last-n-dates (current-time) 7)
	       nil nil nil 'transient-history)))
  ("t" "Time Spent" "--time=")]
  ["Actions"
   ("a" "Add worklog" (lambda () (interactive) (jira-actions--add-worklog)))]

  (interactive)
  (if (jira-utils-marked-item)
      (transient-setup 'jira-actions-add-worklog-menu)
    (message "Run jira-issues first")))

(defun jira-actions--screen-fields (transition-id)
  "Return the fields that can be filled in on TRANSITION-ID's screen."
  (seq-filter (lambda (f)
                (and (jira-complete--is-allowed f)
                     (not (equal (alist-get 'fieldId f) "comment"))))
              (cdr (assoc transition-id jira-active-issue-transition-fields))))

(defun jira-actions--ask-fields (fields)
  "Ask a value for each of FIELDS and return an alist of field id to value.
Empty answers are left out."
  (delq nil (mapcar (lambda (f)
                      (let ((value (jira-complete-ask-field f)))
                        (unless (member value '(nil "" ((id)) ((id . ""))))
                          (cons (alist-get 'fieldId f) value))))
                    fields)))

(defun jira-actions--transition-issue (key transition-id values done)
  "Change issue KEY with TRANSITION-ID, sending the field VALUES.
Call DONE afterwards.  When Jira rejects the change, for example because
a workflow validator needs a field, show why and offer to fill in fields
of the transition's screen and try again."
  (jira-api-call
   "POST" (concat "issue/" key "/transitions")
   :data `(("transition" . (("id" . ,transition-id)))
           ,@(when values `(("fields" . ,values))))
   :callback (lambda (_data _response) (funcall done))
   :error
   (cl-function
    (lambda (&key response &allow-other-keys)
      (let* ((reason (jira-api-error-summary (request-response-data response)))
             (screen (jira-actions--screen-fields transition-id))
             (chosen
              (when (and screen
                         (y-or-n-p (format "Could not change %s: %s.  Fill in fields and retry? "
                                           key reason)))
                (completing-read-multiple
                 "Fields to fill in: "
                 (mapcar (lambda (f) (alist-get 'name f)) screen) nil t)))
             (new (jira-actions--ask-fields
                   (seq-filter (lambda (f) (member (alist-get 'name f) chosen)) screen))))
        (if new
            (jira-actions--transition-issue
             key transition-id
             (append new (seq-remove (lambda (v) (assoc (car v) new)) values))
             done)
          (message "Could not change %s: %s" key reason)
          (funcall done)))))))

(defun jira-actions--change-issue ()
  "Apply user-selected options to marked issue."
  (let* ((args (transient-args 'jira-actions-change-issue-menu))
	 ;; the issues the menu was opened for, even if point moved since
	 (items (or (transient-scope 'jira-actions-change-issue-menu)
                    (jira-utils-selected-items)))
	 (bulk (jira-api-bulk-transitions-p items))
         (status (transient-arg-value "--status=" args))
         (resolution (transient-arg-value "--resolution=" args))
         (status-id (cdr (assoc status jira-active-issue-transitions)))
         (time-estimate (transient-arg-value "--remaining-time-estimate=" args))
	 (buffer (current-buffer))
	 ;; refresh the buffer the change was made from, even if another
	 ;; one is current when the response arrives
	 (hook-fn (lambda ()
		    (when (buffer-live-p buffer)
		      (with-current-buffer buffer
			(cond ((derived-mode-p 'jira-issues-mode)
			       (run-hooks 'jira-issues-changed-hook))
			      ((derived-mode-p 'jira-detail-mode)
			       (run-hooks 'jira-detail-changed-hook)))))))
         (hook (lambda (_data _response)
                 ;; the bulk API is asynchronous: give it time before reloading
                 (if bulk (run-at-time "1.5 sec" nil hook-fn) (funcall hook-fn)))))
    (when status-id
      (if bulk
	  (jira-api-call
	   "POST" "bulk/issues/transition"
	   :data `(("bulkTransitionInputs" . ((("selectedIssueIdsOrKeys" . ,items)
					       ("transitionId" . ,status-id)))))
	   :callback hook)
	;; one issue, or several with API v2, which has no bulk endpoint:
	;; change each issue, and reload once the last one is done
	(let ((required (seq-filter
	                 (lambda (f) (and (eq (alist-get 'required f) t)
	                                  (not (eq (alist-get 'hasDefaultValue f) t))))
	                 (jira-actions--screen-fields status-id)))
	      (pending (length items)))
	  (if (and required (cdr items))
	      (message "%s needs some fields filled in; change the issues one at a time"
	               status)
	    (let ((values (jira-actions--ask-fields required)))
	      (dolist (key items)
	        (jira-actions--transition-issue
	         key status-id values
	         (lambda () (when (zerop (cl-decf pending))
	                      (funcall hook nil nil))))))))))
    (when (or resolution time-estimate)
      (jira-api-call
       "PUT" (concat "issue/" (car items))
       :data `(("fields" .
		,(let (fields)
                   (when resolution
		     (if (string-equal resolution "Unresolved")
			 (push `( "resolution" . nil) fields)
		       (push `( "resolution" . (("name" . ,resolution))) fields)))
                   (when time-estimate
                     (push `( "timetracking" . (("remainingEstimate" . ,time-estimate))) fields))
                   fields)))
       :callback hook))))

(transient-define-prefix jira-actions-change-issue-menu ()
  "Show menu for updating a Jira Issue."
  ["Arguments"
   ("s" "Status" "--status="
    :choices
    (lambda () (mapcar (lambda (tr) (car tr)) jira-active-issue-transitions)))
   ("r" "Resolution" "--resolution="
    :choices
    (lambda () (mapcar (lambda (res) (car res)) jira-resolutions))
    :inapt-if (lambda () (interactive) (jira-utils-multiple-marked-items-p)))
   ("e" "Time Estimate" "--remaining-time-estimate="
    :inapt-if (lambda () (interactive) (jira-utils-multiple-marked-items-p)))]
  ["Actions"
   ("c" "Change" (lambda () (interactive) (jira-actions--change-issue)))]

  (interactive)
  (let ((items (jira-utils-selected-items))
        (buffer (current-buffer)))
    (if (not (seq-some #'identity items))
        (message "Run jira-issues first")
      (message "Loading Jira transitions...")
      ;; open the menu once the transitions are known, so that the
      ;; status choices are never empty or from the previous issue
      (jira-api-get-transitions
       items (lambda ()
               ;; skip if another menu or the minibuffer took over meanwhile
               (when (and (buffer-live-p buffer)
                          (not (transient-active-prefix))
                          (not (active-minibuffer-window)))
                 (with-current-buffer buffer
                   (transient-setup 'jira-actions-change-issue-menu
                                    nil nil :scope items))))))))

(defun jira-actions-open-issue (issue-key)
  "Open ISSUE-KEY in browser."
  (browse-url (format "%s/browse/%s" (jira-api--get-current-url) issue-key)))

(defun jira-actions-add-comment (issue-key text callback)
  "Create a comment to the issue ISSUE-KEY.
It will include the given TEXT and run the CALLBACK at the end."
  (jira-api-call
   "POST" (concat "issue/" issue-key "/comment")
   :data `(("body" . ,(jira-doc-build text)))
   :callback (lambda (_data _response)
               (message "Comment added to %s" issue-key)
	       (funcall callback))))

(defun jira-actions-edit-comment (issue-key comment-id text callback)
  "Update a comment on the issue ISSUE-KEY with ID COMMENT-ID.
It will include the given TEXT and run the CALLBACK at the end."
  (jira-api-call
   "PUT" (concat "issue/" issue-key "/comment/" comment-id)
   :data `(("body" . ,(jira-doc-build text)))
   :callback (lambda (_data _response)
               (message "Comment %s updated on %s" comment-id issue-key)
	       (funcall callback))))

(defun jira-actions-delete-comment (issue-key comment-id callback)
  "Delete the comment COMMENT-ID from ISSUE-KEY and run CALLBACK when done."
  (jira-api-call
   "DELETE" (concat "issue/" issue-key "/comment/" comment-id)
   :callback (lambda (_data _response)
               (message "Comment %s deleted" comment-id)
               (funcall callback))))

(defun jira-actions-copy-issues-id-to-clipboard (issue-key)
  "Copy ISSUE-KEY to the clipboard."
  (when issue-key
    (kill-new issue-key)
    (message "Copied issue ID: %s" issue-key)))

(defun jira-actions-add-watcher (issue-key callback)
  "Add a user as a watcher to ISSUE-KEY.
CALLBACK is called after adding the watcher."
  (pcase (jira-users-read-user "Add watcher: ")
    (`(,name ,id)
     (jira-api-call "POST"
                    (format "issue/%s/watchers" issue-key)
                    :data id
                    :callback
                    (lambda (_data _response)
                      (message "Added %s as a watcher." name)
                      (funcall callback))))))

(defun jira-actions-remove-watcher (issue-key watchers callback)
  "Remove a user as a watcher to ISSUE-KEY.
WATCHERS is the list of current watchers and CALLBACK is called after removal."
  (pcase (jira-users-read-user "Remove watcher: " watchers)
    (`(,name ,id)
     (jira-api-call "DELETE"
                    (format "issue/%s/watchers" issue-key)
                    :params `(("accountId" . ,id))
                    :callback
                    (lambda (_data _response)
                      (message "Removed %s as a watcher." name)
                      (funcall callback))))))

(defun jira-actions-attach (issue-key files callback)
  "Attach FILES to ISSUE-KEY.
FILES is a list of descriptors in the format expected by (`request' :files ...)."
  ;; Ensure that only regular files are selected.
  (dolist (f files)
    (when (stringp f)
      (let ((attrs (file-attributes f)))
        (when (or (not attrs)
                  (eq (file-attribute-type attrs) t)) ; directory
          (error "Cannot upload %s" f)))))
  (jira-api-call "POST"
                 (format "issue/%s/attachments" issue-key)
                 :files files
                 :callback
                 (lambda (_data _response)
                   (message "Created attachments on %s" issue-key)
                   (funcall callback))))

(provide 'jira-actions)

;;; jira-actions.el ends here
