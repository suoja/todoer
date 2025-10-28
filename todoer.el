;;; todoer.el --- BRIEF DESCRIPTION HERE  -*- lexical-binding:t -*-

;; Version: 1.0
;; Keywords: todo, agenda
;; URL: https://github.com/suoja/todoer

;;; Code:
(defun create-todo ()
  "Interactive command to collect headings and work with them."
  (interactive)
  (let* ((headings (collect-headings 0))
         (selection (prompt-for-heading
                     headings
                     "Is the task part of a specific project or an area of life?: ")))
    (message "You selected: %s" (car selection))
    (let ((current-selection selection)
          (last-pos nil)
          (done nil))
      (while (not done)
        (let* ((pos (cddr current-selection))
               (new-headings (collect-headings pos))
               (input (prompt-for-heading new-headings "Select a subheading (or leave blank to finish): ")))
          (if (or (not input) (string= (car input) ""))
              (progn
                (setq done t)
                (setq last-pos (cddr current-selection)))
            (setq current-selection input))))
      (when last-pos
        (insert-todo-as-subheading-from-position last-pos)))
    selection))

(defun insert-todo-as-subheading-from-position (position)
  "Insert an Org TODO subheading at POSITION in ~/Areas/TODO.org_backup with user-provided title and text.
Modifies the file without opening it to the user."
  (interactive "nInsert at position: ")

  ;; See https://github.com/doomemacs/doomemacs/issues/7347#issuecomment-3154199084
  (load-library "org-element.el")
  (let ((title (read-string "TODO Title: "))
	(text (read-string "TODO Body: "))
	(file (car org-agenda-files)))
    
    (with-temp-buffer
      (insert-file-contents file)
      (org-mode)
      (goto-char position)
      (org-insert-todo-subheading nil)
      (insert title)
      (end-of-line)
      (open-line 1)
      (forward-line 1)
      (insert text)
      (org-todo)

      ;; TODO: Add support for warnings
      (when (y-or-n-p "Is there a deadline? ")
	(org-deadline nil)
	)

      ;; TODO: Add support for warnings
      (when (y-or-n-p "Is there a schedule? ")
	(org-schedule nil)
	)

      (org-priority ?b)

      (let ((is-high (or
                      (y-or-n-p "Is this highly critical? ")
                      (y-or-n-p "Is this for someone else? ")
                      (y-or-n-p "Does this take less than 7 minutes? "))))
	(when is-high
	  (org-priority ?a))

	(when (and (not is-high)
		   (y-or-n-p "Is this of low prioritization? "))
	  (org-priority ?c)))

      
      (let ((location (read-string "Location (optional): ")))
        (unless (string-empty-p location)
          (org-set-property "LOCATION" location)))

      (write-region (point-min) (point-max) file))))

(defun prompt-for-heading (heading-list prompt)
  "Prompt user with PROMPT to select a heading from HEADING-LIST.
HEADING-LIST is a list of cons cells of the form:
  (\"Heading Title\" . (\"/path/to/file\" . position))
Returns the selected cons cell."
  (let* ((headings (mapcar #'car heading-list))
         (choice (completing-read prompt headings nil t)))
    (assoc choice heading-list)))

(defun collect-headings (start-position)
  "Collect sibling headings from a specific Org file starting at START-POSITION.
Returns a list of cons cells: (heading-text . (file . position))."
  (let (heading-list)
    (dolist (file org-agenda-files)
      (with-temp-buffer
        (insert-file-contents file)
        (org-mode)
        (outline-show-only-headings)
        (goto-char start-position)
        ;; If the starting position != 0, then we want to move
        ;; to the next heading level.
        (when (/= start-position 0)
          (outline-next-heading))
        (when (org-at-heading-p)
          (push (cons (org-get-heading t t t t)
                      (cons file (point)))
                heading-list))
        (while (outline-get-next-sibling)
          (push (cons (org-get-heading t t t t)
                      (cons file (point)))
                heading-list))))
    (nreverse heading-list)))


(provide 'todoer)

;;; todoer.el ends here
