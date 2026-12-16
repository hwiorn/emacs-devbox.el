;;; devbox-integrations.el --- Optional Evil, Consult, and Embark support -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, convenience

;;; Commentary:
;; Zero-dependency optional integrations for `emacs-devbox.el':
;; - Completion metadata (`devbox-package', `devbox-script', `devbox-service')
;;   with Marginalia-compatible annotations.
;; - Evil mode `normal' state keybindings (`with-eval-after-load 'evil').
;; - Embark target action keymaps (`with-eval-after-load 'embark').
;; - Consult script/package runners (`with-eval-after-load 'consult').

;;; Code:

(require 'cl-lib)
(require 'devbox-backend)
(require 'devbox-ui)

;;;; Completion Metadata Tables

(defun devbox-integrations--script-completion-table (scripts)
  "Build a completion table for SCRIPTS with `devbox-script' metadata."
  (let ((by-name (make-hash-table :test 'equal)))
    (dolist (sc scripts)
      (puthash (devbox-script-name sc) sc by-name))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata
            (category . devbox-script)
            (annotation-function
             . ,(lambda (cand)
                  (when-let* ((sc (gethash cand by-name)))
                    (format "  %s" (devbox-script-command sc))))))
        (complete-with-action action (hash-table-keys by-name) string pred)))))

(defun devbox-integrations--package-completion-table (packages)
  "Build a completion table for PACKAGES with `devbox-package' metadata."
  (let ((by-spec (make-hash-table :test 'equal)))
    (dolist (pkg packages)
      (puthash (devbox-package-spec pkg) pkg by-spec))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata
            (category . devbox-package)
            (annotation-function
             . ,(lambda (cand)
                  (when-let* ((pkg (gethash cand by-spec)))
                    (format "  %-12s %s"
                            (or (devbox-package-locked-version pkg) "")
                            (or (devbox-package-status pkg) ""))))))
        (complete-with-action action (hash-table-keys by-spec) string pred)))))

;;;; Evil Integration (Optional)

(declare-function evil-set-initial-state "evil")
(declare-function evil-define-key* "evil")

(with-eval-after-load 'evil
  (evil-set-initial-state 'devbox-mode 'normal)
  (evil-define-key* 'normal devbox-mode-map
    (kbd "RET") #'devbox-ui-act-primary
    "a" #'devbox-ui-add-package
    "u" #'devbox-ui-update-packages
    "/" #'devbox-ui-search-package
    "i" #'devbox-ui-package-info
    "r" #'devbox-ui-run-script
    "s" #'devbox-ui-open-shell
    "o" #'devbox-ui-open-config
    "e" #'devbox-env-apply
    "E" #'devbox-env-generate-direnv
    "D" #'devbox-ui-generate-devcontainer
    "U" #'devbox-ui-services-up-background
    "A" #'devbox-ui-services-attach
    "S" #'devbox-ui-service-stop
    "R" #'devbox-ui-service-restart
    "m" #'devbox-ui-mark
    "d" #'devbox-ui-flag-delete
    (kbd "M-u") #'devbox-ui-unmark
    (kbd "M-U") #'devbox-ui-unmark-all
    "x" #'devbox-ui-execute-marked
    "1" #'devbox-ui-view-packages
    "2" #'devbox-ui-view-scripts
    "3" #'devbox-ui-view-services
    "4" #'devbox-ui-view-global
    (kbd "TAB") #'devbox-ui-next-view
    "gr" #'devbox-ui-refresh-async
    "?" #'devbox-dispatch
    "q" #'quit-window))

;;;; Embark Integration (Optional)

(defun devbox-embark-run-script (name)
  "Embark action: run Devbox script NAME."
  (interactive "sScript: ")
  (devbox-ui-run-script name))

(defun devbox-embark-remove-package (spec)
  "Embark action: remove Devbox package SPEC asynchronously after confirmation."
  (interactive "sPackage: ")
  (when (yes-or-no-p (format "Remove package `%s'? " spec))
    (let* ((root (or (devbox-backend-find-root default-directory) default-directory))
           (out-buf (format "*devbox-output:%s*" (devbox-ui--project-tag root))))
      (devbox-backend-run-async
       (list "rm" spec) root out-buf
       (lambda (code _buf)
         (devbox-env-clear-cache)
         (if (zerop code)
             (message "Removed package `%s'" spec)
           (message "Failed to remove `%s' (exit %d); see %s" spec code out-buf))))
      (message "Removing package `%s' in background..." spec))))

(defun devbox-embark-update-package (spec)
  "Embark action: update Devbox package SPEC asynchronously."
  (interactive "sPackage: ")
  (let* ((root (or (devbox-backend-find-root default-directory) default-directory))
         (out-buf (format "*devbox-output:%s*" (devbox-ui--project-tag root))))
    (devbox-backend-run-async
     (list "update" spec) root out-buf
     (lambda (code _buf)
       (devbox-env-clear-cache)
       (if (zerop code)
           (message "Updated package `%s'" spec)
         (message "Failed to update `%s' (exit %d); see %s" spec code out-buf))))
    (message "Updating package `%s' in background..." spec)))

(defun devbox-embark-package-info (spec)
  "Embark action: display `devbox info' for SPEC."
  (interactive "sPackage: ")
  (let* ((root (or (devbox-backend-find-root default-directory) default-directory))
         (out (devbox-backend-run-sync (list "info" spec) root))
         (buf (get-buffer-create (format "*devbox-info:%s*" spec))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert out)
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buf)))

(defun devbox-embark-service-start (name)
  "Embark action: start Devbox service NAME."
  (interactive "sService: ")
  (devbox-ui-service-action "start" name))

(defun devbox-embark-service-stop (name)
  "Embark action: stop Devbox service NAME."
  (interactive "sService: ")
  (devbox-ui-service-action "stop" name))

(defun devbox-embark-service-restart (name)
  "Embark action: restart Devbox service NAME."
  (interactive "sService: ")
  (devbox-ui-service-action "restart" name))

(defvar-keymap devbox-embark-script-map
  :doc "Embark action keymap for `devbox-script' targets."
  "RET" #'devbox-embark-run-script
  "r" #'devbox-embark-run-script)

(defvar-keymap devbox-embark-package-map
  :doc "Embark action keymap for `devbox-package' targets."
  "i" #'devbox-embark-package-info
  "u" #'devbox-embark-update-package
  "d" #'devbox-embark-remove-package)

(defvar-keymap devbox-embark-service-map
  :doc "Embark action keymap for `devbox-service' targets."
  "s" #'devbox-embark-service-start
  "S" #'devbox-embark-service-stop
  "R" #'devbox-embark-service-restart)

(defvar embark-keymap-alist)
(defvar embark-general-map)
(with-eval-after-load 'embark
  (set-keymap-parent devbox-embark-script-map embark-general-map)
  (set-keymap-parent devbox-embark-package-map embark-general-map)
  (set-keymap-parent devbox-embark-service-map embark-general-map)
  (add-to-list 'embark-keymap-alist '(devbox-script . devbox-embark-script-map))
  (add-to-list 'embark-keymap-alist '(devbox-package . devbox-embark-package-map))
  (add-to-list 'embark-keymap-alist '(devbox-service . devbox-embark-service-map)))

;;;; Consult Integration (Optional)

(declare-function consult--read "consult")

;;;###autoload
(defun consult-devbox-scripts ()
  "Select and run a `devbox.json' script using Consult (or `completing-read')."
  (interactive)
  (let* ((scripts (devbox-backend-list-scripts default-directory))
         (table (devbox-integrations--script-completion-table scripts))
         (choice (if (fboundp 'consult--read)
                     (consult--read table
                                    :prompt "Devbox script: "
                                    :category 'devbox-script
                                    :require-match t
                                    :sort nil)
                   (completing-read "Devbox script: " table nil t))))
    (devbox-ui-run-script choice)))

;;;###autoload
(defvar devbox-consult-script-source
  `(:name "Devbox Scripts"
    :narrow ?x
    :category devbox-script
    :items ,(lambda ()
              (mapcar #'devbox-script-name (devbox-backend-list-scripts default-directory)))
    :action ,#'devbox-embark-run-script)
  "Consult buffer source for current project's Devbox scripts.")

(provide 'devbox-integrations)
;;; devbox-integrations.el ends here
