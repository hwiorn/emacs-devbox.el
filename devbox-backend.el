;;; devbox-backend.el --- CLI and devbox.json backend for emacs-devbox.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, processes, nix

;;; Commentary:
;; Backend layer for Jetify Devbox (`devbox.json', `devbox.lock', and
;; the `devbox' CLI).  Handles project root discovery, package/script/
;; service/global listing, and sync/async CLI execution.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

;;;; Customization

(defgroup devbox nil
  "Emacs interface for Jetify Devbox Nix environments."
  :group 'tools
  :prefix "devbox-")

(defcustom devbox-executable "devbox"
  "Path or name of the `devbox' executable."
  :type 'string
  :group 'devbox)

(defcustom devbox-environment "dev"
  "Default Devbox environment name passed via `--environment'."
  :type 'string
  :group 'devbox)

(defcustom devbox-enable-devsy-bridge t
  "Non-nil means offer to launch generated devcontainers with `emacs-devsy.el'.
Only activates when `devsy' is installed and loaded."
  :type 'boolean
  :group 'devbox)

(defcustom devbox-sync-timeout 5.0
  "Maximum seconds to wait for synchronous `devbox' CLI calls before aborting.
Prevents Emacs UI freezes when Nix evaluation or network access stalls."
  :type 'number
  :group 'devbox)

;;;; Data Structures

(cl-defstruct (devbox-package (:copier nil))
  "Normalized representation of a Devbox package."
  spec
  name
  (version "latest")
  (locked-version "")
  (scope 'project)
  (status "Installed"))

(cl-defstruct (devbox-script (:copier nil))
  "Normalized representation of a `devbox.json' shell script."
  name
  command)

(cl-defstruct (devbox-service (:copier nil))
  "Normalized representation of a Devbox `process-compose' service."
  name
  (status "Unknown"))

;;;; Project Root & JSON Parsing

(defun devbox-backend-available-p ()
  "Return non-nil if `devbox-executable' is found on `exec-path'."
  (and (executable-find devbox-executable) t))

(defun devbox-backend-find-root (&optional dir)
  "Locate directory containing `devbox.json' starting from DIR."
  (let* ((start (expand-file-name (or dir default-directory)))
         (root (locate-dominating-file start "devbox.json")))
    (when root (file-name-as-directory (expand-file-name root)))))

(defun devbox-backend--read-json-file (file)
  "Parse JSON FILE into an alist, returning nil if missing or invalid."
  (when (and file (file-exists-p file))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file)
          (json-parse-string (buffer-string)
                             :object-type 'alist
                             :array-type 'list
                             :null-object nil
                             :false-object nil))
      (json-error nil))))

(defun devbox-backend--split-pkg-spec (spec)
  "Split package SPEC like \"nodejs@22\" into `(NAME . VERSION)'."
  (if (string-match "\\`\\([^@]+\\)@\\(.+\\)\\'" spec)
      (cons (match-string 1 spec) (match-string 2 spec))
    (cons spec "latest")))

(defun devbox-backend-list-packages (&optional dir)
  "Return list of `devbox-package' structs for project at DIR."
  (let* ((root (or (devbox-backend-find-root dir)
                   (and dir (file-name-as-directory (expand-file-name dir)))))
         (cfg (and root (devbox-backend--read-json-file (expand-file-name "devbox.json" root))))
         (lock (and root (devbox-backend--read-json-file (expand-file-name "devbox.lock" root))))
         (lock-pkgs (and lock (alist-get 'packages lock)))
         (raw-pkgs (and cfg (alist-get 'packages cfg))))
    (cond
     ;; Array form: ["nodejs@22", "go@1.23"]
     ((and (listp raw-pkgs) (not (and (consp (car raw-pkgs)) (symbolp (caar raw-pkgs)))))
      (mapcar
       (lambda (spec)
         (let* ((pair (devbox-backend--split-pkg-spec spec))
                (lock-entry (alist-get (intern spec) lock-pkgs))
                (locked (and (listp lock-entry) (alist-get 'version lock-entry))))
           (make-devbox-package
            :spec spec
            :name (car pair)
            :version (cdr pair)
            :locked-version (or locked "")
            :scope 'project
            :status (if locked "Installed" "Declared"))))
       raw-pkgs))
     ;; Object form: { "nodejs": { "version": "22" } }
     ((listp raw-pkgs)
      (mapcar
       (lambda (entry)
         (let* ((name (symbol-name (car entry)))
                (val (cdr entry))
                (ver (cond ((stringp val) val)
                           ((listp val) (or (alist-get 'version val) "latest"))
                           (t "latest")))
                (spec (format "%s@%s" name ver))
                (lock-entry (alist-get (intern spec) lock-pkgs))
                (locked (and (listp lock-entry) (alist-get 'version lock-entry))))
           (make-devbox-package
            :spec spec
            :name name
            :version ver
            :locked-version (or locked "")
            :scope 'project
            :status (if locked "Installed" "Declared"))))
       raw-pkgs))
     (t nil))))

(defun devbox-backend-list-scripts (&optional dir)
  "Return list of `devbox-script' structs from `devbox.json' at DIR."
  (let* ((root (or (devbox-backend-find-root dir)
                   (and dir (file-name-as-directory (expand-file-name dir)))))
         (cfg (and root (devbox-backend--read-json-file (expand-file-name "devbox.json" root))))
         (shell (and cfg (alist-get 'shell cfg)))
         (scripts (and (listp shell) (alist-get 'scripts shell))))
    (when (listp scripts)
      (mapcar
       (lambda (entry)
         (let ((cmd (cdr entry)))
           (make-devbox-script
            :name (symbol-name (car entry))
            :command (cond
                      ((stringp cmd) cmd)
                      ((listp cmd) (mapconcat #'identity cmd " && "))
                      (t "")))))
       scripts))))

;;;; Process Execution (Timeout-Guarded Sync & Non-Blocking Async)

(defun devbox-backend-run-sync (args &optional dir allow-fail timeout)
  "Run `devbox' synchronously with ARGS in DIR and return stdout.
Aborts after TIMEOUT seconds (default `devbox-sync-timeout') to prevent
Emacs UI freezes.  If ALLOW-FAIL is nil and the command fails or times
out, signal `user-error'."
  (let* ((default-directory (or (and dir (file-name-as-directory (expand-file-name dir)))
                                default-directory))
         (limit (or timeout devbox-sync-timeout))
         (out-buf (generate-new-buffer " *devbox-sync-out*"))
         (err-buf (generate-new-buffer " *devbox-sync-err*"))
         (timed-out nil)
         (proc nil))
    (unwind-protect
        (progn
          (setq proc
                (make-process
                 :name "devbox-sync"
                 :buffer out-buf
                 :stderr err-buf
                 :command (cons devbox-executable args)
                 :connection-type 'pipe
                 :sentinel #'ignore
                 :noquery t))
          (let ((deadline (+ (float-time) limit)))
            (while (and (process-live-p proc) (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          (when (process-live-p proc)
            (setq timed-out t)
            (delete-process proc))
          (unless timed-out
            (while (accept-process-output proc 0.01)))
          (let ((status (and (not timed-out) (process-exit-status proc)))
                (stdout (with-current-buffer out-buf (buffer-string)))
                (stderr (string-trim (with-current-buffer err-buf (buffer-string)))))
            (cond
             ((and (not timed-out) (integerp status) (zerop status))
              stdout)
             (allow-fail nil)
             (timed-out
              (user-error "%s timed out after %.1fs: %s"
                          devbox-executable limit (mapconcat #'identity args " ")))
             (t
              (user-error "%s failed (exit %s): %s"
                          devbox-executable status
                          (if (string-empty-p stderr) (string-trim stdout) stderr))))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p out-buf) (kill-buffer out-buf))
      (when (buffer-live-p err-buf) (kill-buffer err-buf)))))

(defun devbox-backend-run-async-capture (args dir callback)
  "Run `devbox' asynchronously with ARGS in DIR and invoke CALLBACK.
CALLBACK receives `(EXIT-CODE STDOUT STDERR)'.  Never blocks the UI."
  (let ((default-directory (or (and dir (file-name-as-directory (expand-file-name dir)))
                               default-directory))
        (out-buf (generate-new-buffer " *devbox-async-out*"))
        (err-buf (generate-new-buffer " *devbox-async-err*")))
    (condition-case err
        (make-process
         :name "devbox-async"
         :buffer out-buf
         :stderr err-buf
         :command (cons devbox-executable args)
         :connection-type 'pipe
         :noquery t
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (let ((code (process-exit-status proc))
                   (stdout (if (buffer-live-p out-buf)
                               (with-current-buffer out-buf (buffer-string))
                             ""))
                   (stderr (if (buffer-live-p err-buf)
                               (with-current-buffer err-buf (buffer-string))
                             "")))
               (when (buffer-live-p out-buf) (kill-buffer out-buf))
               (when (buffer-live-p err-buf) (kill-buffer err-buf))
               (when callback
                 (funcall callback code stdout stderr))))))
      (error
       (when (buffer-live-p out-buf) (kill-buffer out-buf))
       (when (buffer-live-p err-buf) (kill-buffer err-buf))
       (when callback
         (funcall callback -1 "" (error-message-string err)))
       nil))))

(defun devbox-backend-run-async (args &optional dir buffer-name callback)
  "Run `devbox' asynchronously with ARGS in DIR inside BUFFER-NAME.
When CALLBACK is non-nil, call `(funcall CALLBACK exit-status buffer)' on exit."
  (let* ((default-directory (or (and dir (file-name-as-directory (expand-file-name dir)))
                                default-directory))
         (buf (get-buffer-create (or buffer-name "*devbox-output*"))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (unless (bobp) (insert "\n"))
        (insert (format "$ %s %s\n" devbox-executable (mapconcat #'identity args " ")))))
    (let ((proc (make-process
                 :name "devbox"
                 :buffer buf
                 :command (cons devbox-executable args)
                 :connection-type 'pipe
                 :noquery t)))
      (set-process-sentinel
       proc
       (lambda (process _event)
         (when (memq (process-status process) '(exit signal))
           (when callback
             (funcall callback (process-exit-status process) (process-buffer process))))))
      proc)))

;;;; Services & Global Parsers

(defun devbox-backend-parse-services (output)
  "Parse `devbox services ls' OUTPUT into a list of `devbox-service' structs."
  (let (res)
    (when (stringp output)
      (dolist (line (split-string output "\n" t))
        (let ((trimmed (string-trim line)))
          (when (string-match "\\`\\*?[ \t]*\\([A-Za-z0-9_.:-]+\\)[ \t]+\\(Running\\|Stopped\\|Completed\\|Failed\\|Unknown\\)\\b" trimmed)
            (push (make-devbox-service
                   :name (match-string 1 trimmed)
                   :status (match-string 2 trimmed))
                  res)))))
    (nreverse res)))

(defun devbox-backend-list-services (&optional dir)
  "List Devbox `process-compose' services for project at DIR."
  (if (not (devbox-backend-available-p))
      nil
    (let ((out (devbox-backend-run-sync '("services" "ls") dir t)))
      (devbox-backend-parse-services out))))

(defun devbox-backend-list-global-packages ()
  "Return list of `devbox-package' structs from `devbox global list'."
  (if (not (devbox-backend-available-p))
      nil
    (let ((out (devbox-backend-run-sync '("global" "list") nil t))
          res)
      (when (stringp out)
        (dolist (line (split-string out "\n" t))
          (let ((trimmed (string-trim line)))
            (when (string-match "\\`\\*?[ \t]*\\([A-Za-z0-9_.:+-]+\\(?:@[^ \t]+\\)?\\)\\'" trimmed)
              (let* ((spec (match-string 1 trimmed))
                     (pair (devbox-backend--split-pkg-spec spec)))
                (push (make-devbox-package
                       :spec spec
                       :name (car pair)
                       :version (cdr pair)
                       :scope 'global
                       :status "Global")
                      res))))))
      (nreverse res))))

(provide 'devbox-backend)
;;; devbox-backend.el ends here
