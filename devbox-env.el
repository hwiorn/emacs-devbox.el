;;; devbox-env.el --- Buffer-local Devbox environment injection -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, processes, environment

;;; Commentary:
;; Pure built-in buffer-local environment injection for Jetify Devbox
;; projects (`devbox shellenv').  Applies `process-environment' and
;; `exec-path' strictly buffer-locally so multiple projects with
;; conflicting toolchains coexist cleanly in the same Emacs session.
;; Also supports generating `.envrc' (`devbox generate direnv') for users
;; who prefer `direnv' / `envrc.el'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'devbox-backend)

;;;; Customization

(defcustom devbox-env-pure nil
  "Non-nil means pass `--pure' to `devbox shellenv'."
  :type 'boolean
  :group 'devbox)

(defcustom devbox-env-cache-ttl 30
  "Seconds to cache `devbox shellenv' output per project root."
  :type 'integer
  :group 'devbox)

(defcustom devbox-env-async t
  "Non-nil means `devbox-env-mode' evaluates `devbox shellenv' asynchronously.
Prevents Emacs UI freezes when opening files in cold Devbox projects."
  :type 'boolean
  :group 'devbox)

;;;; Cache & Parser

(defvar devbox-env--cache (make-hash-table :test 'equal)
  "Cache mapping project root directory to `(TIMESTAMP . ENV-ALIST)'.")

(defun devbox-env-clear-cache ()
  "Clear cached `devbox shellenv' results."
  (interactive)
  (clrhash devbox-env--cache))

(defun devbox-env--unquote (val)
  "Remove surrounding single or double quotes from shell value VAL."
  (let ((s (string-trim val)))
    (cond
     ((and (>= (length s) 2) (eq (aref s 0) ?\") (eq (aref s (1- (length s))) ?\"))
      (replace-regexp-in-string "\\\\\"\\|\\\\\\$"
                                (lambda (m) (substring m 1))
                                (substring s 1 -1)))
     ((and (>= (length s) 2) (eq (aref s 0) ?') (eq (aref s (1- (length s))) ?'))
      (substring s 1 -1))
     (t s))))

(defun devbox-env-parse-shellenv (text)
  "Parse `export KEY=VALUE' lines from `devbox shellenv' TEXT into an alist."
  (let (pairs)
    (when (stringp text)
      (dolist (line (split-string text "\n" t))
        (let ((trimmed (string-trim line)))
          (when (string-match "\\`export[ \t]+\\([A-Za-z_][A-Za-z0-9_]*\\)=\\(.*\\);?\\'" trimmed)
            (let* ((key (match-string 1 trimmed))
                   (raw (string-remove-suffix ";" (match-string 2 trimmed)))
                   (val (devbox-env--unquote raw)))
              (setf (alist-get key pairs nil nil #'string=) val))))))
    pairs))

(defun devbox-env-fetch-pairs (root &optional force)
  "Fetch environment alist for Devbox project ROOT via `devbox shellenv'.
When FORCE is non-nil, bypass `devbox-env--cache'."
  (let* ((cached (and (not force) (gethash root devbox-env--cache)))
         (now (float-time)))
    (if (and cached (< (- now (car cached)) devbox-env-cache-ttl))
        (cdr cached)
      (let* ((args (append (list "shellenv" "--config" root "--environment" devbox-environment)
                           (when devbox-env-pure (list "--pure"))))
             (out (devbox-backend-run-sync args root t))
             (pairs (devbox-env-parse-shellenv out)))
        (when pairs
          (puthash root (cons now pairs) devbox-env--cache))
        pairs))))

;;;; Buffer-Local Application

(defvar-local devbox-env--active-root nil
  "Devbox project root currently applied to this buffer, or nil.")

(defun devbox-env--apply-pairs (pairs)
  "Apply PAIRS alist to buffer-local `process-environment' and `exec-path'."
  (let ((env (copy-sequence (default-value 'process-environment))))
    (dolist (pair pairs)
      (let ((key (car pair))
            (val (cdr pair)))
        (setq env (cons (format "%s=%s" key val)
                        (cl-remove-if (lambda (e) (string-prefix-p (concat key "=") e)) env)))))
    (setq-local process-environment env)
    (when-let* ((path-val (alist-get "PATH" pairs nil nil #'string=)))
      (setq-local exec-path
                  (append (split-string path-val path-separator t)
                          (list exec-directory))))))

(defvar devbox-env--inflight (make-hash-table :test 'equal)
  "Tracks in-flight async `devbox shellenv' requests per project root.")

(defvar devbox-env-mode)

(defun devbox-env--apply-to-project-buffers (root pairs)
  "Apply PAIRS to all live buffers under Devbox project ROOT."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and devbox-env-mode
                   default-directory
                   (string-prefix-p root (expand-file-name default-directory)))
          (devbox-env--apply-pairs pairs)
          (setq devbox-env--active-root root))))))

(defun devbox-env-apply-async (&optional force)
  "Apply the current project's Devbox environment asynchronously.
Uses cached pairs immediately when fresh; otherwise fetches `devbox
shellenv' in the background without blocking `find-file'.  With prefix
arg FORCE, bypass the cache."
  (interactive "P")
  (when-let* ((root (devbox-backend-find-root default-directory)))
    (let* ((cached (and (not force) (gethash root devbox-env--cache)))
           (fresh (and cached (< (- (float-time) (car cached)) devbox-env-cache-ttl))))
      (if fresh
          (progn
            (devbox-env--apply-pairs (cdr cached))
            (setq devbox-env--active-root root))
        (unless (gethash root devbox-env--inflight)
          (puthash root t devbox-env--inflight)
          (let ((args (append (list "shellenv" "--config" root "--environment" devbox-environment)
                              (when devbox-env-pure (list "--pure")))))
            (devbox-backend-run-async-capture
             args root
             (lambda (code stdout _stderr)
               (remhash root devbox-env--inflight)
               (when (zerop code)
                 (let ((pairs (devbox-env-parse-shellenv stdout)))
                   (when pairs
                     (puthash root (cons (float-time) pairs) devbox-env--cache)
                     (devbox-env--apply-to-project-buffers root pairs))))))))))))

;;;###autoload
(defun devbox-env-apply (&optional force)
  "Apply the current project's Devbox environment buffer-locally.
With prefix arg FORCE, bypass the shellenv cache."
  (interactive "P")
  (if devbox-env-async
      (devbox-env-apply-async force)
    (when-let* ((root (devbox-backend-find-root default-directory))
                (pairs (devbox-env-fetch-pairs root force)))
      (devbox-env--apply-pairs pairs)
      (setq devbox-env--active-root root)
      (message "Applied Devbox environment from %s" root))))

(defun devbox-env-reset ()
  "Restore default `process-environment' and `exec-path' in current buffer."
  (interactive)
  (kill-local-variable 'process-environment)
  (kill-local-variable 'exec-path)
  (setq devbox-env--active-root nil))

;;;###autoload
(define-minor-mode devbox-env-mode
  "Buffer-local minor mode that injects the project's Devbox environment."
  :lighter (:eval (if devbox-env--active-root " Devbox" ""))
  :group 'devbox
  (if devbox-env-mode
      (when (and (not (file-remote-p default-directory))
                 (devbox-backend-available-p)
                 (devbox-backend-find-root default-directory))
        (devbox-env-apply))
    (devbox-env-reset)))

(defun devbox-env--maybe-enable ()
  "Enable `devbox-env-mode' in buffers belonging to a Devbox project."
  (when (and (not (minibufferp))
             (not (file-remote-p default-directory))
             (devbox-backend-find-root default-directory))
    (devbox-env-mode 1)))

;;;###autoload
(define-globalized-minor-mode devbox-global-env-mode
  devbox-env-mode devbox-env--maybe-enable
  :group 'devbox)

;;;###autoload
(defun devbox-env-generate-direnv (&optional dir)
  "Generate `.envrc' in DIR using `devbox generate direnv' for `envrc.el' users."
  (interactive)
  (let ((root (or (devbox-backend-find-root dir) default-directory)))
    (devbox-backend-run-sync '("generate" "direnv") root)
    (when (fboundp 'envrc-reload)
      (ignore-errors (funcall #'envrc-reload)))
    (message "Generated .envrc in %s" root)))

(provide 'devbox-env)
;;; devbox-env.el ends here
