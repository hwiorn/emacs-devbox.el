;;; devbox-ui.el --- Dashboard UI and Transient menus for emacs-devbox.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>
;; Keywords: tools, processes, nix

;;; Commentary:
;; Pure built-in Emacs UI (`tabulated-list-mode' + `transient') for Jetify
;; Devbox projects.  Shares the same keyboard-first design language as
;; `emacs-devsy.el':
;; - Pinned top header-line with view tabs, project/env status, and a
;;   live command bar that auto-hides while a Transient menu is open.
;; - 4 views: 1:Packages, 2:Scripts, 3:Services, 4:Global.
;; - Dired-style multi-marking (`m', `d', `M-u', `M-U', `x').
;; - Optional bridge from `devbox generate devcontainer' to `emacs-devsy.el'.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'devbox-backend)
(require 'devbox-env)

;;;; Customization & Faces

(defcustom devbox-show-command-bar t
  "Non-nil means show a compact command bar in the `*devbox*' header-line.
Automatically hidden while a Transient menu is open."
  :type 'boolean
  :group 'devbox)

(defcustom devbox-shell-backend 'auto
  "Preferred terminal backend for `devbox shell' and `devbox services attach'."
  :type '(choice (const :tag "Auto (vterm -> eat -> ansi-term)" auto)
                 (const :tag "vterm" vterm)
                 (const :tag "eat" eat)
                 (const :tag "ansi-term" ansi-term))
  :group 'devbox)

(defface devbox-status-ok
  '((t :inherit success :weight bold))
  "Face for installed packages and running services."
  :group 'devbox)

(defface devbox-status-warn
  '((t :inherit warning :weight bold))
  "Face for declared/outdated packages."
  :group 'devbox)

(defface devbox-status-stopped
  '((t :inherit shadow))
  "Face for stopped services."
  :group 'devbox)

(defface devbox-active-tab
  '((t :inherit mode-line-emphasis :weight bold))
  "Face for the active tab in the dashboard header-line."
  :group 'devbox)

(defface devbox-command-bar-key
  '((t :inherit help-key-binding :weight bold))
  "Face for keybinding hints in the top command bar."
  :group 'devbox)

(defface devbox-mark-flag
  '((t :inherit error :weight bold))
  "Face for delete-flagged (`D') rows."
  :group 'devbox)

(defface devbox-mark-select
  '((t :inherit warning :weight bold))
  "Face for marked (`*') rows."
  :group 'devbox)

;;;; Buffer-Local State

(defvar-local devbox-ui--root nil
  "Devbox project root directory for this dashboard buffer.")

(defvar-local devbox-ui--view 'packages
  "Current dashboard view: `packages', `scripts', `services', or `global'.")

(defvar-local devbox-ui--marks nil
  "Alist mapping row ID string to mark character (`?*' or `?D').")

(defvar-local devbox-ui--items nil
  "Cached list of structs currently displayed in the dashboard.")

(defvar-local devbox-ui--refreshing-p nil
  "Non-nil while an asynchronous refresh is in progress.")

(defvar-local devbox-ui--refresh-gen 0
  "Monotonic counter used to discard stale async refresh responses.")

(defvar devbox-ui--transient-open-p nil
  "Non-nil while a Transient popup is currently active.")

;;;; Transient Auto-Hide Hooks

(defun devbox-ui--sync-all-header-lines ()
  "Refresh header-line in all live `devbox-mode' buffers."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'devbox-mode)
          (devbox-ui--update-header-line))))))

(defun devbox-ui--on-transient-setup ()
  "Hide the top command bar while a Transient menu is open."
  (setq devbox-ui--transient-open-p t)
  (devbox-ui--sync-all-header-lines))

(defun devbox-ui--on-transient-exit ()
  "Restore the top command bar after a Transient menu exits."
  (setq devbox-ui--transient-open-p nil)
  (devbox-ui--sync-all-header-lines))

(add-hook 'transient-setup-buffer-hook #'devbox-ui--on-transient-setup)
(add-hook 'transient-exit-hook #'devbox-ui--on-transient-exit)

;;;; Formatting & Header-Line

(defun devbox-ui--format-status (status)
  "Format package or service STATUS with indicator dot and face."
  (let ((down (downcase (or status "unknown"))))
    (cond
     ((string-match-p "install\\|run\\|global" down)
      (propertize (format "● %s" status) 'face 'devbox-status-ok))
     ((string-match-p "declar\\|outdat" down)
      (propertize (format "◐ %s" status) 'face 'devbox-status-warn))
     (t
      (propertize (format "○ %s" (or status "Stopped")) 'face 'devbox-status-stopped)))))

(defun devbox-ui--format-mark (id)
  "Return propertized mark string for row ID."
  (pcase (alist-get id devbox-ui--marks nil nil #'string=)
    (?D (propertize "D" 'face 'devbox-mark-flag))
    (?* (propertize "*" 'face 'devbox-mark-select))
    (_ " ")))

(defun devbox-ui--tab-label (key view title)
  "Format a header-line tab label with KEY, VIEW symbol, and TITLE."
  (let ((text (format "%s:%s" key title)))
    (if (eq devbox-ui--view view)
        (propertize (format "[%s]" text) 'face 'devbox-active-tab)
      (propertize text 'face 'shadow))))

(defun devbox-ui--command-bar-string ()
  "Build view-aware command bar string for the top header-line."
  (let ((hints
         (pcase devbox-ui--view
           ('packages
            '(("?" . "Menu") ("a" . "Add") ("u" . "Update") ("d/x" . "Rm/Exec")
              ("r" . "Run") ("s" . "Shell") ("e" . "ApplyEnv") ("g" . "Refresh")))
           ('scripts
            '(("?" . "Menu") ("RET" . "Run") ("o" . "devbox.json") ("g" . "Refresh")))
           ('services
            '(("?" . "Menu") ("RET" . "Start") ("S" . "Stop") ("R" . "Restart")
              ("U" . "Up(-b)") ("A" . "Attach") ("g" . "Refresh")))
           ('global
            '(("?" . "Menu") ("a" . "Add") ("u" . "Update") ("d/x" . "Rm/Exec") ("g" . "Refresh"))))))
    (mapconcat
     (lambda (pair)
       (concat (propertize (car pair) 'face 'devbox-command-bar-key)
               ":" (cdr pair)))
     hints "  ")))

(defun devbox-ui--update-header-line ()
  "Update `header-line-format' with tabs, project status, and command bar."
  (let* ((proj (if devbox-ui--root
                   (file-name-nondirectory (directory-file-name devbox-ui--root))
                 "none"))
         (env-state (if devbox-env--active-root "on" "off"))
         (tabs (mapconcat #'identity
                          (list (devbox-ui--tab-label "1" 'packages "Packages")
                                (devbox-ui--tab-label "2" 'scripts "Scripts")
                                (devbox-ui--tab-label "3" 'services "Services")
                                (devbox-ui--tab-label "4" 'global "Global"))
                          " "))
         (status (format "proj:%s  env:%s  buf-env:%s%s"
                         proj devbox-environment env-state
                         (if devbox-ui--refreshing-p "  [refreshing...]" "")))
         (show-bar (and devbox-show-command-bar (not devbox-ui--transient-open-p))))
    (setq header-line-format
          (if show-bar
              (format " %s  |  %s  |  %s" tabs status (devbox-ui--command-bar-string))
            (format " %s  |  %s" tabs status)))
    (force-mode-line-update)))

;;;; Table Rendering

(defun devbox-ui--columns-for-view (view)
  "Return `tabulated-list-format' vector for VIEW."
  (pcase view
    ('packages
     [("M" 2 nil)
      ("Package" 22 t)
      ("Version" 14 t)
      ("Locked" 16 t)
      ("Status" 14 t)])
    ('scripts
     [("M" 2 nil)
      ("Script" 20 t)
      ("Command" 60 t)])
    ('services
     [("M" 2 nil)
      ("Service" 24 t)
      ("Status" 16 t)])
    ('global
     [("M" 2 nil)
      ("Package" 24 t)
      ("Version" 16 t)
      ("Status" 14 t)])))

(defun devbox-ui--entries-for-view (view)
  "Fetch items and build `tabulated-list-entries' for VIEW."
  (pcase view
    ('packages
     (let ((items (devbox-backend-list-packages devbox-ui--root)))
       (setq devbox-ui--items items)
       (mapcar
        (lambda (pkg)
          (let ((spec (devbox-package-spec pkg)))
            (list spec
                  (vector (devbox-ui--format-mark spec)
                          (devbox-package-name pkg)
                          (devbox-package-version pkg)
                          (or (devbox-package-locked-version pkg) "-")
                          (devbox-ui--format-status (devbox-package-status pkg))))))
        items)))
    ('scripts
     (let ((items (devbox-backend-list-scripts devbox-ui--root)))
       (setq devbox-ui--items items)
       (mapcar
        (lambda (sc)
          (let ((name (devbox-script-name sc)))
            (list name
                  (vector (devbox-ui--format-mark name)
                          name
                          (devbox-script-command sc)))))
        items)))
    ('services
     (let ((items (devbox-backend-list-services devbox-ui--root)))
       (setq devbox-ui--items items)
       (mapcar
        (lambda (svc)
          (let ((name (devbox-service-name svc)))
            (list name
                  (vector (devbox-ui--format-mark name)
                          name
                          (devbox-ui--format-status (devbox-service-status svc))))))
        items)))
    ('global
     (let ((items (devbox-backend-list-global-packages)))
       (setq devbox-ui--items items)
       (mapcar
        (lambda (pkg)
          (let ((spec (devbox-package-spec pkg)))
            (list spec
                  (vector (devbox-ui--format-mark spec)
                          (devbox-package-name pkg)
                          (devbox-package-version pkg)
                          (devbox-ui--format-status (devbox-package-status pkg))))))
        items)))))

(defun devbox-ui-refresh-async ()
  "Refresh the current `*devbox*' dashboard view without blocking Emacs.
`packages' and `scripts' parse local JSON immediately; `services' and
`global' query the CLI asynchronously."
  (interactive)
  (if (memq devbox-ui--view '(packages scripts))
      (devbox-ui-refresh)
    (let* ((buf (current-buffer))
           (view devbox-ui--view)
           (root devbox-ui--root)
           (gen (cl-incf devbox-ui--refresh-gen))
           (args (if (eq view 'services) '("services" "ls") '("global" "list"))))
      (setq devbox-ui--refreshing-p t)
      (setq tabulated-list-format (devbox-ui--columns-for-view view))
      (tabulated-list-init-header)
      (devbox-ui--update-header-line)
      (if (not (devbox-backend-available-p))
          (progn
            (setq devbox-ui--refreshing-p nil
                  devbox-ui--items nil
                  tabulated-list-entries nil)
            (tabulated-list-print t)
            (devbox-ui--update-header-line))
        (devbox-backend-run-async-capture
         args root
         (lambda (code stdout _stderr)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (when (and (= devbox-ui--refresh-gen gen) (eq devbox-ui--view view))
                 (let* ((items
                         (when (zerop code)
                           (if (eq view 'services)
                               (devbox-backend-parse-services stdout)
                             (let (res)
                               (dolist (line (split-string stdout "\n" t))
                                 (let ((tr (string-trim line)))
                                   (when (string-match "\\`\\*?[ \t]*\\([A-Za-z0-9_.:+-]+\\(?:@[^ \t]+\\)?\\)\\'" tr)
                                     (let* ((spec (match-string 1 tr))
                                            (pair (devbox-backend--split-pkg-spec spec)))
                                       (push (make-devbox-package
                                              :spec spec :name (car pair)
                                              :version (cdr pair) :scope 'global :status "Global")
                                             res)))))
                               (nreverse res)))))
                        (rows
                         (if (eq view 'services)
                             (mapcar (lambda (svc)
                                       (let ((name (devbox-service-name svc)))
                                         (list name
                                               (vector (devbox-ui--format-mark name)
                                                       name
                                                       (devbox-ui--format-status (devbox-service-status svc))))))
                                     items)
                           (mapcar (lambda (pkg)
                                     (let ((spec (devbox-package-spec pkg)))
                                       (list spec
                                             (vector (devbox-ui--format-mark spec)
                                                     (devbox-package-name pkg)
                                                     (devbox-package-version pkg)
                                                     (devbox-ui--format-status (devbox-package-status pkg))))))
                                   items))))
                   (setq devbox-ui--refreshing-p nil
                         devbox-ui--items items
                         tabulated-list-entries rows)
                   (tabulated-list-print t)
                   (devbox-ui--update-header-line)))))))))))

(defun devbox-ui-refresh ()
  "Refresh the current `*devbox*' dashboard view synchronously."
  (interactive)
  (setq devbox-ui--refreshing-p nil)
  (setq tabulated-list-format (devbox-ui--columns-for-view devbox-ui--view))
  (setq tabulated-list-entries (devbox-ui--entries-for-view devbox-ui--view))
  (tabulated-list-init-header)
  (tabulated-list-print t)
  (devbox-ui--update-header-line))

(defun devbox-ui-switch-view (view)
  "Switch the `*devbox*' dashboard to VIEW asynchronously."
  (setq devbox-ui--view view)
  (setq devbox-ui--marks nil)
  (if noninteractive
      (devbox-ui-refresh)
    (devbox-ui-refresh-async)))

(defun devbox-ui-view-packages ()
  "Switch dashboard to Packages view."
  (interactive)
  (devbox-ui-switch-view 'packages))

(defun devbox-ui-view-scripts ()
  "Switch dashboard to Scripts view."
  (interactive)
  (devbox-ui-switch-view 'scripts))

(defun devbox-ui-view-services ()
  "Switch dashboard to Services view."
  (interactive)
  (devbox-ui-switch-view 'services))

(defun devbox-ui-view-global ()
  "Switch dashboard to Global packages view."
  (interactive)
  (devbox-ui-switch-view 'global))

(defun devbox-ui-next-view ()
  "Cycle to the next dashboard view."
  (interactive)
  (let* ((order '(packages scripts services global))
         (pos (or (cl-position devbox-ui--view order) 0))
         (next (nth (mod (1+ pos) (length order)) order)))
    (devbox-ui-switch-view next)))

;;;; Dired-Style Marking

(defun devbox-ui--set-mark (id char)
  "Set mark CHAR (`?*', `?D', or nil) on row ID."
  (if char
      (setf (alist-get id devbox-ui--marks nil nil #'string=) char)
    (setq devbox-ui--marks (assoc-delete-all id devbox-ui--marks #'string=))))

(defun devbox-ui--flagged-ids (char)
  "Return list of row IDs currently marked with CHAR."
  (let (res)
    (dolist (pair devbox-ui--marks)
      (when (eq (cdr pair) char)
        (push (car pair) res)))
    (nreverse res)))

(defun devbox-ui--redraw-marks ()
  "Redraw table marks without re-running CLI commands."
  (let ((line (line-number-at-pos)))
    (dolist (entry tabulated-list-entries)
      (aset (cadr entry) 0 (devbox-ui--format-mark (car entry))))
    (tabulated-list-print t)
    (goto-char (point-min))
    (forward-line (max 0 (1- line)))))

(defun devbox-ui-mark ()
  "Mark current row with `*' and advance."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (devbox-ui--set-mark id ?*)
    (devbox-ui--redraw-marks)
    (forward-line 1)))

(defun devbox-ui-flag-delete ()
  "Flag current row with `D' for removal and advance."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (devbox-ui--set-mark id ?D)
    (devbox-ui--redraw-marks)
    (forward-line 1)))

(defun devbox-ui-unmark ()
  "Unmark current row and advance."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (devbox-ui--set-mark id nil)
    (devbox-ui--redraw-marks)
    (forward-line 1)))

(defun devbox-ui-unmark-all ()
  "Clear all marks in the current dashboard."
  (interactive)
  (setq devbox-ui--marks nil)
  (devbox-ui--redraw-marks))

(defun devbox-ui-execute-marked ()
  "Execute flagged removals (`D') asynchronously in Packages or Global view."
  (interactive)
  (let ((to-rm (devbox-ui--flagged-ids ?D)))
    (unless to-rm
      (user-error "No flagged items to remove"))
    (unless (memq devbox-ui--view '(packages global))
      (user-error "Removal only applies to Packages or Global view"))
    (when (yes-or-no-p (format "Remove %d package(s) (%s)? "
                               (length to-rm) (string-join to-rm ", ")))
      (let ((args (if (eq devbox-ui--view 'global)
                      (append '("global" "rm") to-rm)
                    (append '("rm") to-rm))))
        (dolist (id to-rm)
          (devbox-ui--set-mark id nil))
        (devbox-ui--redraw-marks)
        (message "Removing %d package(s) in background..." (length to-rm))
        (let ((dash (current-buffer))
              (out-buf (format "*devbox-output:%s*" (devbox-ui--project-tag))))
          (devbox-backend-run-async
           args devbox-ui--root out-buf
           (lambda (code _buf)
             (devbox-env-clear-cache)
             (when (buffer-live-p dash)
               (with-current-buffer dash
                 (if noninteractive (devbox-ui-refresh) (devbox-ui-refresh-async))))
             (if (zerop code)
                 (message "Removed %d package(s)" (length to-rm))
               (message "Package removal failed (exit %d); see %s" code out-buf)))))))))

;;;; Actions

(defun devbox-ui-add-package (pkg)
  "Add Nix package PKG to the current project or global scope."
  (interactive "sPackage (e.g. nodejs@22, ripgrep@latest): ")
  (when (string-empty-p pkg)
    (user-error "Package name cannot be empty"))
  (let ((args (if (eq devbox-ui--view 'global)
                  (list "global" "add" pkg)
                (list "add" pkg)))
        (dash (current-buffer))
        (out-buf (format "*devbox-output:%s*" (devbox-ui--project-tag))))
    (devbox-backend-run-async
     args devbox-ui--root out-buf
     (lambda (code _buf)
       (devbox-env-clear-cache)
       (when (buffer-live-p dash)
         (with-current-buffer dash
           (if noninteractive (devbox-ui-refresh) (devbox-ui-refresh-async))))
       (if (zerop code)
           (message "Added package `%s'" pkg)
         (message "Failed to add `%s' (exit %d); see %s" pkg code out-buf))))
    (pop-to-buffer out-buf)))

(defun devbox-ui-update-packages ()
  "Run `devbox update' (or `devbox global update' on Global view)."
  (interactive)
  (let ((args (if (eq devbox-ui--view 'global) '("global" "update") '("update")))
        (dash (current-buffer))
        (out-buf (format "*devbox-output:%s*" (devbox-ui--project-tag))))
    (devbox-backend-run-async
     args devbox-ui--root out-buf
     (lambda (code _buf)
       (devbox-env-clear-cache)
       (when (buffer-live-p dash)
         (with-current-buffer dash
           (if noninteractive (devbox-ui-refresh) (devbox-ui-refresh-async))))
       (if (zerop code)
           (message "Updated Devbox packages")
         (message "Package update failed (exit %d); see %s" code out-buf))))
    (pop-to-buffer out-buf)))

(defun devbox-ui-search-package (query)
  "Search Nix packages matching QUERY via `devbox search'."
  (interactive "sSearch Nix packages: ")
  (let ((out (devbox-backend-run-sync (list "search" query) devbox-ui--root))
        (buf (get-buffer-create "*devbox-search*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert out)
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buf)))

(declare-function devbox-integrations--package-completion-table "devbox-integrations")
(declare-function devbox-integrations--script-completion-table "devbox-integrations")

(defun devbox-ui-package-info ()
  "Show `devbox info' for package at point or chosen with completion metadata."
  (interactive)
  (let* ((root (or devbox-ui--root (devbox-backend-find-root default-directory)))
         (pkgs (devbox-backend-list-packages root))
         (table (if (fboundp 'devbox-integrations--package-completion-table)
                    (devbox-integrations--package-completion-table pkgs)
                  (mapcar #'devbox-package-spec pkgs)))
         (spec (or (and (memq devbox-ui--view '(packages global))
                        (tabulated-list-get-id))
                   (completing-read "Package info: " table nil nil)))
         (out (devbox-backend-run-sync (list "info" spec) root))
         (buf (get-buffer-create (format "*devbox-info:%s*" spec))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert out)
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buf)))

(defun devbox-ui-run-script (&optional script-name)
  "Run `devbox run SCRIPT-NAME' in an async output buffer."
  (interactive)
  (let* ((root (or devbox-ui--root (devbox-backend-find-root default-directory)))
         (scripts (devbox-backend-list-scripts root))
         (table (if (fboundp 'devbox-integrations--script-completion-table)
                    (devbox-integrations--script-completion-table scripts)
                  (mapcar #'devbox-script-name scripts)))
         (chosen (or script-name
                     (and (eq devbox-ui--view 'scripts) (tabulated-list-get-id))
                     (completing-read "Run devbox script: " table nil nil)))
         (buf-name (format "*devbox-run:%s:%s*" (devbox-ui--project-tag root) chosen)))
    (devbox-backend-run-async (list "run" chosen) root buf-name)
    (pop-to-buffer buf-name)))

(defun devbox-ui-open-config ()
  "Open the current project's `devbox.json'."
  (interactive)
  (let ((file (expand-file-name "devbox.json" (or devbox-ui--root default-directory))))
    (find-file file)))

(defvar vterm-shell)
(defvar eat-buffer-name)

(defun devbox-ui--open-terminal-command (command buf-name)
  "Launch COMMAND inside a terminal buffer BUF-NAME using `devbox-shell-backend'."
  (let ((default-directory (or devbox-ui--root
                               (devbox-backend-find-root default-directory)
                               default-directory))
        (choice (pcase devbox-shell-backend
                  ('auto (cond ((fboundp 'vterm) 'vterm)
                               ((fboundp 'eat) 'eat)
                               (t 'ansi-term)))
                  (other other))))
    (pcase choice
      ('vterm (if (fboundp 'vterm)
                  (let ((vterm-shell command))
                    (funcall #'vterm buf-name))
                (user-error "Package `vterm' is not installed")))
      ('eat (if (fboundp 'eat)
                (let ((eat-buffer-name buf-name))
                  (funcall #'eat command))
              (user-error "Package `eat' is not installed")))
      (_ (ansi-term (or (executable-find "sh") "/bin/sh")
                    (string-trim buf-name "\\*" "\\*"))
         (process-send-string (get-buffer-process (current-buffer))
                              (concat command "\n"))))))

(defun devbox-ui-open-shell ()
  "Open an interactive `devbox shell' terminal scoped to the current project."
  (interactive)
  (devbox-ui--open-terminal-command
   (format "%s shell" (shell-quote-argument devbox-executable))
   (format "*devbox-shell:%s*" (devbox-ui--project-tag))))

(defun devbox-ui-services-up-background ()
  "Start all Devbox services in background (`devbox services up -b')."
  (interactive)
  (let* ((root (or devbox-ui--root (devbox-backend-find-root default-directory)))
         (dash (current-buffer))
         (out-buf (format "*devbox-services:%s*" (devbox-ui--project-tag root))))
    (devbox-backend-run-async
     '("services" "up" "-b") root out-buf
     (lambda (code _buf)
       (when (buffer-live-p dash)
         (with-current-buffer dash
           (if noninteractive (devbox-ui-refresh) (devbox-ui-refresh-async))))
       (unless (zerop code)
         (message "Devbox services up failed (exit %d); see %s" code out-buf))))
    (message "Starting Devbox services in background...")))

(defun devbox-ui-services-attach ()
  "Attach to the running `process-compose' TUI (`devbox services attach')."
  (interactive)
  (devbox-ui--open-terminal-command
   (format "%s services attach" (shell-quote-argument devbox-executable))
   (format "*devbox-services-tui:%s*" (devbox-ui--project-tag))))

(defun devbox-ui-service-action (action &optional service)
  "Run `devbox services ACTION [SERVICE]'."
  (let* ((root (or devbox-ui--root (devbox-backend-find-root default-directory)))
         (svc (or service (and (eq devbox-ui--view 'services) (tabulated-list-get-id))))
         (dash (current-buffer))
         (out-buf (format "*devbox-services:%s*" (devbox-ui--project-tag root)))
         (args (append (list "services" action) (when svc (list svc)))))
    (devbox-backend-run-async
     args root out-buf
     (lambda (code _buf)
       (when (buffer-live-p dash)
         (with-current-buffer dash
           (if noninteractive (devbox-ui-refresh) (devbox-ui-refresh-async))))
       (unless (zerop code)
         (message "Devbox service %s failed (exit %d); see %s" action code out-buf))))
    (message "Running `devbox %s'..." (mapconcat #'identity args " "))))

(defun devbox-ui-service-start ()
  "Start service at point (or all services)."
  (interactive)
  (devbox-ui-service-action "start"))

(defun devbox-ui-service-stop ()
  "Stop service at point (or all services)."
  (interactive)
  (devbox-ui-service-action "stop"))

(defun devbox-ui-service-restart ()
  "Restart service at point (or all services)."
  (interactive)
  (devbox-ui-service-action "restart"))

(defun devbox-ui-act-primary ()
  "Perform primary (`RET') action for the row at point."
  (interactive)
  (pcase devbox-ui--view
    ('packages (devbox-ui-package-info))
    ('scripts (devbox-ui-run-script))
    ('services (devbox-ui-service-start))
    ('global (devbox-ui-package-info))))

(defun devbox-ui-generate-devcontainer (&optional dir)
  "Generate `.devcontainer/' via `devbox generate devcontainer' in DIR.
When `devbox-enable-devsy-bridge' is non-nil and `emacs-devsy.el' is
loaded, optionally offer to open `devsy-up-transient'."
  (interactive)
  (let ((root (or dir devbox-ui--root default-directory)))
    (devbox-backend-run-sync '("generate" "devcontainer") root)
    (message "Generated .devcontainer/ in %s" root)
    (when (and devbox-enable-devsy-bridge
               (fboundp 'devsy-up-transient)
               (yes-or-no-p "Launch generated devcontainer remotely via emacs-devsy.el? "))
      (let ((default-directory root))
        (call-interactively #'devsy-up-transient)))))

(defun devbox-ui-toggle-command-bar ()
  "Toggle visibility of the top command bar in `*devbox*'."
  (interactive)
  (setq devbox-show-command-bar (not devbox-show-command-bar))
  (devbox-ui--sync-all-header-lines))

;;;; Transient Menu

;;;###autoload (autoload 'devbox-dispatch "devbox-ui" nil t)
(transient-define-prefix devbox-dispatch ()
  "Main Transient command hub for `emacs-devbox.el'."
  [["Packages & Global"
    ("a" "Add package" devbox-ui-add-package)
    ("u" "Update packages" devbox-ui-update-packages)
    ("/" "Search Nix packages" devbox-ui-search-package)
    ("i" "Package info" devbox-ui-package-info)
    ("x" "Remove flagged (D)" devbox-ui-execute-marked)]
   ["Scripts & Shell"
    ("r" "Run script" devbox-ui-run-script)
    ("s" "Open devbox shell" devbox-ui-open-shell)
    ("o" "Open devbox.json" devbox-ui-open-config)
    ("e" "Apply buffer-local env" devbox-env-apply)]
   ["Services (process-compose)"
    ("U" "Services up (-b)" devbox-ui-services-up-background)
    ("A" "Attach services TUI" devbox-ui-services-attach)
    ("t" "Start service" devbox-ui-service-start)
    ("S" "Stop service" devbox-ui-service-stop)
    ("R" "Restart service" devbox-ui-service-restart)]
   ["Generate & Views"
    ("E" "Generate .envrc (direnv)" devbox-env-generate-direnv)
    ("D" "Generate devcontainer (-> devsy)" devbox-ui-generate-devcontainer)
    ("1" "Packages" devbox-ui-view-packages)
    ("2" "Scripts" devbox-ui-view-scripts)
    ("3" "Services" devbox-ui-view-services)
    ("4" "Global" devbox-ui-view-global)
    ("b" "Toggle command bar" devbox-ui-toggle-command-bar)]])

;;;; Major Mode & Buffer

(defvar-keymap devbox-mode-map
  :doc "Keymap for `devbox-mode' dashboard."
  :parent tabulated-list-mode-map
  "RET" #'devbox-ui-act-primary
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
  "M-u" #'devbox-ui-unmark
  "M-U" #'devbox-ui-unmark-all
  "x" #'devbox-ui-execute-marked
  "1" #'devbox-ui-view-packages
  "2" #'devbox-ui-view-scripts
  "3" #'devbox-ui-view-services
  "4" #'devbox-ui-view-global
  "TAB" #'devbox-ui-next-view
  "g" #'devbox-ui-refresh-async
  "?" #'devbox-dispatch
  "q" #'quit-window)

(define-derived-mode devbox-mode tabulated-list-mode "Devbox"
  "Major mode for managing Jetify Devbox projects."
  (setq tabulated-list-padding 2)
  (hl-line-mode 1))

(defun devbox-ui--project-tag (&optional root)
  "Return a collision-resistant `parent/name' tag for Devbox project ROOT."
  (let* ((dir (directory-file-name
               (expand-file-name
                (or root devbox-ui--root (devbox-backend-find-root default-directory) default-directory))))
         (name (file-name-nondirectory dir))
         (parent-dir (directory-file-name (or (file-name-directory dir) "")))
         (parent (file-name-nondirectory parent-dir)))
    (if (and parent (not (string-empty-p parent)))
        (format "%s/%s" parent name)
      name)))

(defun devbox-ui--buffer-name-for-root (root)
  "Return dedicated dashboard buffer name `*devbox:<project>*' for ROOT."
  (format "*devbox:%s*" (devbox-ui--project-tag root)))

(defun devbox-ui--ensure-buffer (&optional dir)
  "Return a dedicated `*devbox:<project>*' dashboard buffer for DIR.
Multiple Devbox projects can stay open concurrently without clobbering
each other's state or output buffers."
  (let* ((root (or (devbox-backend-find-root dir)
                   (file-name-as-directory (expand-file-name (or dir default-directory)))))
         (buf (get-buffer-create (devbox-ui--buffer-name-for-root root))))
    (with-current-buffer buf
      (unless (derived-mode-p 'devbox-mode)
        (devbox-mode))
      (setq devbox-ui--root root)
      (setq default-directory root))
    buf))

(provide 'devbox-ui)
;;; devbox-ui.el ends here
