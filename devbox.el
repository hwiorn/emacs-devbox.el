;;; devbox.el --- Emacs interface for Jetify Devbox Nix environments -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee

;; Author: Tim Lee <hwiorn@gmail.com>
;; Maintainer: Tim Lee <hwiorn@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, processes, nix, environment
;; URL: https://github.com/hwiorn/emacs-devbox.el
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:
;; `emacs-devbox.el' provides a pure built-in Emacs interface for Jetify
;; Devbox (Nix-based per-project isolated shells, packages, scripts, and
;; `process-compose' services):
;;
;; - Built-in buffer-local environment injection (`devbox-env-mode' /
;;   `devbox-global-env-mode') via `devbox shellenv' with zero required
;;   external dependencies, plus optional `.envrc' / `envrc.el' interop.
;; - Multi-view Emacs dashboard (`M-x devbox') with a pinned top command
;;   bar (auto-hidden when Transient is open) across 4 views:
;;   `1:Packages', `2:Scripts', `3:Services', `4:Global'.
;; - Optional bridge from `devbox generate devcontainer' to `emacs-devsy.el'
;;   when `devsy' is installed.
;; - Optional Evil, Consult, Embark, Marginalia, vterm, and eat support.

;;; Code:

(require 'devbox-backend)
(require 'devbox-env)
(require 'devbox-ui)
(require 'devbox-integrations)

;;;; Top-Level Interactive Commands

;;;###autoload
(defun devbox (&optional dir)
  "Open the `*devbox*' dashboard for the Devbox project at DIR."
  (interactive)
  (let ((buf (devbox-ui--ensure-buffer dir)))
    (pop-to-buffer buf)
    (if noninteractive
        (devbox-ui-refresh)
      (devbox-ui-refresh-async))))

;;;###autoload
(defun devbox-init (&optional dir)
  "Initialize a new Devbox project in DIR via `devbox init'."
  (interactive)
  (let ((target (or dir default-directory)))
    (devbox-backend-run-sync '("init") target)
    (message "Initialized devbox.json in %s" target)
    (devbox target)))

;;;###autoload
(defun devbox-run ()
  "Select and execute a script from `devbox.json'."
  (interactive)
  (call-interactively #'consult-devbox-scripts))

;;;###autoload
(defun devbox-shell ()
  "Open an interactive `devbox shell' terminal."
  (interactive)
  (devbox-ui-open-shell))

(provide 'devbox)
;;; devbox.el ends here
