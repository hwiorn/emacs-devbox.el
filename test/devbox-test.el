;;; devbox-test.el --- ERT tests for emacs-devbox.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Lee
;; Author: Tim Lee <hwiorn@gmail.com>

;;; Commentary:
;; Unit and integration tests for devbox-backend, devbox-env, devbox-ui,
;; devbox-integrations, and devbox entrypoints.

;;; Code:

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'devbox)

;;;; Fixtures

(defconst devbox-test--sample-json
  "{\"packages\":[\"nodejs@22\",\"go@1.23\",\"jq@latest\"],\"env\":{\"APP_ENV\":\"dev\"},\"shell\":{\"init_hook\":[\"echo ready\"],\"scripts\":{\"dev\":\"npm run dev\",\"test\":[\"go test ./...\",\"npm test\"]}}}"
  "Sample `devbox.json' content.")

(defconst devbox-test--sample-lock
  "{\"lockfile_version\":\"1\",\"packages\":{\"nodejs@22\":{\"version\":\"22.11.0\"},\"go@1.23\":{\"version\":\"1.23.3\"}}}"
  "Sample `devbox.lock' content.")

(defconst devbox-test--sample-services-output
  "Services in devbox.json:\n* postgres  Running\n* redis     Stopped\n"
  "Sample `devbox services ls' output.")

;;;; Config & Lockfile Parsing Tests

(ert-deftest devbox-test-parse-config-and-lock ()
  "Verify parsing of `devbox.json' packages, scripts, env, and `devbox.lock'."
  (let ((tmp (make-temp-file "devbox-proj-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "devbox.json" tmp)
            (insert devbox-test--sample-json))
          (with-temp-file (expand-file-name "devbox.lock" tmp)
            (insert devbox-test--sample-lock))
          (should (equal (devbox-backend-find-root tmp) (file-name-as-directory tmp)))
          (let ((pkgs (devbox-backend-list-packages tmp))
                (scripts (devbox-backend-list-scripts tmp)))
            (should (= (length pkgs) 3))
            (let ((node (cl-find "nodejs" pkgs :key #'devbox-package-name :test #'string=))
                  (jq (cl-find "jq" pkgs :key #'devbox-package-name :test #'string=)))
              (should node)
              (should (equal (devbox-package-version node) "22"))
              (should (equal (devbox-package-locked-version node) "22.11.0"))
              (should jq)
              (should (equal (devbox-package-version jq) "latest")))
            (should (= (length scripts) 2))
            (should (cl-find "dev" scripts :key #'devbox-script-name :test #'string=))
            (should (cl-find "test" scripts :key #'devbox-script-name :test #'string=))))
      (delete-directory tmp t))))

(ert-deftest devbox-test-parse-services-list ()
  "Verify parsing of `devbox services ls' output."
  (let ((svcs (devbox-backend-parse-services devbox-test--sample-services-output)))
    (should (= (length svcs) 2))
    (should (equal (devbox-service-name (car svcs)) "postgres"))
    (should (equal (devbox-service-status (car svcs)) "Running"))
    (should (equal (devbox-service-name (cadr svcs)) "redis"))
    (should (equal (devbox-service-status (cadr svcs)) "Stopped"))))

;;;; Buffer-Local Environment Injection Tests

(ert-deftest devbox-test-parse-shellenv-and-buffer-local-apply ()
  "Verify `devbox shellenv' parsing and buffer-local `exec-path' / `process-environment'."
  (let* ((env-text "export PATH=\"/nix/store/demo/bin:/usr/bin\"\nexport APP_ENV=\"dev\"\nexport EMPTY=''\n")
         (pairs (devbox-env-parse-shellenv env-text)))
    (should (equal (alist-get "PATH" pairs nil nil #'string=) "/nix/store/demo/bin:/usr/bin"))
    (should (equal (alist-get "APP_ENV" pairs nil nil #'string=) "dev"))
    (with-temp-buffer
      (let ((orig-global-path exec-path))
        (devbox-env--apply-pairs pairs)
        (should (local-variable-p 'process-environment))
        (should (local-variable-p 'exec-path))
        (should (equal (getenv "APP_ENV") "dev"))
        (should (member "/nix/store/demo/bin" exec-path))
        ;; Global exec-path remains untouched
        (should (equal (default-value 'exec-path) orig-global-path))))))

;;;; UI Dashboard, Command Bar & Marking Tests

(ert-deftest devbox-test-ui-dashboard-command-bar-and-marks ()
  "Verify `*devbox*' dashboard rendering, command bar auto-hide, and mark preservation."
  (let ((tmp (make-temp-file "devbox-ui-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "devbox.json" tmp)
            (insert devbox-test--sample-json))
          (with-temp-file (expand-file-name "devbox.lock" tmp)
            (insert devbox-test--sample-lock))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
            (let ((buf (devbox-ui--ensure-buffer tmp)))
              (unwind-protect
                  (with-current-buffer buf
                    (devbox-ui-refresh)
                    ;; Top command bar shown when transient is closed
                    (let ((devbox-show-command-bar t)
                          (devbox-ui--transient-open-p nil))
                      (devbox-ui--update-header-line)
                      (should (string-match-p "\\?:Menu" header-line-format)))
                    ;; Auto-hidden when transient is open
                    (let ((devbox-show-command-bar t)
                          (devbox-ui--transient-open-p t))
                      (devbox-ui--update-header-line)
                      (should-not (string-match-p "\\?:Menu" header-line-format)))
                    ;; Flagging & declining preserves marks
                    (goto-char (point-min))
                    (devbox-ui-flag-delete)
                    (should (= (length (devbox-ui--flagged-ids ?D)) 1))
                    (devbox-ui-execute-marked)
                    (should (= (length (devbox-ui--flagged-ids ?D)) 1)))
                (when (buffer-live-p buf) (kill-buffer buf))))))
      (delete-directory tmp t))))

;;;; Optional devsy.el Bridge & Integrations Tests

(ert-deftest devbox-test-optional-devsy-bridge ()
  "Verify `devbox-generate-devcontainer' works standalone even when `devsy' is absent."
  (let ((called-args nil))
    (cl-letf (((symbol-function 'devbox-backend-run-sync)
               (lambda (args &optional _dir _allow)
                 (setq called-args args)
                 "Generated .devcontainer/devcontainer.json")))
      (let ((devbox-enable-devsy-bridge nil))
        (devbox-ui-generate-devcontainer "/tmp")
        (should (equal called-args '("generate" "devcontainer")))))))

(ert-deftest devbox-test-embark-actions-and-metadata ()
  "Verify Embark actions are interactive and completion metadata exposes categories."
  (dolist (fn '(devbox-embark-run-script
                devbox-embark-remove-package
                devbox-embark-update-package
                devbox-embark-package-info
                devbox-embark-service-start
                devbox-embark-service-stop
                devbox-embark-service-restart))
    (should (commandp fn)))
  (let* ((scripts (list (make-devbox-script :name "dev" :command "npm run dev")))
         (table (devbox-integrations--script-completion-table scripts))
         (meta (funcall table "" nil 'metadata)))
    (should (eq (alist-get 'category (cdr meta)) 'devbox-script))
    (should (functionp (alist-get 'annotation-function (cdr meta))))))

(ert-deftest devbox-test-sync-timeout-prevents-freeze ()
  "Verify `devbox-backend-run-sync' aborts stalled commands after timeout."
  (let ((devbox-executable "sleep")
        (start (float-time)))
    (should-error
     (devbox-backend-run-sync '("5") nil nil 0.2)
     :type 'user-error)
    (should (< (- (float-time) start) 2.0))))

(ert-deftest devbox-test-async-env-apply-nonblocking ()
  "Verify `devbox-env-apply-async' applies env asynchronously to project buffers."
  (let ((tmp (make-temp-file "devbox-async-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "devbox.json" tmp)
            (insert devbox-test--sample-json))
          (devbox-env-clear-cache)
          (cl-letf (((symbol-function 'devbox-backend-run-async-capture)
                     (lambda (_args _dir cb)
                       (funcall cb 0 "export APP_ASYNC=\"yes\"\nexport PATH=\"/nix/demo/bin:/usr/bin\"\n" ""))))
            (with-temp-buffer
              (setq default-directory (file-name-as-directory tmp))
              (setq devbox-env-mode t)
              (devbox-env-apply-async t)
              (should (equal (getenv "APP_ASYNC") "yes"))
              (should (member "/nix/demo/bin" exec-path)))))
      (delete-directory tmp t))))

(ert-deftest devbox-test-sync-output-has-no-sentinel-noise ()
  "Verify `devbox-backend-run-sync' returns clean stdout without sentinel text."
  (let* ((devbox-executable "sh")
         (out (devbox-backend-run-sync '("-c" "printf 'export FOO=bar\\n'") nil nil 2.0)))
    (should (equal out "export FOO=bar\n"))
    (should (equal (alist-get "FOO" (devbox-env-parse-shellenv out) nil nil #'string=) "bar"))))

(ert-deftest devbox-test-async-services-refresh-nonblocking ()
  "Verify `devbox-ui-refresh-async' populates Services view asynchronously."
  (cl-letf (((symbol-function 'devbox-backend-available-p) (lambda () t))
            ((symbol-function 'devbox-backend-run-async-capture)
             (lambda (_args _dir cb)
               (funcall cb 0 devbox-test--sample-services-output ""))))
    (let ((buf (devbox-ui--ensure-buffer "/tmp")))
      (unwind-protect
          (with-current-buffer buf
            (setq devbox-ui--view 'services)
            (devbox-ui-refresh-async)
            (should-not devbox-ui--refreshing-p)
            (should (= (length tabulated-list-entries) 2)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest devbox-test-multi-project-dashboard-and-env-isolation ()
  "Verify two concurrent Devbox projects keep independent dashboards and envs."
  (let ((dir-a (make-temp-file "devbox-proj-a-" t))
        (dir-b (make-temp-file "devbox-proj-b-" t)))
    (unwind-protect
        (let ((buf-a (devbox-ui--ensure-buffer dir-a))
              (buf-b (devbox-ui--ensure-buffer dir-b)))
          (unwind-protect
              (progn
                (should-not (eq buf-a buf-b))
                (should (equal (buffer-local-value 'devbox-ui--root buf-a)
                               (file-name-as-directory dir-a)))
                (should (equal (buffer-local-value 'devbox-ui--root buf-b)
                               (file-name-as-directory dir-b)))
                (with-current-buffer buf-a
                  (devbox-env--apply-pairs '(("PROJ_TAG" . "A") ("PATH" . "/nix/a/bin:/usr/bin"))))
                (with-current-buffer buf-b
                  (devbox-env--apply-pairs '(("PROJ_TAG" . "B") ("PATH" . "/nix/b/bin:/usr/bin"))))
                (with-current-buffer buf-a
                  (should (equal (getenv "PROJ_TAG") "A"))
                  (should (member "/nix/a/bin" exec-path))
                  (should-not (member "/nix/b/bin" exec-path)))
                (with-current-buffer buf-b
                  (should (equal (getenv "PROJ_TAG") "B"))
                  (should (member "/nix/b/bin" exec-path))
                  (should-not (member "/nix/a/bin" exec-path))))
            (when (buffer-live-p buf-a) (kill-buffer buf-a))
            (when (buffer-live-p buf-b) (kill-buffer buf-b))))
      (delete-directory dir-a t)
      (delete-directory dir-b t))))

(provide 'devbox-test)
;;; devbox-test.el ends here
