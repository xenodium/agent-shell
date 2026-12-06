;;; agent-shell-update-tests.el --- Tests for agent-shell-update -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-update)

;;; Code:

(defvar agent-shell-update-tests--command nil
  "Update command for the configs in `agent-shell-update-agent' tests.")

(ert-deftest agent-shell-update-agent-test ()
  "Test `agent-shell-update-agent' runs the config's update command."
  (dolist (case '(;; Output without a trailing newline.
                  ("printf output" . "output\n\nUpdated. Restart running shells to use it.\n")
                  ("printf output; exit 1" . "output\n\nUpdate failed (exit 1).\n")
                  ("true" . "Updated. Restart running shells to use it.\n")))
    (let ((agent-shell-update-tests--command (list "sh" "-c" (car case)))
          (config (agent-shell-make-agent-config
                   :mode-line-name "Test"
                   :update-command (lambda () agent-shell-update-tests--command)))
          (popped nil))
      (cl-letf (((symbol-function 'agent-shell--current-shell) #'ignore)
                ((symbol-function 'agent-shell-select-config)
                 (lambda (&rest _) config))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'pop-to-buffer)
                 (lambda (buffer &rest _) (setq popped buffer))))
        (let ((process (agent-shell-update-agent)))
          (unwind-protect
              (progn
                (while (accept-process-output process 1))
                (should (eq popped (process-buffer process)))
                (should (equal (with-current-buffer (process-buffer process)
                                 (buffer-string))
                               (cdr case))))
            (kill-buffer (process-buffer process))))))))

(ert-deftest agent-shell-update-agent-colors-output-test ()
  "Test `agent-shell-update-agent' asks for and renders colored output."
  (let ((agent-shell-update-tests--command
         '("sh" "-c" "printf \"$FORCE_COLOR \\033[31mred\\033[0m\\n\""))
        (config (agent-shell-make-agent-config
                 :mode-line-name "Test"
                 :update-command (lambda () agent-shell-update-tests--command))))
    (cl-letf (((symbol-function 'agent-shell--current-shell) #'ignore)
              ((symbol-function 'agent-shell-select-config)
               (lambda (&rest _) config))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (let ((process (agent-shell-update-agent)))
        (unwind-protect
            (with-current-buffer (process-buffer process)
              (while (accept-process-output process 1))
              (goto-char (point-min))
              (should (search-forward "1 red" nil t))
              (should (get-text-property (1- (point)) 'font-lock-face))
              (should-not (search-forward "\e[" nil t)))
          (kill-buffer (process-buffer process)))))))

(ert-deftest agent-shell-update-agent-prefers-current-config-test ()
  "Test a shell started with an older config uses the current one."
  (with-temp-buffer
    (setq-local agent-shell--state
                (agent-shell--make-state
                 :agent-config (agent-shell-make-agent-config
                                :identifier 'test
                                :mode-line-name "Test")))
    (let ((shell-buffer (current-buffer))
          (agent-shell-agent-configs
           (list (agent-shell-make-agent-config
                  :identifier 'test
                  :mode-line-name "Test"
                  :update-command (lambda () (user-error "From current config"))))))
      (cl-letf (((symbol-function 'agent-shell--current-shell)
                 (lambda () shell-buffer)))
        (should (equal (cadr (should-error (agent-shell-update-agent)
                                           :type 'user-error))
                       "From current config"))))))

(ert-deftest agent-shell-update-agent-without-command-test ()
  "Test `agent-shell-update-agent' without an update command."
  (cl-letf (((symbol-function 'agent-shell--current-shell) #'ignore)
            ((symbol-function 'agent-shell-select-config)
             (lambda (&rest _)
               (agent-shell-make-agent-config :mode-line-name "Test"))))
    (should (equal (cadr (should-error (agent-shell-update-agent)
                                       :type 'user-error))
                   "agent-shell has no update command for Test, update it the way you installed it"))))

(provide 'agent-shell-update-tests)
;;; agent-shell-update-tests.el ends here
