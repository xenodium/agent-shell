;;; agent-shell-command-code-tests.el --- Tests for agent-shell-command-code -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-command-code)

;;; Code:

(ert-deftest agent-shell-command-code-make-agent-config-identifier-test ()
  "Test that Command Code config is identified as command-code."
  (should (eq (map-elt (agent-shell-command-code-make-agent-config) :identifier)
              'command-code)))

(ert-deftest agent-shell-command-code-config-no-authentication-test ()
  "Test that Command Code config needs no authentication request."
  (should (null (map-elt (agent-shell-command-code-make-agent-config)
                         :needs-authentication))))

(ert-deftest agent-shell-command-code-default-config-options-test ()
  "Test that Command Code config exposes default config options."
  (let ((default-config-options-fn
         (map-elt (agent-shell-command-code-make-agent-config) :default-config-options)))

    (let ((agent-shell-command-code-default-config-options nil))
      (should (null (funcall default-config-options-fn))))

    (let ((agent-shell-command-code-default-config-options
           '(("mode" . "plan"))))
      (should (equal (funcall default-config-options-fn)
                     '(("mode" . "plan")))))))

(ert-deftest agent-shell-command-code-default-model-id-test ()
  "Test that Command Code config exposes default model id."
  (let ((default-model-id-fn
         (map-elt (agent-shell-command-code-make-agent-config) :default-model-id)))

    (let ((agent-shell-command-code-default-model-id nil))
      (should (null (funcall default-model-id-fn))))

    (let ((agent-shell-command-code-default-model-id "deepseek-v4-pro"))
      (should (string= (funcall default-model-id-fn) "deepseek-v4-pro")))

    (let ((agent-shell-command-code-default-model-id
           (lambda () "qwen4-max")))
      (should (string= (funcall default-model-id-fn) "qwen4-max")))))

(ert-deftest agent-shell-command-code-default-session-mode-id-test ()
  "Test that Command Code config exposes default session mode id."
  (let ((default-session-mode-id-fn
         (map-elt (agent-shell-command-code-make-agent-config) :default-session-mode-id)))

    (let ((agent-shell-command-code-default-session-mode-id nil))
      (should (null (funcall default-session-mode-id-fn))))

    (let ((agent-shell-command-code-default-session-mode-id "plan"))
      (should (string= (funcall default-session-mode-id-fn) "plan")))))

(ert-deftest agent-shell-command-code-default-acp-command-test ()
  "Test that the default ACP command uses the full binary name.

\"cmd\" is the system shell on native Windows, so the declared default
must be the name that works on every platform.  The declared default is
checked rather than the current value, so the test passes for users who
customize the variable."
  (should (equal (eval (car (get 'agent-shell-command-code-acp-command 'standard-value)) t)
                 '("command-code" "acp"))))

(ert-deftest agent-shell-command-code-make-client-uses-acp-command-test ()
  "Test that Command Code client is started with the configured ACP command."
  (let ((agent-shell-command-code-acp-command '("cmdc" "acp"))
        (agent-shell-command-code-environment '("MY_VAR=some-value"))
        (captured nil))
    (cl-letf (((symbol-function 'agent-shell--make-acp-client)
               (lambda (&rest args) (setq captured args))))
      (with-temp-buffer
        (agent-shell-command-code-make-client :buffer (current-buffer))))
    (should (equal (plist-get captured :command) "cmdc"))
    (should (equal (plist-get captured :command-params)
                   '("acp")))
    (should (equal (plist-get captured :environment-variables)
                   '("MY_VAR=some-value")))))

(ert-deftest agent-shell-command-code-make-client-requires-buffer-test ()
  "Test that creating a Command Code client without a buffer is an error."
  (should-error (agent-shell-command-code-make-client)))

(ert-deftest agent-shell-command-code-update-command-test ()
  "Test that the update command uses `agent-shell-command-code-update-command'."
  (let ((agent-shell-command-code-update-command '("zsh" "-c" "update-it"))
        (update-command-fn
         (map-elt (agent-shell-command-code-make-agent-config) :update-command)))
    (should (equal (funcall update-command-fn)
                   '("zsh" "-c" "update-it")))))

(ert-deftest agent-shell-command-code-registered-test ()
  "Test that Command Code is part of the default agent configs."
  (should (memq #'agent-shell-command-code-make-agent-config
                (agent-shell-default-agent-config-makers))))

(provide 'agent-shell-command-code-tests)
;;; agent-shell-command-code-tests.el ends here
