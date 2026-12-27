;;; agent-shell-maki-tests.el --- Tests for agent-shell-maki -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-maki)

;;; Code:

(ert-deftest agent-shell-maki-make-agent-config-identifier-test ()
  "Test that Maki config is identified as maki and sets icon URL."
  (let ((config (agent-shell-maki-make-agent-config)))
    (should (eq (map-elt config :identifier) 'maki))
    (should (equal (map-elt config :icon-name)
                   "https://maki.sh/android-chrome-512x512.png"))))

(ert-deftest agent-shell-maki-config-no-authentication-test ()
  "Test that Maki config needs no authentication request."
  (should (null (map-elt (agent-shell-maki-make-agent-config)
                         :needs-authentication))))

(ert-deftest agent-shell-maki-default-model-id-test ()
  "Test that Maki config resolves string and function default model IDs."
  (let ((default-model-id-fn
         (map-elt (agent-shell-maki-make-agent-config) :default-model-id)))

    (let ((agent-shell-maki-default-model-id nil))
      (should (null (funcall default-model-id-fn))))

    (let ((agent-shell-maki-default-model-id "anthropic/claude-sonnet-4-6"))
      (should (equal (funcall default-model-id-fn)
                     "anthropic/claude-sonnet-4-6")))

    (let ((agent-shell-maki-default-model-id
           (lambda () "openai/gpt-5")))
      (should (equal (funcall default-model-id-fn)
                     "openai/gpt-5")))))

(ert-deftest agent-shell-maki-default-session-mode-id-test ()
  "Test that Maki config exposes default session mode ID."
  (let ((default-mode-fn
         (map-elt (agent-shell-maki-make-agent-config) :default-session-mode-id)))

    (let ((agent-shell-maki-default-session-mode-id nil))
      (should (null (funcall default-mode-fn))))

    (let ((agent-shell-maki-default-session-mode-id "plan"))
      (should (equal (funcall default-mode-fn) "plan")))))

(ert-deftest agent-shell-maki-default-config-options-test ()
  "Test that Maki config exposes default config options."
  (let ((default-config-options-fn
         (map-elt (agent-shell-maki-make-agent-config) :default-config-options)))

    (let ((agent-shell-maki-default-config-options nil))
      (should (null (funcall default-config-options-fn))))

    (let ((agent-shell-maki-default-config-options
           '(("mode" . "plan"))))
      (should (equal (funcall default-config-options-fn)
                     '(("mode" . "plan")))))))

(ert-deftest agent-shell-maki-default-acp-command-test ()
  "Test that the default ACP command runs maki acp."
  (should (equal (default-value 'agent-shell-maki-acp-command)
                 '("maki" "acp"))))

(ert-deftest agent-shell-maki-make-client-uses-acp-command-test ()
  "Test that Maki client is started with the configured ACP command."
  (let ((agent-shell-maki-acp-command '("maki" "--trust" "acp"))
        (agent-shell-maki-environment '("MY_VAR=some-value"))
        (captured nil))
    (cl-letf (((symbol-function 'agent-shell--make-acp-client)
               (lambda (&rest args) (setq captured args))))
      (with-temp-buffer
        (agent-shell-maki-make-client :buffer (current-buffer))
        (should (eq (plist-get captured :context-buffer) (current-buffer)))))
    (should (equal (plist-get captured :command) "maki"))
    (should (equal (plist-get captured :command-params)
                   '("--trust" "acp")))
    (should (equal (plist-get captured :environment-variables)
                   '("MY_VAR=some-value")))))

(ert-deftest agent-shell-maki-make-client-requires-buffer-test ()
  "Test that creating a Maki client without a buffer is an error."
  (should-error (agent-shell-maki-make-client)))

(ert-deftest agent-shell-maki-registered-test ()
  "Test that Maki is part of the default agent configs."
  (should (memq #'agent-shell-maki-make-agent-config
                (agent-shell-default-agent-config-makers))))

(provide 'agent-shell-maki-tests)
;;; agent-shell-maki-tests.el ends here
