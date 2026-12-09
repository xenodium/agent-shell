;;; agent-shell-command-code.el --- Command Code agent configuration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Frank Gerold

;; Author: Frank Gerold <FrankETSGerold@gmail.com>
;; URL: https://github.com/xenodium/agent-shell

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This file includes Command Code-specific configurations.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'shell-maker)
(require 'acp)

(declare-function agent-shell--indent-string "agent-shell")
(declare-function agent-shell-welcome-message "agent-shell")
(declare-function agent-shell-make-agent-config "agent-shell")
(autoload 'agent-shell-make-agent-config "agent-shell")
(declare-function agent-shell--make-acp-client "agent-shell")
(declare-function agent-shell--dwim "agent-shell")

(defcustom agent-shell-command-code-acp-command
  '("command-code" "acp")
  "Command and parameters for the Command Code ACP server.

The first element is the command name, and the rest are command parameters.

Defaults to the full binary name, which is the same on every platform.
The short alias is `cmd' on macOS, Linux and WSL, and `cmdc' on native
Windows, where `cmd' is the system shell.  For example:

  (setq agent-shell-command-code-acp-command
        \\='(\"cmd\" \"acp\"))"
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-command-code-update-command
  '("npm" "install" "-g" "command-code@latest")
  "Command and parameters to update the Command Code client.

Run by `agent-shell-update-agent'.  The first element is the command
name, and the rest are command parameters.  To run a script instead,
use a shell, for example:

  (\"zsh\" \"-c\" \"~/bin/update-command-code\")"
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-command-code-environment
  nil
  "Environment variables for the Command Code ACP server.

This should be a list of environment variables to be used when
starting the Command Code ACP server process.

A value given as a function is resolved each time the agent starts,
rather than when this variable is set.  See
`agent-shell-make-environment-variables'.

Authentication is not configured here: run `command-code login' once
in a terminal and the ACP session reuses that account.

Example usage to set custom environment variables:

  (setq agent-shell-command-code-environment
        (list \"MY_VAR=some-value\"
              \"MY_OTHER_VAR=another-value\"))"
  :type '(repeat (choice (string :tag "NAME=VALUE")
                         (cons :tag "Resolved at agent start"
                               (string :tag "Name")
                               (function :tag "Value function"))))
  :group 'agent-shell)

(defcustom agent-shell-command-code-default-model-id
  nil
  "Default Command Code model ID.

Must be one of the model ID's displayed under \"Available models\"
when starting a new shell.

Can be set to either a string or a function that returns a string."
  :type '(choice (const nil) (string :tag "Model ID") function)
  :group 'agent-shell)

(defcustom agent-shell-command-code-default-session-mode-id
  nil
  "Default Command Code session mode ID.

Must be one of the mode ID's displayed under \"Available modes\"
when starting a new shell."
  :type '(choice (const nil) string)
  :group 'agent-shell)

(defcustom agent-shell-command-code-default-config-options
  nil
  "Default Command Code config options, applied at session start.

An alist of (OPTION . VALUE).  Both are the ids listed under
\"Available config options\" when starting a new shell.  OPTION also
accepts the ACP category names (\"model\", \"mode\", \"thought_level\") for
options carrying one.

For example:

  (setq agent-shell-command-code-default-config-options
        \\='((\"mode\" . \"plan\")))

Options are applied in the order listed.  An option or value Command
Code does not offer is reported and skipped."
  :type '(alist :key-type string :value-type string)
  :group 'agent-shell)

(defun agent-shell-command-code-make-agent-config ()
  "Create a Command Code agent configuration.

Returns an agent configuration alist using `agent-shell-make-agent-config'."
  (agent-shell-make-agent-config
   :identifier 'command-code
   :mode-line-name "Command Code"
   :buffer-name "Command Code"
   :shell-prompt "cmd> "
   :shell-prompt-regexp "cmd> "
   :icon-name "commandcode.png"
   :welcome-function #'agent-shell-command-code--welcome-message
   ;; Authentication happens outside Emacs with `command-code login'.
   ;; The ACP session reuses that account, so no authenticate request
   ;; is sent.
   :needs-authentication nil
   :client-maker (lambda (buffer)
                   (agent-shell-command-code-make-client :buffer buffer))
   :default-model-id (lambda ()
                       (if (functionp agent-shell-command-code-default-model-id)
                           (funcall agent-shell-command-code-default-model-id)
                         agent-shell-command-code-default-model-id))
   :default-session-mode-id (lambda () agent-shell-command-code-default-session-mode-id)
   :default-config-options (lambda () agent-shell-command-code-default-config-options)
   :install-instructions
   "Install a current version with `npm install -g command-code' and
sign in once with `command-code login'.  ACP must be enabled (remove
`acp' from `mods.disabled' in settings).  See
https://commandcode.ai/docs/acp for details."
   :update-command (lambda () agent-shell-command-code-update-command)))

;;;###autoload
(defun agent-shell-command-code-start-agent ()
  "Start an interactive Command Code agent shell."
  (interactive)
  (agent-shell--dwim :config (agent-shell-command-code-make-agent-config)
                     :new-shell t))

(cl-defun agent-shell-command-code-make-client (&key buffer)
  "Create a Command Code ACP client using BUFFER as context.

See `agent-shell-command-code-acp-command' for the command launched
and `agent-shell-command-code-environment' for additional environment
variables."
  (unless buffer
    (error "Missing required argument: :buffer"))
  (agent-shell--make-acp-client :command (car agent-shell-command-code-acp-command)
                                :command-params (cdr agent-shell-command-code-acp-command)
                                :environment-variables agent-shell-command-code-environment
                                :context-buffer buffer))

(defun agent-shell-command-code--welcome-message (config)
  "Return Command Code welcome message using `shell-maker' CONFIG."
  (let ((art (agent-shell--indent-string 4 (agent-shell-command-code--ascii-art)))
        (message (agent-shell-welcome-message config)))
    (concat "\n\n"
            art
            "\n\n"
            message)))

(defun agent-shell-command-code--ascii-art ()
  "Command Code ASCII art, as printed by the Command Code CLI."
  (propertize (string-trim "
░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
░░░███████░███████░███████████░███████████░███████░████████░░░░████░░░
░░░███░███░██░░███░███░███░███░███░███░███░███░███░███░░███░███████░░░
░░░███░░░░░██░░███░███░███░███░███░███░███░███████░███░░███░███░███░░░
░░░███░███░██░░███░███░███░███░███░███░███░███████░███░░███░███░███░░░
░░░███████░███████░███░███░███░███░███░███░███░███░███░░███░███████░░░
░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
" "\n")
              'font-lock-face '(:foreground "#556af3" :inherit fixed-pitch)))

(provide 'agent-shell-command-code)

;;; agent-shell-command-code.el ends here
