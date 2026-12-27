;;; agent-shell-maki.el --- Maki agent configurations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Rami Chowdhury

;; Author: Rami Chowdhury <rami.chowdhury@gmail.com>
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

;; Maki (https://maki.sh) configuration for `agent-shell', via `maki acp'.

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

(defcustom agent-shell-maki-acp-command
  '("maki" "acp")
  "Command and parameters for the Maki ACP server.

Global Maki flags (such as `--trust' or `--no-jit') go before `acp':

  (setq agent-shell-maki-acp-command \\='(\"maki\" \"--trust\" \"acp\"))"
  :type '(repeat string)
  :group 'agent-shell)

(defcustom agent-shell-maki-environment
  nil
  "Environment variables for the Maki ACP server.

See `agent-shell-make-environment-variables' for accepted forms."
  :type '(repeat (choice (string :tag "NAME=VALUE")
                         (cons :tag "Resolved at agent start"
                               (string :tag "Name")
                               (function :tag "Value function"))))
  :group 'agent-shell)

(defcustom agent-shell-maki-default-model-id
  nil
  "Default Maki model ID (in `provider/model-id' format), or nil.

May be a string or a function returning a string."
  :type '(choice (const nil) (string :tag "Model ID") function)
  :group 'agent-shell)

(defcustom agent-shell-maki-default-session-mode-id
  nil
  "Default Maki session mode ID (such as \"build\" or \"plan\"), or nil."
  :type '(choice (const nil) string)
  :group 'agent-shell)

(defcustom agent-shell-maki-default-config-options
  nil
  "Default Maki config options as an alist of (OPTION . VALUE).

See `agent-shell-make-agent-config' for option matching and order."
  :type '(alist :key-type string :value-type string)
  :group 'agent-shell)

(defun agent-shell-maki-make-agent-config ()
  "Create a Maki agent configuration alist."
  (agent-shell-make-agent-config
   :identifier 'maki
   :mode-line-name "Maki"
   :buffer-name "Maki"
   :shell-prompt "Maki> "
   :shell-prompt-regexp "Maki> "
   :icon-name "https://maki.sh/android-chrome-512x512.png"
   :welcome-function #'agent-shell-maki--welcome-message
   :needs-authentication nil
   :client-maker (lambda (buffer)
                   (agent-shell-maki-make-client :buffer buffer))
   :default-model-id (lambda ()
                       (if (functionp agent-shell-maki-default-model-id)
                           (funcall agent-shell-maki-default-model-id)
                         agent-shell-maki-default-model-id))
   :default-session-mode-id (lambda () agent-shell-maki-default-session-mode-id)
   :default-config-options (lambda () agent-shell-maki-default-config-options)
   :install-instructions
   "Install Maki from https://maki.sh and ensure `maki' is on your PATH.
See https://maki.sh/docs/acp for ACP setup details."))

;;;###autoload
(defun agent-shell-maki-start-agent ()
  "Start an interactive Maki agent shell."
  (interactive)
  (agent-shell--dwim :config (agent-shell-maki-make-agent-config)
                     :new-shell t))

(cl-defun agent-shell-maki-make-client (&key buffer)
  "Create a Maki ACP client using BUFFER as context."
  (unless buffer
    (error "Missing required argument: :buffer"))
  (agent-shell--make-acp-client :command (car agent-shell-maki-acp-command)
                                :command-params (cdr agent-shell-maki-acp-command)
                                :environment-variables agent-shell-maki-environment
                                :context-buffer buffer))

(defun agent-shell-maki--welcome-message (config)
  "Return Maki welcome message using `shell-maker' CONFIG."
  (let ((art (agent-shell--indent-string 4 (agent-shell-maki--ascii-art)))
        (message (agent-shell-welcome-message config)))
    (concat "\n\n"
            art
            "\n\n"
            message)))

(defun agent-shell-maki--ascii-art ()
  "Maki ASCII art."
  (let ((is-dark (eq (frame-parameter nil 'background-mode) 'dark))
        (text (string-trim "
███╗   ███╗  █████╗  ██╗  ██╗ ██╗
████╗ ████║ ██╔══██╗ ██║ ██╔╝ ██║
██╔████╔██║ ███████║ █████╔╝  ██║
██║╚██╔╝██║ ██╔══██║ ██╔═██╗  ██║
██║ ╚═╝ ██║ ██║  ██║ ██║  ██╗ ██║
╚═╝     ╚═╝ ╚═╝  ╚═╝ ╚═╝  ╚═╝ ╚═╝
" "\n")))
    (propertize text 'font-lock-face (if is-dark
                                         '(:foreground "#7aa2f7" :inherit fixed-pitch)
                                       '(:foreground "#3d6fd6" :inherit fixed-pitch)))))

(provide 'agent-shell-maki)

;;; agent-shell-maki.el ends here
