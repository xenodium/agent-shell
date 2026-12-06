;;; agent-shell-update.el --- Agent updates for agent-shell. -*- lexical-binding: t; -*-

;; Copyright (C) 2024 Alvaro Ramirez

;; Author: Alvaro Ramirez https://xenodium.com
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
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'ansi-color)
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell--current-shell "agent-shell")
(declare-function agent-shell--resolved-agent-configs "agent-shell")
(declare-function agent-shell-select-config "agent-shell")

;;;###autoload
(defun agent-shell-update-agent ()
  "Update an agent by running its config's `:update-command'.

Updates the current shell's agent, or prompts for one elsewhere.  For
Claude, the command is `agent-shell-anthropic-claude-acp-update-command'.

Output goes to a buffer, which ends by noting whether the update
succeeded, for example:

  Updated. Restart running shells to use it.

or:

  Update failed (exit 1).

Running shells keep the previous version until restarted (see
`agent-shell-restart')."
  (interactive)
  (let* ((config (if-let* ((shell-buffer (agent-shell--current-shell))
                           (shell-config (map-elt (buffer-local-value 'agent-shell--state
                                                                      shell-buffer)
                                                  :agent-config)))
                     ;; A shell keeps the config it was started with, which
                     ;; may predate the current one, so prefer the latter.
                     (or (when-let* ((identifier (map-elt shell-config :identifier)))
                           (seq-find (lambda (candidate)
                                       (eq (map-elt candidate :identifier) identifier))
                                     (agent-shell--resolved-agent-configs)))
                         shell-config)
                   (agent-shell-select-config :prompt "Update agent: ")))
         (name (or (map-elt config :mode-line-name)
                   (map-elt config :buffer-name)
                   "agent"))
         (command (if-let* ((command-maker (map-elt config :update-command)))
                      (funcall command-maker)
                    (user-error "agent-shell has no update command for %s, update it the way you installed it"
                                name)))
         (output-buffer (get-buffer-create (format "*agent-shell update (%s)*" name)))
         ;; A remote or deleted directory would fail the local process.
         (default-directory (expand-file-name "~/"))
         ;; Tools writing to a pipe drop their colors unless asked.
         (process-environment (cons "FORCE_COLOR=1" process-environment)))
    (unless (y-or-n-p (format "Update %s by running:

%s

Proceed? "
                              name (string-join command " ")))
      (user-error "Cancelled"))
    (with-current-buffer output-buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (special-mode))
    (pop-to-buffer output-buffer)
    (make-process
     :name (format "agent-shell update (%s)" name)
     :buffer output-buffer
     :command command
     :connection-type 'pipe
     :filter (lambda (process output)
               (when (buffer-live-p (process-buffer process))
                 (with-current-buffer (process-buffer process)
                   (let ((inhibit-read-only t))
                     (save-excursion
                       (goto-char (point-max))
                       (insert (ansi-color-apply output)))))))
     :sentinel (lambda (process _event)
                 (when (and (memq (process-status process) '(exit signal))
                            (buffer-live-p output-buffer))
                   (with-current-buffer output-buffer
                     (let ((inhibit-read-only t))
                       (save-excursion
                         (goto-char (point-max))
                         ;; Leave one blank line after the output, which
                         ;; may be empty or lack a trailing newline.
                         (insert (cond ((bobp) "")
                                       ((looking-back "\n\n" (- (point) 2)) "")
                                       ((bolp) "\n")
                                       (t "\n\n")))
                         (insert (if (zerop (process-exit-status process))
                                     "Updated. Restart running shells to use it.\n"
                                   (format "Update failed (exit %d).\n"
                                           (process-exit-status process))))))))))))

(provide 'agent-shell-update)

;;; agent-shell-update.el ends here
