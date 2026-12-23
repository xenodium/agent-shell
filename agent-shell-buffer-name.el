;;; agent-shell-buffer-name.el --- Shell buffer naming for agent-shell. -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez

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

(require 'map)
(require 'subr-x)

(defvar agent-shell--state)
(defvar agent-shell-buffer-name-format)

(declare-function agent-shell--buffer-name-prefix "agent-shell")
(declare-function agent-shell--format-buffer-name "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-session-title "agent-shell")
(declare-function agent-shell--project-name "agent-shell-project")
(declare-function agent-shell--schedule-save-sessions "agent-shell-session-restore")
(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell-viewport--follow-shell-rename "agent-shell-viewport")

(defun agent-shell--short-session-title (title)
  "Return TITLE's first line trimmed to at most 50 characters, or nil if empty.

For example:

  (agent-shell--short-session-title \"Fix flaky tests\\nMore\")
    => \"Fix flaky tests\""
  (when-let* ((line (string-trim (car (split-string (or title "") "\n"))))
              ((not (string-empty-p line))))
    (if (> (length line) 50)
        (concat (substring line 0 47) "...")
      line)))

(defun agent-shell--unique-base-buffer-name (name)
  "Return NAME, or NAME<N> if a buffer or another shell's base name has it.

A shell's base name is the name it started with, which
`agent-shell-buffer-name-with-title' uses until there's a session title,
and the shell pickers list (see `agent-shell--read-shell-buffer').

For example, with shell \"Claude @ proj: Fix flaky tests\" open:

  (agent-shell--unique-base-buffer-name \"Claude @ proj\")
    => \"Claude @ proj<2>\""
  (let ((base-names (mapcar (lambda (buffer)
                              (map-elt (buffer-local-value 'agent-shell--state buffer)
                                       :base-buffer-name))
                            (agent-shell-buffers)))
        (candidate name)
        (count 1))
    (while (or (get-buffer candidate)
               (member candidate base-names))
      (setq count (1+ count))
      (setq candidate (format "%s<%d>" name count)))
    candidate))

;; TODO: Remove after 2027-06-08, with its call in
;; `agent-shell-restore-all-sessions', once sessions saved before
;; `agent-shell-buffer-name-with-title' became the default are gone.
(defun agent-shell--upgrade-base-buffer-name (name agent-name)
  "Return NAME with AGENT-NAME's `default' prefix swapped for the titled one.

Shells saved before `agent-shell-buffer-name-with-title' became the
default carry the `default' prefix, which the shell pickers wouldn't
strip (see `agent-shell--buffer-name-prefix').  Other names are
returned as they are.

For example:

  (agent-shell--upgrade-base-buffer-name \"Claude Agent @ proj<2>\" \"Claude\")
    => \"Claude @ proj<2>\""
  (let ((default-prefix (let ((agent-shell-buffer-name-format 'default))
                          (agent-shell--buffer-name-prefix agent-name))))
    (if (string-prefix-p default-prefix name)
        (concat (let ((agent-shell-buffer-name-format
                       'agent-shell-buffer-name-with-title))
                  (agent-shell--buffer-name-prefix agent-name))
                (string-remove-prefix default-prefix name))
      name)))

(defun agent-shell-buffer-name-with-title (agent-name project-name)
  "Return AGENT-NAME @ PROJECT-NAME followed by the session title, if any.

The default `agent-shell-buffer-name-format'.  The title is shortened
as in `agent-shell-switch-buffer'.  Until there's a title, the shell's
base name is used instead, AGENT-NAME @ PROJECT-NAME made unique when
the shell starts.  The title tells shells apart from then on, so it
drops the base name's <N>.

For example:

  Before the agent provides a title => \"Claude @ proj<2>\"
  After                             => \"Claude @ proj: Fix flaky tests\""
  (if-let* (((derived-mode-p 'agent-shell-mode))
            (title (agent-shell--short-session-title (agent-shell-session-title))))
      (format "%s @ %s: %s" agent-name project-name title)
    (or (when (derived-mode-p 'agent-shell-mode)
          (map-elt agent-shell--state :base-buffer-name))
        (format "%s @ %s" agent-name project-name))))

(defun agent-shell--generated-buffer-name ()
  "Return the current shell's name as its function format generates it, or nil.

Nil unless `agent-shell-buffer-name-format' is a function, since only a
function can read the shell's title and status (see
`agent-shell-session-title' and `agent-shell-status').  The name is made
unique, keeping the shell's own name if that's what it would get.

For example, with the default format and session title \"Fix flaky
tests\", returns \"Claude @ proj: Fix flaky tests\"."
  (when (functionp agent-shell-buffer-name-format)
    (generate-new-buffer-name
     (agent-shell--format-buffer-name
      (map-nested-elt (agent-shell--state) '(:agent-config :buffer-name))
      (agent-shell--project-name)
      (current-buffer))
     (buffer-name))))

(defun agent-shell--refresh-buffer-name (&optional _event)
  "Rename the current shell to its generated name, if it has one.

See `agent-shell--generated-buffer-name'.  Shells renamed by other
means are set to `fixed' (see `agent-shell--make-rename-handler'), so
they keep their name.

For example, with a format function appending the status, a turn ending
renames \"proj [busy]\" to \"proj [ready]\"."
  (when-let* ((name (agent-shell--generated-buffer-name))
              ((not (equal name (buffer-name)))))
    (rename-buffer name)))

(defun agent-shell--make-rename-handler (shell-buffer)
  "Return a `buffer-list-update-hook' function reacting to SHELL-BUFFER renames.

Add it to SHELL-BUFFER's local hook, which `rename-buffer' runs with the
renamed buffer current.  On every rename, the shell's viewport follows,
see `agent-shell-viewport--follow-shell-rename'.  A rename to anything
but the shell's generated name (see `agent-shell--generated-buffer-name')
is manual, so it also sets `agent-shell-buffer-name-format' to `fixed'
in SHELL-BUFFER, and the manual name sticks.  Saved sessions are updated
with the new name (see `agent-shell--schedule-save-sessions').

For example, `rename-buffer' to \"work\" renames the viewport to
\"work [viewport]\" and stops title and status changes renaming the shell."
  (let ((shell-name (buffer-name shell-buffer)))
    (lambda ()
      (when-let* ((new-shell-name (buffer-name shell-buffer))
                  ((not (equal new-shell-name shell-name))))
        (agent-shell-viewport--follow-shell-rename shell-name new-shell-name)
        (unless (equal new-shell-name (agent-shell--generated-buffer-name))
          (setq-local agent-shell-buffer-name-format 'fixed))
        (setq shell-name new-shell-name)
        ;; Saved sessions hold shell names.
        (agent-shell--schedule-save-sessions)))))

(provide 'agent-shell-buffer-name)

;;; agent-shell-buffer-name.el ends here
