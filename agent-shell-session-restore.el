;;; agent-shell-session-restore.el --- Restore shells open when Emacs exited. -*- lexical-binding: t; -*-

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
;; Save the sessions of shells open when Emacs exits, so
;; `agent-shell-restore-all-sessions' can bring them back later.
;; `agent-shell-save-sessions' and `agent-shell-restore-sessions' do
;; the same on demand, using a file of your choosing.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)

(declare-function agent-shell--display-buffer "agent-shell")
(declare-function agent-shell--global-file "agent-shell")
(declare-function agent-shell--resolve-config-designator "agent-shell")
(declare-function agent-shell--start "agent-shell")
(declare-function agent-shell--upgrade-base-buffer-name "agent-shell-buffer-name")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-cwd "agent-shell-project")
(declare-function agent-shell-last-activity-time "agent-shell")
(declare-function agent-shell-viewport--show-buffer "agent-shell-viewport")

(defvar agent-shell--state)
(defvar agent-shell-buffer-name-format)
(defvar agent-shell-prefer-viewport-interaction)

(defcustom agent-shell-remember-sessions t
  "Whether to save open sessions and offer to restore them later.

When non-nil, the sessions of open shells are saved automatically, and
starting a shell after restarting Emacs offers to restore them.

Set to nil if running multiple Emacs instances, as they share the same
saved sessions.  Otherwise, an instance may offer to restore sessions
still open in another, or overwrite that instance's saved sessions.

`agent-shell-save-sessions' and `agent-shell-restore-sessions' work
either way."
  :type 'boolean
  :group 'agent-shell)

(defvar agent-shell--emacs-exiting nil
  "Non-nil once Emacs is exiting, so killing shells keeps them saved.")

(defvar agent-shell--save-sessions-timer nil
  "Timer for the pending `agent-shell--schedule-save-sessions' save, or nil.

While non-nil, scheduling again adds no other save.")

(defvar agent-shell--restoring-sessions nil
  "Non-nil while restoring sessions.

Starting their shells then offers no saved sessions (see
`agent-shell--offer-saved-sessions'), which would otherwise offer the
very sessions being restored.")

(defun agent-shell--restorable-session (shell-buffer)
  "Return what restoring SHELL-BUFFER's session needs, or nil.

Nil when the shell has no session yet, its agent supports neither
`session/load' nor `session/resume', or the session was never used: not
resumed and never prompted.  Agents may not keep such sessions (Claude
Code only does after the first prompt), so there would be nothing to
restore.

:buffer-name is the shell's base name when a function generates its
names (see `agent-shell-buffer-name-format'), so they're generated
again.  :fixed-name is non-nil when the shell's name was fixed by a
manual rename (see `agent-shell--make-rename-handler'), so it stays fixed.

For example, for a Claude Code shell in ~/proj/, returns
\\='((:identifier . claude-code)
    (:session-id . \"3f2a9c1e-7b4d-4e8a-9f10-2c6d8e5b1a77\")
    (:cwd . \"/Users/me/proj/\")
    (:buffer-name . \"Claude Code @ proj\")
    (:fixed-name . nil)
    (:last-activity-time . (26935 12345 0 0)))"
  (with-current-buffer shell-buffer
    (when-let* ((session-id (map-nested-elt agent-shell--state '(:session :id)))
                ((or (map-elt agent-shell--state :supports-session-load)
                     (map-elt agent-shell--state :supports-session-resume)))
                ((or (equal (map-elt agent-shell--state :resume-session-id) session-id)
                     (> (map-elt agent-shell--state :request-count) 0))))
      (list (cons :identifier (map-nested-elt agent-shell--state
                                              '(:agent-config :identifier)))
            (cons :session-id session-id)
            (cons :cwd (file-name-as-directory (agent-shell-cwd)))
            ;; Generated names are restored from their base, so they're
            ;; generated again rather than keeping a stale title.
            (cons :buffer-name (or (when (functionp agent-shell-buffer-name-format)
                                     (map-elt agent-shell--state :base-buffer-name))
                                   (buffer-name)))
            (cons :fixed-name (eq agent-shell-buffer-name-format 'fixed))
            (cons :last-activity-time (agent-shell-last-activity-time))))))

(cl-defun agent-shell--write-sessions (&key sessions file)
  "Write SESSIONS to FILE, replacing its contents.

SESSIONS is a list of `agent-shell--restorable-session' values, read
back by `agent-shell--read-saved-sessions'.  FILE's directory is
created if missing.

For example, with one prompted Claude Code shell open in ~/proj/, FILE
holds:

  (((:identifier . claude-code)
    (:session-id . \"3f2a9c1e-7b4d-4e8a-9f10-2c6d8e5b1a77\")
    (:cwd . \"/Users/me/proj/\")
    (:buffer-name . \"Claude Code @ proj\")
    (:fixed-name . nil)
    (:last-activity-time . (26935 12345 0 0))))"
  (make-directory (file-name-directory (expand-file-name file)) t)
  (with-temp-file file
    (let ((print-length nil)
          (print-level nil))
      (prin1 sessions (current-buffer)))))

(defun agent-shell--saved-sessions-file ()
  "Return the file holding the sessions of shells open when Emacs last exited.

Kept up to date while shells run (see `agent-shell--schedule-save-sessions'),
so it survives Emacs crashing too.

For example, \"/home/user/.emacs.d/agent-shell/sessions.eld\"."
  (agent-shell--global-file "sessions.eld"))

(defun agent-shell--save-sessions ()
  "Save the restorable sessions of all shells for the next Emacs.

Written to `agent-shell--saved-sessions-file' (see
`agent-shell--write-sessions'), replacing any saved earlier.  With none
to save, the file is deleted instead.  Skipped in batch mode and when
`agent-shell-remember-sessions' is nil, leaving the file as is."
  (when (and agent-shell-remember-sessions
             (not noninteractive))
    (with-demoted-errors "agent-shell: Could not save sessions: %S"
      (if-let* ((sessions (seq-keep #'agent-shell--restorable-session
                                    (agent-shell-buffers))))
          (agent-shell--write-sessions :sessions sessions
                                       :file (agent-shell--saved-sessions-file))
        (when (file-exists-p (agent-shell--saved-sessions-file))
          (delete-file (agent-shell--saved-sessions-file)))))))

(defun agent-shell--schedule-save-sessions ()
  "Schedule saving sessions as `agent-shell--save-sessions' does.

Called whenever a shell's restorable session may have changed (see
`agent-shell--restorable-session'), or a shell is killed, so the file
reflects the shells open even if Emacs crashes.  Several calls before
the save runs save once.

Skipped once Emacs is exiting, so shells killed on the way out stay
saved for the next Emacs (see `agent-shell--save-sessions-on-exit')."
  (unless agent-shell--save-sessions-timer
    (setq agent-shell--save-sessions-timer
          (run-at-time 0 nil (lambda ()
                               (setq agent-shell--save-sessions-timer nil)
                               (unless agent-shell--emacs-exiting
                                 (agent-shell--save-sessions)))))))

(defun agent-shell--save-sessions-on-exit ()
  "Save the restorable sessions of all shells for the next Emacs.

Saved as `agent-shell--save-sessions' does, then kept as they are while
Emacs exits (see `agent-shell--schedule-save-sessions').

Added to `kill-emacs-hook' when a shell starts."
  (setq agent-shell--emacs-exiting t)
  (agent-shell--save-sessions))

(defun agent-shell--read-saved-sessions (file)
  "Return the sessions saved in FILE.

As written by `agent-shell--write-sessions'.  A missing or unreadable
file holds none.

For example, with one Claude Code shell saved, returns
\\='(((:identifier . claude-code)
     (:session-id . \"3f2a9c1e-7b4d-4e8a-9f10-2c6d8e5b1a77\")
     (:cwd . \"/Users/me/proj/\")
     (:buffer-name . \"Claude Code @ proj\")
     (:fixed-name . nil)
     (:last-activity-time . (26935 12345 0 0))))"
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (when-let* ((sessions (ignore-errors (read (current-buffer))))
                  ((proper-list-p sessions)))
        sessions))))

(defun agent-shell--session-open-p (session)
  "Return the shell already holding SESSION's id, or nil.

Counts a shell still resuming a session as holding it.

For example, with \"Claude Code @ proj\" open on session
\"3f2a9c1e-7b4d-4e8a-9f10-2c6d8e5b1a77\", returns that shell's
buffer for a SESSION with that `:session-id'."
  (seq-find (lambda (shell-buffer)
              (let ((state (buffer-local-value 'agent-shell--state shell-buffer)))
                (member (map-elt session :session-id)
                        (list (map-nested-elt state '(:session :id))
                              (map-elt state :resume-session-id)))))
            (agent-shell-buffers)))

(defun agent-shell--raise-buffers (buffers)
  "Move BUFFERS to the top of the buffer list, first one on top.

Windows are left as they were, so a buffer they show stays above
BUFFERS.  For example, raising shells A and B while visiting foo.el
gives a buffer list starting:

  (#<buffer foo.el> #<buffer A> #<buffer B> ...)"
  (save-window-excursion
    (set-window-dedicated-p nil nil)
    (seq-do (lambda (buffer)
              (set-window-buffer nil buffer)
              ;; Records the window's buffer as the most recently
              ;; selected, as `switch-to-buffer' does.
              (select-window (selected-window)))
            (reverse buffers))))

(defun agent-shell--restore-sessions (sessions)
  "Return the shells started to restore SESSIONS.

SESSIONS is a list of `agent-shell--restorable-session' values.

Each shell starts in the background, in its original directory and
under its original buffer name (unless that name is taken), keeping its
last activity time (see `agent-shell-last-activity-time').  The first
one is displayed, and all of them move to the top of the buffer list,
in their original order.  `agent-shell-session-restore-verbosity'
decides how much of each conversation is shown.

Sessions whose agent is no longer in `agent-shell-agent-configs', or
whose directory no longer exists, are skipped with a warning.

For example, restoring 3 sessions, one of them from a deleted
directory, returns 2 shells and reports:

  Restored 2 of 3 sessions"
  (let ((shells nil)
        (agent-shell--restoring-sessions t))
    (seq-doseq (session sessions)
      (let ((config (agent-shell--resolve-config-designator
                     (map-elt session :identifier))))
        (cond
         ((not config)
          (display-warning 'agent-shell
                           (format "%s: no such agent config, skipping restoration"
                                   (map-elt session :identifier))))
         ((not (file-directory-p (map-elt session :cwd)))
          (display-warning 'agent-shell
                           (format "%s: %s no longer exists, skipping restoration"
                                   (map-elt session :identifier)
                                   (map-elt session :cwd))))
         (t
          (condition-case err
              ;; TODO: Restore `:buffer-name' as saved after 2027-06-08
              ;; (see `agent-shell--upgrade-base-buffer-name').
              (let* ((saved-name (if (and (eq agent-shell-buffer-name-format
                                              'agent-shell-buffer-name-with-title)
                                          (not (map-elt session :fixed-name)))
                                     (agent-shell--upgrade-base-buffer-name
                                      (map-elt session :buffer-name)
                                      (map-elt config :buffer-name))
                                   (map-elt session :buffer-name)))
                     (buffer-name (unless (get-buffer saved-name)
                                    saved-name)))
                (push (agent-shell--start
                       :config config
                       :session-id (map-elt session :session-id)
                       :cwd (map-elt session :cwd)
                       :buffer-name buffer-name
                       ;; Only a name restored as saved can stay fixed.
                       :fixed-buffer-name (and buffer-name
                                               (map-elt session :fixed-name))
                       :last-activity-time (map-elt session :last-activity-time)
                       :new-session t
                       :no-focus t)
                      shells))
            (error
             (display-warning 'agent-shell
                              (format "%s: %s, skipping restoration"
                                      (map-elt session :identifier)
                                      (error-message-string err)))))))))
    (setq shells (nreverse shells))
    (when shells
      (if agent-shell-prefer-viewport-interaction
          (agent-shell-viewport--show-buffer :shell-buffer (seq-first shells))
        (agent-shell--display-buffer (seq-first shells))))
    (agent-shell--raise-buffers shells)
    (message "Restored %d of %d session%s" (seq-length shells) (seq-length sessions)
             (if (= (seq-length sessions) 1) "" "s"))
    shells))

;;;###autoload
(defun agent-shell-restore-all-sessions ()
  "Restore the sessions of shells open when Emacs last exited.

Asks first, for example:

  Restore 3 sessions? (y or n)

Restores as `agent-shell--restore-sessions' does, the first one
displayed being the most recently used when Emacs exited.

Sessions already open in a shell are left out.  Saved sessions are
forgotten once answered, whether restored or declined.

See `agent-shell-restore-sessions' to restore sessions saved with
`agent-shell-save-sessions' instead."
  (interactive)
  (let ((sessions (or (seq-remove #'agent-shell--session-open-p
                                  (agent-shell--read-saved-sessions
                                   (agent-shell--saved-sessions-file)))
                      (user-error "No sessions to restore"))))
    (when (y-or-n-p (format "Restore %d agent-shell session%s?"
                            (seq-length sessions)
                            (if (= (seq-length sessions) 1) "" "s")))
      (agent-shell--restore-sessions sessions))
    (delete-file (agent-shell--saved-sessions-file))))

;;;###autoload
(defun agent-shell-save-sessions (file)
  "Save the restorable sessions of all shells to FILE.

Saved as when Emacs exits, so `agent-shell-restore-sessions' can
restore them later.  Asks before overwriting an existing FILE.

Shells without a restorable session are left out (see
`agent-shell--restorable-session'), for example:

  Saved 2 of 3 sessions to ~/agent-shell-sessions.eld"
  (interactive
   (list (read-file-name "Save agent-shell sessions to: "
                         nil nil nil "agent-shell-sessions.eld")))
  (let* ((shells (agent-shell-buffers))
         (sessions (or (seq-keep #'agent-shell--restorable-session shells)
                       (user-error "No sessions to save"))))
    (when (or (not (file-exists-p file))
              (y-or-n-p (format "Overwrite %s?" (abbreviate-file-name file))))
      (agent-shell--write-sessions :sessions sessions :file file)
      (message "Saved %d of %d session%s to %s"
               (seq-length sessions) (seq-length shells)
               (if (= (seq-length shells) 1) "" "s")
               (abbreviate-file-name file)))))

;;;###autoload
(defun agent-shell-restore-sessions (file)
  "Restore the sessions saved in FILE by `agent-shell-save-sessions'.

Restores as `agent-shell--restore-sessions' does, leaving out sessions
already open in a shell.  Unlike `agent-shell-restore-all-sessions',
FILE is kept, so it can be restored again.

For example, with FILE holding 3 sessions, 1 of them already open in a
shell, starts the other 2 and reports:

  Restored 2 of 2 sessions"
  (interactive
   (list (read-file-name "Restore agent-shell sessions from: " nil nil t)))
  ;; Before restoring, so restoring from FILE can't overwrite them.
  (agent-shell--offer-saved-sessions)
  (agent-shell--restore-sessions
   (or (seq-remove #'agent-shell--session-open-p
                   (agent-shell--read-saved-sessions file))
       (user-error "No sessions to restore from %s" (abbreviate-file-name file)))))

(defun agent-shell--offer-saved-sessions ()
  "Return the shells restored from offering saved sessions, or nil.

Offers `agent-shell-restore-all-sessions' only when no shell is open
and there are saved sessions, as right after restarting Emacs or a
crash.  So \\[agent-shell] restores them without having to remember
another command.

Also offered before starting any shell (see `agent-shell--start'), as
saving that shell's session would otherwise overwrite them.  Skipped in
batch mode, while restoring and when `agent-shell-remember-sessions' is
nil."
  (when (and agent-shell-remember-sessions
             (not noninteractive)
             (not agent-shell--restoring-sessions)
             (not (agent-shell-buffers))
             (agent-shell--read-saved-sessions (agent-shell--saved-sessions-file)))
    (agent-shell-restore-all-sessions)
    (agent-shell-buffers)))

(provide 'agent-shell-session-restore)

;;; agent-shell-session-restore.el ends here
