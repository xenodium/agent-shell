;;; agent-shell-fork.el --- Fork a session at an earlier interaction -*- lexical-binding: t; -*-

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
;; Tracks the session cursors an agent announces, so a session can be
;; forked at the interaction at point.
;;
;; A cursor names a position in the conversation.  Agents announce them
;; with `cursor_update', anchored to a message or tool call.  Each is
;; kept with the block it follows in the shell buffer, which is how the
;; interaction at point finds its own.
;;
;; See https://agentclientprotocol.com/rfds/session-cursors (unstable).
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'comint)
(require 'map)
(require 'seq)
(require 'shell-maker)
(require 'agent-shell-prompt)

(defvar agent-shell--state)

(cl-defun agent-shell-fork--save-cursor (&key state acp-update)
  "Save the cursor ACP-UPDATE announces in STATE, if a fork can start at it.

For example, this ACP-UPDATE:

  ((sessionUpdate . \"cursor_update\")
   (cursorId . \"after:e1\")
   (capabilities . ((fork)))
   (anchor . ((type . \"agent_message\")
              (messageId . \"m1\")
              (position . \"after\"))))

adds to STATE's `:session-cursors':

  ((:id . \"after:e1\") (:follows . \"m1-agent_message_chunk\"))

Ignores cursors anchored to something the shell can't locate."
  (when-let* ((cursor-id (map-elt acp-update 'cursorId))
              ((map-contains-key (map-elt acp-update 'capabilities) 'fork))
              (follows (agent-shell-fork--anchor-block-id
                        :state state
                        :acp-anchor (map-elt acp-update 'anchor))))
    (map-put! state :session-cursors
              (append (map-elt state :session-cursors)
                      (list (list (cons :id cursor-id)
                                  (cons :follows follows)))))))

(cl-defun agent-shell-fork--anchor-block-id (&key state acp-anchor)
  "Return the id of the block ACP-ANCHOR's position follows, or nil.

For example, this ACP-ANCHOR:

  ((type . \"agent_message\") (messageId . \"m1\") (position . \"after\"))

returns \"m1-agent_message_chunk\".

Only replays anchor before a user message.  What came before it is found
in the updates STATE's `:pending-restore' holds during `session/load'."
  (pcase (list (map-elt acp-anchor 'type) (map-elt acp-anchor 'position))
    ('("agent_message" "after")
     (format "%s-agent_message_chunk" (map-elt acp-anchor 'messageId)))
    ('("tool_call" "after")
     (map-elt acp-anchor 'toolCallId))
    ('("user_message" "before")
     (agent-shell-fork--block-id-before-user-message
      :prompt-turns (map-nested-elt state '(:pending-restore :prompt-turns))
      :message-id (map-elt acp-anchor 'messageId)))))

(cl-defun agent-shell-fork--block-id-before-user-message (&key prompt-turns message-id)
  "Return the id of the block preceding user message MESSAGE-ID, or nil.

PROMPT-TURNS are buffered notifications, newest first (see
`agent-shell--append-restore-notification').  For example, with these
updates replayed in order:

  ((sessionUpdate . \"agent_message_chunk\") (messageId . \"m1\"))
  ((sessionUpdate . \"user_message_chunk\") (messageId . \"u2\"))

MESSAGE-ID \"u2\" returns \"m1-agent_message_chunk\"."
  (let ((reached nil))
    (seq-some
     (lambda (turn)
       (seq-some
        (lambda (acp-notification)
          (let ((acp-update (map-nested-elt acp-notification '(params update))))
            (pcase (map-elt acp-update 'sessionUpdate)
              ("user_message_chunk"
               (when (equal (map-elt acp-update 'messageId) message-id)
                 (setq reached t))
               nil)
              ((and "agent_message_chunk" (guard reached))
               (when-let* ((agent-message-id (map-elt acp-update 'messageId)))
                 (format "%s-agent_message_chunk" agent-message-id)))
              ((and "tool_call" (guard reached))
               (map-elt acp-update 'toolCallId)))))
        turn))
     prompt-turns)))

(cl-defun agent-shell-fork--cursor-id (&key cursors qualified-ids)
  "Return the id of the cursor ending the interaction with QUALIFIED-IDS.

CURSORS are saved cursors, oldest first.  QUALIFIED-IDS are those of the
interaction's blocks, last first.  Return nil if no cursor follows any
of them.

The last block with a cursor is the furthest the interaction got.  Of
the cursors following it, the oldest wins: later ones come after prompts
cancelled before the agent replied.  For example:

  (agent-shell-fork--cursor-id
   :cursors
   \\='(((:id . \"after:e1\") (:follows . \"m1-agent_message_chunk\"))
     ((:id . \"before:u2\") (:follows . \"m1-agent_message_chunk\"))
     ((:id . \"after:e2\") (:follows . \"m2-agent_message_chunk\")))
   :qualified-ids \\='(\"1-m1-agent_message_chunk\"))
  => \"after:e1\""
  (seq-some (lambda (qualified-id)
              (map-elt (seq-find (lambda (cursor)
                                   (string-suffix-p (concat "-" (map-elt cursor :follows))
                                                    qualified-id))
                                 cursors)
                       :id))
            qualified-ids))

(defun agent-shell-fork--qualified-ids (text)
  "Return the qualified ids of the blocks in propertized TEXT.

The last block comes first, and ids may repeat.  For example, this TEXT:

  #(\"Run testsDone\"
    0 9 (agent-shell-ui-state ((:qualified-id . \"1-toolu_01\")))
    9 13 (agent-shell-ui-state
          ((:qualified-id . \"1-m1-agent_message_chunk\"))))

returns:

  (\"1-m1-agent_message_chunk\" \"1-toolu_01\")"
  (let ((position 0)
        (qualified-ids nil))
    (while position
      (when-let* ((qualified-id (map-elt (get-text-property position 'agent-shell-ui-state text)
                                         :qualified-id)))
        (push qualified-id qualified-ids))
      (setq position (next-single-property-change position 'agent-shell-ui-state text)))
    qualified-ids))

(defun agent-shell-fork--earlier-interaction-at-point ()
  "Return the interaction at point, or nil if it's the latest.

Also return nil if point isn't at an interaction.  `:cursor-id' is nil
if the agent announced no cursor for it.  For example:

  ((:prompt . \"Add a test\") (:cursor-id . \"after:e1\"))"
  (save-excursion
    (save-restriction
      (widen)
      (let ((end (if (agent-shell--live-input-prompt-p comint-last-prompt)
                     (marker-position (car comint-last-prompt))
                   (point-max))))
        (shell-maker-narrow-to-prompt)
        (when-let* (((< (point-max) end))
                    (prompt (car (shell-maker--command-and-response-at-point))))
          (list (cons :prompt (substring-no-properties prompt))
                (cons :cursor-id
                      (agent-shell-fork--cursor-id
                       :cursors (map-elt agent-shell--state :session-cursors)
                       :qualified-ids (agent-shell-fork--qualified-ids (buffer-string))))))))))

(defun agent-shell-fork--prompt-summary (prompt)
  "Return PROMPT's first line, capped at 50 columns.

For example: \"\\nAdd a test\\nfor forking\" => \"Add a test\"."
  (truncate-string-to-width (seq-first (split-string prompt "\n" t "[ \t\r]+"))
                            50 nil nil "…"))

(defun agent-shell-fork--confirm-cursor-id ()
  "Return the id of the cursor to fork at, or nil to fork the whole session.

With point at an earlier interaction, ask whether to fork there, and
signal an error if declined or the agent can't.  Agents announcing no
cursors always fork the whole session."
  (when-let* (((map-elt agent-shell--state :session-cursors))
              (interaction (agent-shell-fork--earlier-interaction-at-point)))
    (unless (map-elt interaction :cursor-id)
      (user-error "Agent can't fork at this interaction"))
    (unless (y-or-n-p (format "Fork at \"%s\"? "
                              (agent-shell-fork--prompt-summary
                               (map-elt interaction :prompt))))
      (user-error "Fork cancelled"))
    (map-elt interaction :cursor-id)))

(defun agent-shell-fork--make-colon-aligner (labels)
  "Return an `affixation-function' aligning the first colon of LABELS.

Padding is only displayed, so it doesn't affect matching.  For example,
completions (\"-1: yes\" \"-10: no\") become:

  ((\"-1: yes\" \" \" \"\")
   (\"-10: no\" \"\" \"\"))"
  (let ((width (seq-max (seq-map (lambda (label)
                                   (string-search ":" label))
                                 labels))))
    (lambda (completions)
      (seq-map (lambda (completion)
                 (list completion
                       (make-string (- width (string-search ":" completion)) ?\s)
                       ""))
               completions))))

(defun agent-shell-fork--read-cursor-id ()
  "Read an earlier interaction to fork at and return its cursor id.

Candidates are numbered by how far back they are from the latest
interaction.  Those the agent can't fork at are left out.  For example:

   -1: yes
   -3: Add a test
  -10: Fix the build"
  (let ((candidates (seq-filter
                     #'cdr
                     (seq-map-indexed
                      (pcase-lambda (`(,prompt . ,response) index)
                        (cons (format "-%d: %s"
                                      (1+ index)
                                      (agent-shell-fork--prompt-summary
                                       (substring-no-properties prompt)))
                              (agent-shell-fork--cursor-id
                               :cursors (map-elt agent-shell--state :session-cursors)
                               :qualified-ids (agent-shell-fork--qualified-ids
                                               (or response "")))))
                      ;; Restored interactions may lack a prompt.
                      (seq-filter #'car
                                  (seq-rest (seq-reverse (shell-maker-history))))))))
    (unless candidates
      (user-error "No earlier interaction to fork at"))
    (map-elt candidates
             (completing-read
              "Fork at: "
              ;; Keep newest first, as completion UIs may re-sort
              ;; otherwise.
              (lambda (string pred action)
                (if (eq action 'metadata)
                    `(metadata (display-sort-function . identity)
                               (cycle-sort-function . identity)
                               (affixation-function
                                . ,(agent-shell-fork--make-colon-aligner
                                    (map-keys candidates))))
                  (complete-with-action action candidates string pred)))
              nil t nil nil (car (seq-first candidates))))))

(provide 'agent-shell-fork)

;;; agent-shell-fork.el ends here
