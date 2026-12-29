;;; agent-shell-prompt.el --- Live prompt handling for agent-shell. -*- lexical-binding: t; -*-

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
;; Locate the live prompt at the end of an `agent-shell' buffer, take what
;; has been typed into it, and render above it.  `agent-shell-prompt-ranges'
;; locates every prompt, submitted ones included.
;;
;; A shell keeps a prompt at the buffer end for the whole turn, not just
;; between turns (see `agent-shell-persistent-prompt-enabled'), so
;; everything a turn renders has to land above it.  `agent-shell--with-buffer-narrowed-to'
;; is how callers do that.
;;
;; Its own file so the macro is defined before the files expanding it are
;; compiled: `agent-shell-experimental' cannot require `agent-shell', which
;; requires it in turn.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'agent-shell-list-edit)
(require 'comint)
(require 'seq)
(require 'shell-maker)
(require 'subr-x)
(eval-when-compile (require 'cl-lib))

(declare-function agent-shell-chat--busy-frame "agent-shell-chat-mode")
(declare-function agent-shell--pin-end-to-window-bottom "agent-shell-scroll")

(defvar agent-shell-chat-mode)

(defcustom agent-shell-persistent-prompt-enabled t
  "Whether a shell keeps a writable prompt at the buffer end at all times.

When non-nil, the prompt returns as soon as a submission is dispatched
and stays for the whole turn, so there is always somewhere to type.  What
submitting into a working agent then does is up to
`agent-shell-busy-submit-default-function', which queues by default, the
way a TUI agent takes type-ahead.

Everything a turn renders lands above that prompt, pushing unsubmitted
input down rather than writing over it.

When nil, the prompt is consumed on submission and printed again once the
turn ends, so there is nowhere to type mid-turn.  The viewport's compose
buffer is there either way, and submitting from it mid-turn routes the
same."
  :type 'boolean
  :group 'agent-shell)

(defun agent-shell--live-input-prompt-p (prompt)
  "Non-nil when PROMPT is a live input prompt at the end of the buffer.
PROMPT is a `comint-last-prompt' cons of (start . end) markers.  It's
live when nothing follows it (empty input area) or when everything
between its end and `point-max' is user input rather than agent output.
This tells a real prompt awaiting input, possibly with unsubmitted typed
text, apart from a stale prompt left mid-buffer while output streams
below it (where `comint-last-prompt' still points at the previous
prompt).  Output carries a `field' of `output'; typed input does not.

A zero-length span is not a prompt.  `erase-buffer' and
`comint-clear-buffer' collapse both markers onto the same position
rather than unsetting them, and reading that as a live prompt would have
`agent-shell--finish-output' skip the prompt a cleared buffer needs."
  (when-let* ((prompt (or prompt comint-last-prompt))
              (start (marker-position (car prompt)))
              (end (marker-position (cdr prompt)))
              ((< start end))
              (max (point-max))
              ;; When narrowed above the prompt, `end' sits past the
              ;; accessible `point-max' and `text-property-any' would get
              ;; inverted bounds.  Treat that as not-live so callers fall
              ;; back to inserting at the narrowed `point-max' (still above
              ;; the prompt).
              ((<= end max)))
    (or (= end max)
        (not (text-property-any end max 'field 'output)))))

(defun agent-shell--live-prompt-start ()
  "Return the live input prompt's start marker, or nil when there is none.

Callers narrow to this position to render above the prompt, leaving the
prompt and any unsubmitted input after it below whatever they write.

Signals instead of returning nil while `agent-shell-persistent-prompt-enabled'
is on.  Everything renders above the prompt in that mode, so a missing
prompt means the next write lands in the input area, past text the user
is in the middle of typing.  Failing here names the write that lost the
prompt, rather than leaving a shell that scribbles over its own input."
  (cond
   ;; A caller further up the stack already narrowed above the prompt, so
   ;; the accessible `point-max' is the prompt's start.  There is nothing
   ;; left to push down, and nothing can land below the prompt from here,
   ;; so this is not the missing prompt the assert below is looking for.
   ((and comint-last-prompt
         (>= (marker-position (car comint-last-prompt)) (point-max)))
    nil)
   ((agent-shell--live-input-prompt-p comint-last-prompt)
    (car comint-last-prompt))
   (agent-shell-persistent-prompt-enabled
    (error "No live prompt to render above (buffer: %s).  \
Please report this at https://github.com/xenodium/agent-shell/issues.  \
Recover with M-x agent-shell-reload, which resumes the session in a fresh \
shell, or opt out via `agent-shell-persistent-prompt-enabled'"
           (buffer-name)))))

(defmacro agent-shell--with-buffer-narrowed-to (prompt-start &rest body)
  "Run BODY with the buffer narrowed to everything before PROMPT-START.

PROMPT-START is a marker, typically a live prompt's start as returned by
`agent-shell--live-prompt-start'.  Pass nil to run BODY unnarrowed.  A
marker rather than a position, because the flip below needs one.

Narrowing puts `point-max' at the marker, so whatever BODY appends lands
before it.  The marker is flipped to rear-advancing for the duration, so
it (and a live prompt's unsubmitted input, which trails it) is pushed
down past the new text rather than stranded inside it.  Restored
afterwards: a marker left rear-advancing would swallow the next
character typed at the prompt.

Point is put back too.  Narrowing clamps it to the marker, and a BODY
that appends leaves it there, so once the restriction lifts point would
sit on the prompt with anything typed at it stranded ahead -- the cursor
jumping away mid-sentence.  A marker carries point through the text
inserted above it.

For example, in a buffer ending `answer\nClaude> typed', with
PROMPT-START at the `C', a BODY inserting `more' leaves
`answer\nmore\nClaude> typed'."
  (declare (indent 1) (debug (form body)))
  (let ((start (gensym "prompt-start"))
        (insertion-type (gensym "insertion-type"))
        (saved-point (gensym "saved-point")))
    `(let* ((,start ,prompt-start)
            (,insertion-type (and ,start (marker-insertion-type ,start)))
            (,saved-point (and ,start (copy-marker (point)))))
       (when ,start
         (set-marker-insertion-type ,start t))
       (unwind-protect
           (save-restriction
             (when ,start
               (narrow-to-region (point-min) (marker-position ,start)))
             ,@body)
         (when ,start
           (set-marker-insertion-type ,start ,insertion-type))
         (when ,saved-point
           (goto-char ,saved-point)
           (set-marker ,saved-point nil))))))

(cl-defun agent-shell--position-for-restore (&key position prompt-start)
  "Return POSITION saved so it survives rendering above PROMPT-START.

Returns a marker when POSITION is at or after PROMPT-START, and POSITION
itself otherwise.  Rendering above the prompt pushes the prompt and any
typed input down, which a marker follows.  Re-rendering a block deletes
and reinserts its text, which collapses a marker inside it to the
block's start, so positions in output stay numbers.  Release a returned
marker with `set-marker' once restored.

For example, with PROMPT-START at 100 and 10 characters rendered above
it, 120 comes back as a marker now at 130, while 40 stays 40."
  (if (and prompt-start (>= position prompt-start))
      (copy-marker position t)
    position))

(defun agent-shell--prompt-face-p (value)
  "Return non-nil when a `font-lock-face' VALUE marks a shell prompt.
A live prompt carries `comint-highlight-prompt'; a restored or echoed
prompt carries `agent-shell-prompt' (which inherits it).  Either may be
repeated.

For example, \\='comint-highlight-prompt, \\='agent-shell-prompt, and
\\='(comint-highlight-prompt comint-highlight-prompt) all return non-nil,
while \\='default returns nil."
  (let ((faces (if (listp value) value (list value))))
    (or (memq 'comint-highlight-prompt faces)
        (memq 'agent-shell-prompt faces))))

(defun agent-shell-prompt-ranges ()
  "Return the range of each prompt in the current buffer, in buffer order.

Covers prompts typed at the shell, replayed by a restored session and
steered into a running turn, each in the form:

  ((:prompt-start . PROMPT-START)
   (:prompt-end . PROMPT-END)
   (:input-start . INPUT-START)
   (:input-end . INPUT-END))

The prompt text (say \"Claude> \") runs from PROMPT-START to PROMPT-END,
and its input from INPUT-START to INPUT-END: shell-maker's end-of-prompt
marker or, until a response starts, the next prompt or the buffer end.

Consecutive prompts (e.g. an empty submission leaves a stale prompt
above the fresh one) are separate entries, since input or whitespace
separates them.

A prompt is prompt-faced text ending an `output' field, as shell-maker
marks process output, so prompt-faced text elsewhere (say, quoted in a
response) is not one.

For example, in a buffer holding:

  Claude> hi
  <shell-maker-end-of-prompt>Hello
  Claude> draft

returns:

  (((:prompt-start . 1) (:prompt-end . 9)
    (:input-start . 9) (:input-end . 12))
   ((:prompt-start . 45) (:prompt-end . 53)
    (:input-start . 53) (:input-end . 58)))"
  (let ((runs '())
        (pos (point-min)))
    ;; A prompt ends where comint's `output' field gives way to input (or at
    ;; the buffer end), as `comint-next-prompt' relies on.  Walking `field'
    ;; skips the many `font-lock-face' changes in between.
    (while (< pos (point-max))
      (setq pos (next-single-property-change pos 'field nil (point-max)))
      (when (agent-shell--prompt-face-p
             (get-text-property (1- pos) 'font-lock-face))
        (push (cons (or (previous-single-property-change pos 'font-lock-face)
                        (point-min))
                    pos)
              runs)))
    (setq runs (nreverse runs))
    (seq-mapn
     (lambda (run next)
       (let* ((limit (or (car next) (point-max)))
              ;; Matched by property rather than by text: an agent quoting
              ;; "<shell-maker-end-of-prompt>" back writes the same
              ;; characters without it, and reading those as a boundary
              ;; would end the input mid-response.
              (marker (text-property-any (cdr run) limit
                                         'shell-maker--marker t)))
         `((:prompt-start . ,(car run))
           (:prompt-end . ,(cdr run))
           (:input-start . ,(cdr run))
           (:input-end . ,(or marker limit)))))
     runs
     (append (cdr runs) '(nil)))))

(defun agent-shell--prompt-input-start ()
  "Return where the live prompt's input area begins, or nil when there is none.

The area runs from there to `point-max': a live prompt has nothing but
typed text after it (see `agent-shell--live-input-prompt-p')."
  (when-let* ((prompt comint-last-prompt)
              ((agent-shell--live-input-prompt-p prompt)))
    (marker-position (cdr prompt))))

(cl-defun agent-shell--can-insert-into-prompt-p (&key shell-buffer)
  "Return non-nil when text can go into SHELL-BUFFER's prompt.

SHELL-BUFFER defaults to the current buffer.

That is, now or once the prompt is ready: an idle shell always
qualifies, since `agent-shell-insert' holds text until `prompt-ready'.
A busy shell qualifies only while `agent-shell-persistent-prompt-enabled'
keeps a live prompt there.  Callers fall back to queueing otherwise.

For example:

  idle                          => t
  busy, persistent prompt live  => t
  busy, no live prompt          => nil"
  (with-current-buffer (or shell-buffer (current-buffer))
    (or (not (shell-maker-busy))
        (agent-shell--prompt-input-start))))

(defun agent-shell--prompt-input ()
  "Return the text typed at the live prompt, trimmed, or nil when empty.

Reads without disturbing the buffer, so a caller can decide whether the
prompt is going anywhere before clearing it with
`agent-shell--clear-prompt-input'.  Keeps text properties, including
pasted image previews, when the prompt is queued or steered.

For example, in a buffer ending with

  Claude> list the files

returns \"list the files\"."
  (when-let* ((start (agent-shell--prompt-input-start))
              ((< start (point-max)))
              (input (string-trim (buffer-substring start (point-max))))
              ((not (string-empty-p input))))
    input))

(defun agent-shell--clear-prompt-input ()
  "Clear what is typed at the live prompt, leaving the prompt itself.

The shell keeps somewhere to type, so a buffer ending

  Claude> list the files

ends

  Claude>"
  (when-let* ((start (agent-shell--prompt-input-start))
              ((< start (point-max))))
    (delete-region start (point-max))))

(defun agent-shell--take-prompt-input ()
  "Clear and return the text typed at the live prompt, or nil when empty.

`agent-shell--prompt-input' and `agent-shell--clear-prompt-input' in one
step, for callers that want the text out of the way before they act.
Callers that might not act at all should use the two separately, so what
the user typed survives untouched when nothing comes of it."
  (prog1 (agent-shell--prompt-input)
    (agent-shell--clear-prompt-input)))

(cl-defun agent-shell--append-to-input (&key text input-start land)
  "Return where TEXT went after appending it to the input at INPUT-START.

Blank lines trailing the input are trimmed first, so TEXT always sits a
single blank line below what came before.

LAND, when non-nil, keeps a line above TEXT for point to land on, so a
question about it can be typed there: the blank line point is already on
above earlier text, when it hasn't been typed on yet, or else a new
blank line above TEXT (INPUT-START itself while the input is empty).

For example, with input \"blah\" and LAND, appending \"foo.el:1\" leaves

  blah

  <landing>

  foo.el:1

and appending \"bar.el:2\" next, without typing on <landing>, leaves

  blah

  <landing>

  foo.el:1

  bar.el:2

Returns, with LANDING nil unless LAND:

  ((:start . START)
   (:end . END)
   (:landing . LANDING))"
  (let ((landing (when (and land
                            (>= (point) input-start)
                            (string-blank-p (buffer-substring-no-properties
                                             (max (line-beginning-position) input-start)
                                             (line-end-position)))
                            (not (string-blank-p (buffer-substring-no-properties
                                                  (point) (point-max)))))
                   (point))))
    (save-excursion
      (goto-char (point-max))
      (skip-chars-backward " \t\n" input-start)
      (delete-region (point) (point-max))
      (let ((start (point)))
        (insert "\n\n")
        (when (and land (not landing))
          (if (string-blank-p (buffer-substring-no-properties input-start start))
              (setq landing start)
            (setq landing (point))
            (insert "\n\n")))
        (insert text)
        `((:start . ,start)
          (:end . ,(point))
          (:landing . ,landing))))))

(defun agent-shell--point-in-live-input-p ()
  "Non-nil when point sits in the live prompt's input area.

The input area runs from the live prompt's end to `point-max': a live
prompt has nothing but typed text after it (see
`agent-shell--live-input-prompt-p').  Nil when the prompt nearest the
buffer end is stale, which is what a shell mid-turn looks like without
`agent-shell-persistent-prompt-enabled'.

For example, with the buffer ending in `Claude> list', point anywhere
from just after `Claude> ' to `point-max' answers non-nil, and point up
in the transcript above answers nil."
  (when-let* ((prompt comint-last-prompt)
              ((agent-shell--live-input-prompt-p prompt))
              (input-start (marker-position (cdr prompt))))
    (>= (point) input-start)))

(defmacro agent-shell--with-live-input-narrowed (&rest body)
  "Run BODY with the buffer narrowed to the live prompt's input.

The first input line shares its line with the prompt, so narrowing
lets line-based editing like `agent-shell-list-edit--at-item' read
\"Claude> - first\" as the list item \"- first\"."
  (declare (indent 0) (debug (body)))
  `(save-restriction
     (narrow-to-region (marker-position (cdr comint-last-prompt))
                       (point-max))
     ,@body))

(defun agent-shell--continue-list-item ()
  "Continue a list item at the live prompt once a newline is typed.

For `post-self-insert-hook', which `newline' runs, so \\`S-<return>',
\\`C-j' or any other key inserting a newline continues the list.  Pasted or
programmatic text is left alone.

For example, typing a newline after \"Claude> - first\" leaves
\"Claude> - first\\n- \" (see `agent-shell-list-edit-continue-item')."
  (when (and (eq last-command-event ?\n)
             (agent-shell--point-in-live-input-p))
    (agent-shell--with-live-input-narrowed
      (agent-shell-list-edit-continue-item))))

(defvar-local agent-shell--busy-prompt-overlay nil
  "Overlay drawing the busy frame ahead of the live prompt, or nil.
See `agent-shell--animate-busy-prompt'.")

(defun agent-shell--animate-busy-prompt ()
  "Draw the heartbeat's busy frame ahead of the live prompt's chevron.

The chevron is the prompt's last non-blank character.  For example,
with the buffer ending in `Claude> ', draws \"Claude|> \" on the
heartbeat's first busy beat, and \"Claude> \" once it ends.  The frame
comes from `agent-shell-prompt-busy-frames', faced
`agent-shell-secondary'.

Only outside `agent-shell-chat-mode', which animates its own marker (see
`agent-shell-chat--animate-live-marker').  Without a live prompt (see
`agent-shell-persistent-prompt-enabled') there is nothing to draw."
  (if-let* (((not agent-shell-chat-mode))
            (frame (agent-shell-chat--busy-frame))
            ((agent-shell--live-input-prompt-p comint-last-prompt))
            (chevron (save-excursion
                       (goto-char (cdr comint-last-prompt))
                       (skip-chars-backward " \t" (car comint-last-prompt))
                       (1- (point))))
            ((>= chevron (car comint-last-prompt))))
      (let ((overlay (or agent-shell--busy-prompt-overlay
                         (setq agent-shell--busy-prompt-overlay
                               (make-overlay chevron (cdr comint-last-prompt)))))
            (drawn (propertize frame 'face 'agent-shell-secondary)))
        ;; Runs on every heartbeat tick, so leave an unchanged overlay be
        ;; rather than trigger a redisplay.
        (unless (and (eql (overlay-start overlay) chevron)
                     (eql (overlay-end overlay)
                          (marker-position (cdr comint-last-prompt))))
          (move-overlay overlay chevron (cdr comint-last-prompt)))
        (unless (equal (overlay-get overlay 'before-string) drawn)
          (overlay-put overlay 'before-string drawn)))
    (agent-shell--clear-busy-prompt)))

(defun agent-shell--clear-busy-prompt ()
  "Remove the busy frame drawn by `agent-shell--animate-busy-prompt'."
  (when agent-shell--busy-prompt-overlay
    (delete-overlay agent-shell--busy-prompt-overlay)
    (setq agent-shell--busy-prompt-overlay nil)))

(defun agent-shell--print-prompt ()
  "Print a prompt at the end of the shell buffer.

Goes through `shell-maker--output-filter' so the prompt is fontified and
bracketed by `comint-last-prompt' exactly as one shell-maker prints
itself; nothing else sets that up, and `agent-shell--live-input-prompt-p'
reads it.

Mid-turn, the busy frame moves to the new prompt right away rather than
waiting for a heartbeat tick, which skips a static frame it already drew."
  (shell-maker--output-filter (shell-maker--process)
                              (shell-maker-prompt shell-maker--config))
  ;; Without this, redisplay may center the prompt until output arrives.
  ;; `scroll-conservatively' alone isn't enough: ultra-scroll resets it.
  (agent-shell--pin-end-to-window-bottom)
  (agent-shell--animate-busy-prompt))

(cl-defun agent-shell--finish-output (&key config success)
  "Finish a turn in CONFIG's shell, recording SUCCESS.

Hands off to `shell-maker-finish-output' whenever the shell needs a
prompt printed -- a fresh buffer, one just cleared, or a turn that
consumed its prompt on submission.

Takes over only when a prompt is already waiting for input, which is
what `agent-shell-persistent-prompt-enabled' arranges.  Printing then would
stack a second prompt below the first and below anything typed at it, so
this does the rest of what `shell-maker-finish-output' does and no more:
clears the busy flag, records the input ring on SUCCESS, and runs
`shell-maker-finish-output-hook' so observers redrawing on a settled
buffer (chat mode's labels) still fire.

Keep that branch in step with `shell-maker-finish-output'."
  (if (not (agent-shell--live-input-prompt-p comint-last-prompt))
      (shell-maker-finish-output :config config :success success)
    (setq shell-maker--busy nil)
    (when success
      (shell-maker--write-input-ring-history config))
    (run-hooks 'shell-maker-finish-output-hook)))

(provide 'agent-shell-prompt)

;;; agent-shell-prompt.el ends here
