;;; agent-shell-annotation.el --- Annotate buffers for agents -*- lexical-binding: t; -*-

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
;; Comment on lines of any buffer (a file, a Magit diff, etc.) with
;; `agent-shell-annotate', then invoke `agent-shell' from that buffer to
;; send the comments along with the lines they are about.
;;
;; Annotations are kept in `agent-shell-annotation--items' and overlays
;; only display them.  Buffers like Magit's are erased and redrawn on
;; refresh, taking overlays with them, so
;; `agent-shell-annotation--restore-overlays' finds the annotated text
;; again and adds new overlays.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'agent-shell-faces)
(require 'agent-shell-prompt-queue)
(require 'map)
(require 'seq)
(require 'subr-x)

;; agent-shell
(declare-function agent-shell--block-quote "agent-shell")
(declare-function agent-shell--make-file-link "agent-shell")
(declare-function agent-shell-cwd "agent-shell")
(declare-function agent-shell-insert "agent-shell")
;; Buffers can be annotated before loading agent-shell.
(autoload 'agent-shell--first-line "agent-shell")
(autoload 'agent-shell--shell-buffer "agent-shell")

;; agent-shell-viewport
(defvar agent-shell-prefer-viewport-interaction)
(declare-function agent-shell-viewport--draft "agent-shell-viewport")

;; shell-maker
(declare-function shell-maker-busy "shell-maker")

;; diff-mode
(defvar diff-hunk-header-re-unified)
(declare-function diff-end-of-hunk "diff-mode")
(declare-function diff-find-file-name "diff-mode")

;; Magit
(declare-function magit-current-section "magit-section")
(declare-function magit-diff-hunk-line "magit-diff")
(declare-function magit-diff-on-removed-line-p "magit-diff")
(declare-function magit-diff-type "magit-diff")
(declare-function magit-file-at-point "magit-git")
(declare-function magit-section-match "magit-section")

(defvar-local agent-shell-annotation--items nil
  "Annotations in the current buffer.

A list of alists, for example:

  (((:comment . \"Extract this\")
    (:text . \"(foo)\")
    (:location . ((:file . \"/path/to/foo.el\") (:line . 42)))
    (:placement . exact)
    (:overlay . #<overlay from 10 to 15 in foo.el>)))

  :comment    What to tell the agent.
  :text       The annotated text.  Kept as it was, whatever happens to
              the buffer.
  :location   Where the text was, with a :line-end if it spans several
              lines.  See `agent-shell-annotation--make-location'.
  :placement  Either `exact', or `guessed' if the overlay may be on another
              copy of the text.
  :overlay    Displays the annotation.  No longer in a buffer if the text
              is gone.")

;; Survive major mode changes: both reverting a file and Magit reusing a
;; buffer call the major mode, which clears local variables.
(put 'agent-shell-annotation--items 'permanent-local t)

(defvar agent-shell-annotation-handlers
  (list
   (list (cons :predicate (lambda (_args) (derived-mode-p 'magit-mode)))
         (cons :location #'agent-shell-annotation--make-magit-location)
         (cons :refresh-hook 'magit-refresh-buffer-hook))
   ;; Patch files are handled as any other file.
   (list (cons :predicate (lambda (_args)
                            (and (derived-mode-p 'diff-mode)
                                 (not buffer-file-name))))
         (cons :location #'agent-shell-annotation--make-diff-location)
         (cons :refresh-hook 'vc-diff-finish-functions))
   (list (cons :predicate (lambda (_args) buffer-file-name))
         (cons :location #'agent-shell-annotation--make-file-location)
         (cons :refresh-hook 'after-revert-hook))
   (list (cons :predicate #'always)
         (cons :location #'agent-shell-annotation--make-buffer-location)))
  "Handlers to create annotations from the text at point, by kind of buffer.

Handlers are tried in order.  The first whose :predicate returns non-nil
is used.  Each handler is an alist with the following keys:

  :predicate     A function returning non-nil if the handler applies to
                 the current buffer, wherever point is.  Takes an alist
                 with the :buffer.
  :location      A function returning the location at point, or nil to
                 use the buffer's name and line.  Takes an alist with the
                 :buffer and :position, which are also current.  The
                 buffer is widened.
  :refresh-hook  A hook run in the buffer after redrawing its content, to
                 display annotations again.  Without one, they are only
                 displayed again by the next annotation command.

Locations are alists with any of the following keys:

  :file          The absolute path to the file.
  :name          What to call the source of the text when it is not a
                 file, for example a URL.  Defaults to the buffer's name.
  :line          The line number, in the file if there is a :file.
  :revision      The version of the file the line is in, as text for the
                 agent.  Otherwise `staged' for a staged change, `old' for
                 text a change not committed removes, or nil for the file
                 as it is now.

For text spanning several lines, :location is called on the first and the
last, so handlers need not return ranges.

For example, to tell which file is listed on a line in Dired:

  (add-to-list
   \\='agent-shell-annotation-handlers
   (list (cons :predicate (lambda (_args)
                            (derived-mode-p \\='dired-mode)))
         (cons :location (lambda (_args)
                           (when-let* ((file (dired-get-filename nil t)))
                             (list (cons :file file)))))
         (cons :refresh-hook \\='dired-after-readin-hook)))")

(defvar agent-shell-annotation-mode-map (make-sparse-keymap)
  "Keymap for `agent-shell-annotation-mode'.

Empty by default, as annotated buffers have bindings of their own.")

(define-minor-mode agent-shell-annotation-mode
  "Minor mode active in buffers with annotations.

Enabled by `agent-shell-annotate'.  Disabling it removes all annotations
from the buffer."
  :lighter " Annotations"
  :keymap agent-shell-annotation-mode-map
  (when (and (not agent-shell-annotation-mode)
             agent-shell-annotation--items
             (called-interactively-p 'any)
             (not (agent-shell-annotation--confirm-clear-all)))
    (setq agent-shell-annotation-mode t))
  (if agent-shell-annotation-mode
      (progn
        (when-let* ((hook (map-elt (agent-shell-annotation--resolve-handler) :refresh-hook))
                    ;; Adding to it before it is defined would prevent it
                    ;; from getting its default value.
                    ((boundp hook)))
          ;; Added globally, as major mode changes would clear a local one.
          (add-hook hook #'agent-shell-annotation--on-refresh))
        (add-hook 'post-command-hook
                  #'agent-shell-annotation--on-post-command nil t)
        (add-hook 'kill-buffer-query-functions
                  #'agent-shell-annotation--confirm-kill-buffer nil t)
        (add-hook 'kill-emacs-query-functions
                  #'agent-shell-annotation--confirm-kill-emacs))
    (remove-hook 'post-command-hook
                 #'agent-shell-annotation--on-post-command t)
    (remove-hook 'kill-buffer-query-functions
                 #'agent-shell-annotation--confirm-kill-buffer t)
    (seq-do #'agent-shell-annotation--delete-overlay agent-shell-annotation--items)
    (setq agent-shell-annotation--items nil)))

;; Stay enabled after a major mode change, as annotations survive it.
(put 'agent-shell-annotation-mode 'permanent-local t)

;;;###autoload
(defun agent-shell-annotation-add ()
  "Annotate the region, or the current line, with a comment.

If there is already an annotation at point (and no region is active),
edit its comment.

Invoke `agent-shell' from the annotated buffer to send its comments.  See
also `agent-shell-context-sources'."
  (interactive)
  (when (derived-mode-p 'agent-shell-mode
                        'agent-shell-viewport-view-mode
                        'agent-shell-viewport-edit-mode)
    (user-error "Annotating agent shells is not supported"))
  (agent-shell-annotation--restore-overlays)
  (if-let* (((not (use-region-p)))
            (item (agent-shell-annotation--item-at-point)))
      (progn
        (map-put! item :comment
                  (agent-shell-annotation--read-comment (map-elt item :comment)))
        (agent-shell-annotation--update-overlay item))
    (let* ((bounds (if (use-region-p)
                       (agent-shell-annotation--line-bounds :start (region-beginning)
                                                            :end (region-end))
                     (agent-shell-annotation--line-bounds :start (point) :end (point))))
           ;; Leave out trailing blank lines, as they only separate the text
           ;; from its comment.
           (text (string-trim-right
                  (save-restriction
                    (widen)
                    (buffer-substring-no-properties (car bounds) (cdr bounds)))
                  (rx (one-or-more "\n" (zero-or-more blank))))))
      (when (string-blank-p text)
        (user-error "Nothing to annotate"))
      (let ((start (copy-marker (car bounds) t))
            (end (copy-marker (+ (car bounds) (length text))))
            (item (list (cons :comment nil)
                        (cons :text text)
                        (cons :location (agent-shell-annotation--make-location
                                         :start (car bounds)
                                         :end (+ (car bounds) (length text))))
                        (cons :placement 'exact)
                        (cons :overlay nil))))
        (map-put! item :comment (agent-shell-annotation--read-comment))
        (agent-shell-annotation--add-overlay :item item :start start :end end)
        ;; The buffer may have been redrawn while writing the comment.
        (when (agent-shell-annotation--changed-p item)
          (agent-shell-annotation--relocate-overlay item))
        (push item agent-shell-annotation--items))
      (deactivate-mark)
      (agent-shell-annotation-mode 1))))

;;;###autoload
(defalias 'agent-shell-annotate #'agent-shell-annotation-add)

(defun agent-shell-annotation-delete ()
  "Delete the annotation at point."
  (interactive)
  (agent-shell-annotation--restore-overlays)
  (let ((item (or (agent-shell-annotation--item-at-point)
                  (user-error "No annotation at point"))))
    (when (y-or-n-p (format "Delete comment \"%s\"? "
                            (truncate-string-to-width
                             (agent-shell--first-line (map-elt item :comment))
                             50 nil nil "…")))
      (agent-shell-annotation--remove-items (list item)))))

(defun agent-shell-annotation-clear-all ()
  "Delete all annotations in the current buffer."
  (interactive)
  (unless agent-shell-annotation--items
    (user-error "No annotations in this buffer"))
  (when (agent-shell-annotation--confirm-clear-all)
    (agent-shell-annotation-mode -1)))

(defun agent-shell-annotation--confirm-clear-all ()
  "Return non-nil if the user agrees to delete all of the buffer's annotations.

For example:

  Delete 3 comments (1 stale)? (y or n)"
  (y-or-n-p (format "Delete %s? " (agent-shell-annotation--buffer-count-label-text))))

(defun agent-shell-annotation-next ()
  "Move to the next annotation."
  (interactive)
  (agent-shell-annotation--restore-overlays)
  (goto-char (or (seq-find (lambda (start) (> start (line-end-position)))
                           (agent-shell-annotation--buffer-starts))
                 (user-error "No next annotation"))))

(defun agent-shell-annotation-previous ()
  "Move to the previous annotation."
  (interactive)
  (agent-shell-annotation--restore-overlays)
  (goto-char (or (seq-find (lambda (start) (< start (line-beginning-position)))
                           (reverse (agent-shell-annotation--buffer-starts)))
                 (user-error "No previous annotation"))))

(defun agent-shell-annotation-submit-all ()
  "Submit all annotations in the current buffer to the project's shell.

Asks first if any are stale, for example:

  Submit 3 comments (1 stale)? (y or n)

Switches to the shell, or its viewport, to follow progress.  While the
agent is working, stays in the buffer and submits as set by
`agent-shell-busy-submit-default-function' instead.

If there is already an unsent prompt, comments are added to it, leaving
it to you to submit."
  (interactive)
  (unless agent-shell-annotation--items
    (user-error "No annotations in this buffer"))
  (let* ((shell-buffer (agent-shell--shell-buffer))
         (text (agent-shell-annotation--make-buffer-context-text
                :agent-cwd (with-current-buffer shell-buffer
                             (agent-shell-cwd))))
         (label (agent-shell-annotation--buffer-count-label-text)))
    (when (or (not (seq-some #'agent-shell-annotation--stale-p
                             agent-shell-annotation--items))
              (y-or-n-p (format "Submit %s? " label)))
      (cond
       ((with-current-buffer shell-buffer
          (shell-maker-busy))
        (with-current-buffer shell-buffer
          (agent-shell--busy-submit :prompt text))
        (agent-shell-annotation--clear-from-context-text text))
       ((with-current-buffer shell-buffer
          (agent-shell--prompt-input))
        ;; The draft is in the shell, even when preferring the viewport.
        (let ((agent-shell-prefer-viewport-interaction nil))
          (agent-shell-insert :text text :shell-buffer shell-buffer))
        (message "Not submitted.  Added %s to your unsent prompt" label))
       ((and agent-shell-prefer-viewport-interaction
             (agent-shell-viewport--draft :shell-buffer shell-buffer))
        (agent-shell-insert :text text :shell-buffer shell-buffer)
        (message "Not submitted.  Added %s to your unsent prompt" label))
       (t
        (agent-shell-insert :text text :shell-buffer shell-buffer :submit t))))))

(defun agent-shell-annotation--remove-items (items)
  "Remove ITEMS from the current buffer's annotations."
  (seq-do #'agent-shell-annotation--delete-overlay items)
  (setq agent-shell-annotation--items
        (seq-difference agent-shell-annotation--items items #'eq))
  (unless agent-shell-annotation--items
    (agent-shell-annotation-mode -1)))

(cl-defun agent-shell-annotation--make-buffer-context-text (&key agent-cwd)
  "Return the current buffer's annotations as text, or nil if there are none.

Make paths relative to AGENT-CWD.

To remove the annotations later, pass the text to
`agent-shell-annotation--clear-from-context-text'.

For example:

  foo.el:42

  > (foo)

  Extract this"
  (when agent-shell-annotation--items
    (agent-shell-annotation--restore-overlays)
    (let* ((items (agent-shell-annotation--buffer-items))
           (text (mapconcat (lambda (item)
                              (agent-shell-annotation--make-item-text :item item :agent-cwd agent-cwd))
                            items
                            "\n\n")))
      (put-text-property 0 1 'agent-shell-annotation-source
                         (list (cons :buffer (current-buffer))
                               (cons :items items))
                         text)
      text)))

(defun agent-shell-annotation--clear-from-context-text (text)
  "Remove the annotations TEXT was made from.

Do nothing if TEXT is not from
`agent-shell-annotation--make-buffer-context-text'.

For example, with text made from two annotations in foo.el, remove both
from foo.el, leaving any added there since."
  (when-let* (((not (string-empty-p (or text ""))))
              (source (get-text-property 0 'agent-shell-annotation-source text))
              ((buffer-live-p (map-elt source :buffer))))
    (with-current-buffer (map-elt source :buffer)
      (agent-shell-annotation--remove-items (map-elt source :items)))))

(defun agent-shell-annotation--read-comment (&optional initial)
  "Read a comment from the minibuffer, starting from INITIAL."
  (let ((comment (string-trim (read-string "Comment: " initial))))
    (when (string-empty-p comment)
      (user-error "No comment given"))
    comment))

(defun agent-shell-annotation--buffer-count-label-text ()
  "Return a label with how many annotations the current buffer has.

For example:

  \"1 comment\"
  \"3 comments (1 stale)\""
  (let ((total (length agent-shell-annotation--items))
        (stale (seq-count #'agent-shell-annotation--stale-p
                          agent-shell-annotation--items)))
    (concat (format (if (= total 1) "%d comment" "%d comments") total)
            (when (> stale 0)
              (format " (%d stale)" stale)))))

(defun agent-shell-annotation--confirm-kill-buffer ()
  "Return non-nil if the current buffer may be killed.

Asks for confirmation when it has annotations, as killing it loses them,
unless running in batch mode.  For example:

  2 comments not sent.  Kill anyway? (y or n)

Added to `kill-buffer-query-functions' in annotated buffers."
  (or noninteractive
      (not agent-shell-annotation--items)
      (y-or-n-p (format "%s not sent.  Kill anyway?"
                        (agent-shell-annotation--buffer-count-label-text)))))

;; Keep asking after a major mode change, as annotations survive it.
(put 'agent-shell-annotation--confirm-kill-buffer 'permanent-local-hook t)

(defun agent-shell-annotation--confirm-kill-emacs ()
  "Return non-nil if Emacs may exit, given any buffers with annotations.

Asks once, however many buffers have annotations, listing them, unless
running in batch mode.

Added to `kill-emacs-query-functions' when a buffer is annotated."
  (let ((buffers (seq-filter (lambda (buffer)
                               (buffer-local-value 'agent-shell-annotation--items buffer))
                             (buffer-list))))
    (or noninteractive
        (not buffers)
        (agent-shell--confirm-exit
         :prompt "agent-shell: Comments not sent yet.  Exit anyway?"
         :listing-name "*agent-shell comments*"
         :entries (seq-map (lambda (buffer)
                             (list (cons :buffer buffer)
                                   (cons :summary (with-current-buffer buffer
                                                    (agent-shell-annotation--buffer-summary)))))
                           buffers)
         :display-function #'pop-to-buffer
         :help "Switch to buffer"))))

(defun agent-shell-annotation--buffer-summary ()
  "Return a listing of the current buffer's comments.

For example:

  Comments: 2

    1: \"Extract this\"
    2: \"Is this right?\""
  (format "Comments: %d

%s"
          (length agent-shell-annotation--items)
          (string-join (seq-map-indexed (lambda (item index)
                                          (format "  %d: \"%s\"" (1+ index) (map-elt item :comment)))
                                        (agent-shell-annotation--buffer-items))
                       "\n")))


;;; Locations

(defun agent-shell-annotation--resolve-handler ()
  "Return the first of `agent-shell-annotation-handlers' for the current buffer."
  (seq-find (lambda (handler)
              (funcall (map-elt handler :predicate)
                       (list (cons :buffer (current-buffer)))))
            agent-shell-annotation-handlers))

(cl-defun agent-shell-annotation--make-location (&key start end)
  "Return the location of the text between START and END.

That is, the location of its first line, with a :line-end if its last is
further down the same version of the same source.  For example, for lines
added by a commit:

  ((:file . \"/path/to/foo.el\")
   (:line . 42)
   (:revision . \"abc123\")
   (:line-end . 44))"
  (let* ((first (agent-shell-annotation--make-location-at start))
         (last (agent-shell-annotation--make-location-at end))
         (line-end (map-elt last :line)))
    (append first
            (when (and line-end
                       (> line-end (or (map-elt first :line) line-end))
                       (seq-every-p (lambda (key)
                                      (equal (map-elt first key) (map-elt last key)))
                                    '(:file :name :revision)))
              (list (cons :line-end line-end))))))

(defun agent-shell-annotation--make-location-at (position)
  "Return the location of the line at POSITION.

See `agent-shell-annotation-handlers' for its keys.  For example, for a
line removed by a commit:

  ((:file . \"/path/to/foo.el\")
   (:line . 42)
   (:revision . \"abc123^\"))"
  (save-excursion
    (save-restriction
      (widen)
      (goto-char position)
      (beginning-of-line)
      (let ((args (list (cons :buffer (current-buffer))
                        (cons :position (point)))))
        (or (funcall (map-elt (agent-shell-annotation--resolve-handler) :location) args)
            (agent-shell-annotation--make-buffer-location args))))))

(defun agent-shell-annotation--make-buffer-location (_args)
  "Return the location at point in a buffer with nothing else to go by.

For example:

  ((:line . 42))"
  (list (cons :line (line-number-at-pos nil t))))

(defun agent-shell-annotation--make-file-location (_args)
  "Return the location at point in a buffer visiting a file.

For example:

  ((:file . \"/path/to/foo.el\")
   (:line . 42))"
  (list (cons :file buffer-file-name)
        (cons :line (line-number-at-pos nil t))))

(defun agent-shell-annotation--make-magit-location (_args)
  "Return the location at point in a Magit diff, or nil if not in one.

Also return nil if Magit is too old to tell the line.  On a file's
heading, :line is nil.  On a hunk's, it is that of its first change.

For example, for a line added in the working tree:

  ((:file . \"/path/to/foo.el\")
   (:line . 42)
   (:revision . nil))"
  (when-let* (((fboundp 'magit-diff-hunk-line))
              ((magit-section-match '(file hunk)))
              (file (magit-file-at-point t)))
    (let ((removed (magit-diff-on-removed-line-p)))
      (list (cons :file file)
            (cons :line (when (magit-section-match 'hunk)
                          (save-excursion
                            ;; Use the first changed line for the heading, as
                            ;; Magit returns the one after.
                            (when (looking-at-p "@@")
                              (re-search-forward (rx bol (any "-+"))))
                            (magit-diff-hunk-line (magit-current-section) removed))))
            (cons :revision (agent-shell-annotation--make-magit-revision :removed removed))))))

(defun agent-shell-annotation--make-diff-location (_args)
  "Return the location at point in a `diff-mode' buffer, or nil if unknown.

That is, when not in a unified diff's hunk or its file is not found.

For example, for a line added in the working tree:

  ((:file . \"/path/to/foo.el\")
   (:line . 42)
   (:revision . nil))"
  (let ((position (point))
        (removed (looking-at-p "-"))
        (revisions (bound-and-true-p diff-vc-revisions)))
    (save-excursion
      (end-of-line)
      (when-let* (((re-search-backward diff-hunk-header-re-unified nil t))
                  (hunk-line (string-to-number (match-string (if removed 1 3))))
                  (hunk-start (line-beginning-position 2))
                  ((< position (save-excursion
                                 (diff-end-of-hunk 'unified)
                                 (point))))
                  (file (diff-find-file-name nil t)))
        (list (cons :file (expand-file-name file))
              (cons :line (if (> position hunk-start)
                              (+ hunk-line
                                 (how-many (if removed "^[- \n]" "^[+ \n]")
                                           hunk-start position))
                            hunk-line))
              (cons :revision (if removed
                                  (or (seq-elt revisions 0) 'old)
                                (seq-elt revisions 1))))))))

(cl-defun agent-shell-annotation--make-magit-revision (&key removed)
  "Return the :revision of a line in the current Magit diff.

REMOVED is non-nil for lines the diff removes.  For example, when added
and when REMOVED:

  Commit abc123        => \"abc123\", \"abc123^\"
  Range main..feature  => \"feature\", \"main\"
  Range main...feature => \"feature\", \"main...feature\"
  HEAD to working tree => nil, \"HEAD\"
  Staged changes       => `staged', `old'
  Unstaged changes     => nil, `old'"
  (let ((revision (bound-and-true-p magit-buffer-revision))
        (range (bound-and-true-p magit-buffer-diff-range)))
    (cond
     (revision
      (if removed (concat revision "^") revision))
     ((string-search ".." (or range ""))
      (let ((ends (seq-map (lambda (end)
                             (if (string-empty-p end) "HEAD" end))
                           (split-string range (rx ".." (optional "."))))))
        (cond ((not removed) (seq-elt ends 1))
              ;; From where both diverged, rather than from the first.
              ((string-search "..." range) range)
              (t (seq-first ends)))))
     (removed
      (or range 'old))
     ((eq (magit-diff-type) 'staged)
      'staged))))


;;; Overlays

(cl-defun agent-shell-annotation--line-bounds (&key start end)
  "Return bounds of the full lines between START and END as (START . END).

An END at the beginning of a line does not include that line.

For example, in a buffer with \"one\\ntwo\\nthree\":

  :start 2 :end 6 => (1 . 8)
  :start 2 :end 5 => (1 . 4)"
  (save-excursion
    (save-restriction
      (widen)
      (cons (progn (goto-char start)
                   (line-beginning-position))
            (progn (goto-char end)
                   (when (and (> end start) (bolp))
                     (backward-char))
                   (line-end-position))))))

(defun agent-shell-annotation--overlay-bounds (item)
  "Return bounds of the lines ITEM is on as (START . END), or nil if gone.

For example, (5 . 8) for an annotation on the second line of a buffer
with \"one\\ntwo\"."
  (when-let* ((overlay (map-elt item :overlay))
              ((overlay-buffer overlay)))
    (agent-shell-annotation--line-bounds :start (overlay-start overlay)
                                         :end (overlay-end overlay))))

(defun agent-shell-annotation--stale-p (item)
  "Return non-nil if ITEM may no longer be on the text it is about."
  (or (eq (map-elt item :placement) 'guessed)
      (agent-shell-annotation--changed-p item)))

(defun agent-shell-annotation--changed-p (item)
  "Return non-nil if the text ITEM is about has changed or is gone."
  (let ((bounds (agent-shell-annotation--overlay-bounds item)))
    (save-restriction
      (widen)
      (not (and bounds
                (equal (buffer-substring-no-properties (car bounds) (cdr bounds))
                       (map-elt item :text)))))))

(defun agent-shell-annotation--buffer-starts ()
  "Return the sorted start positions of displayed annotations."
  (seq-keep (lambda (item)
              (car (agent-shell-annotation--overlay-bounds item)))
            (agent-shell-annotation--buffer-items)))

(defun agent-shell-annotation--buffer-items ()
  "Return annotations by position, followed by those whose text is gone."
  (seq-sort-by (lambda (item)
                 (or (car (agent-shell-annotation--overlay-bounds item))
                     most-positive-fixnum))
               #'<
               (reverse agent-shell-annotation--items)))

(defun agent-shell-annotation--item-at-point ()
  "Return the annotation on the current line, or nil if there is none."
  (seq-find (lambda (item)
              (when-let* ((bounds (agent-shell-annotation--overlay-bounds item)))
                (<= (car bounds) (point) (cdr bounds))))
            agent-shell-annotation--items))

(cl-defun agent-shell-annotation--add-overlay (&key item start end)
  "Add an overlay displaying ITEM on the text between START and END."
  (agent-shell-annotation--delete-overlay item)
  (let ((overlay (make-overlay start end nil t)))
    ;; Lets a redrawn buffer be told apart by its overlays being gone.
    (overlay-put overlay 'evaporate t)
    (map-put! item :overlay overlay)
    (agent-shell-annotation--update-overlay item)))

(defun agent-shell-annotation--update-overlay (item)
  "Update ITEM's overlay to show its comment below its text."
  (when-let* ((overlay (map-elt item :overlay))
              ((overlay-buffer overlay)))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (overlay-end overlay))
        (let ((rendered (agent-shell-annotation--make-card-text
                         :comment (map-elt item :comment)
                         :stale (agent-shell-annotation--stale-p item)
                         :line-face (overlay-get overlay 'face)
                         :blank-below (and (zerop (forward-line))
                                           (looking-at-p (rx (zero-or-more blank) eol))))))
          ;; Avoids needless redisplays, as this runs after every command.
          (unless (equal-including-properties
                   rendered (overlay-get overlay 'after-string))
            (overlay-put overlay 'after-string rendered)))))))

(defun agent-shell-annotation--on-post-command ()
  "Highlight the text of the annotation at point, and no other.

Also redraw comments that became stale or whose surroundings changed.

Added to `post-command-hook' in annotated buffers."
  (let ((current (agent-shell-annotation--item-at-point)))
    (seq-do (lambda (item)
              (overlay-put (map-elt item :overlay) 'face
                           (when (eq item current)
                             'agent-shell-annotation-selected-text))
              (agent-shell-annotation--update-overlay item))
            agent-shell-annotation--items)))

;; Keep highlighting after a major mode change, as annotations survive it.
(put 'agent-shell-annotation--on-post-command 'permanent-local-hook t)

(cl-defun agent-shell-annotation--make-card-text (&key comment stale line-face blank-below)
  "Return a card showing COMMENT, as text to display after the end of a line.

The card has a bar on its left and a blank line on either side.
BLANK-BELOW is non-nil if there is already one below.  LINE-FACE is the
face to end the line it follows with, if any.  STALE is non-nil to label
the comment as such.

For example, \"foo\\nbar\" is displayed as:

  |
  |  Me  foo
  |      bar
  |

or when STALE:

  |
  |  Me (stale)  foo
  |              bar
  |"
  ;; Inherit from default to prevent the line's own colors, for example
  ;; those of a diff, from showing around and in the comment.
  (let* ((padding-face '(:inherit default :extend t))
         (card-face '(:inherit (agent-shell-annotation-card default) :extend t))
         (label (concat (propertize "Me" 'face 'agent-shell-annotation-card-me-label)
                        (when stale
                          (propertize " (stale)" 'face 'agent-shell-secondary))
                        "  "))
         (prefix (concat (propertize " " 'face 'agent-shell-annotation-card-bar)
                         (propertize "  " 'face card-face)))
         ;; Aligns with the text following the label.
         (comment-prefix (concat prefix
                                 (propertize (make-string (length label) ?\s)
                                             'face card-face)))
         ;; The last line ends with the one the comment follows, so needs
         ;; covering up to the end of the window.
         (filler (propertize " " 'display '(space :align-to right)))
         (card (concat
                (propertize (concat "\n" label) 'line-prefix prefix)
                (propertize comment
                            'line-prefix comment-prefix
                            'wrap-prefix comment-prefix)
                "\n"
                (propertize (if blank-below filler "\n") 'line-prefix prefix))))
    (add-face-text-property 0 (length card) card-face t card)
    (concat
     ;; The cursor property keeps the cursor at the end of the line rather
     ;; than after the comment.
     (propertize " " 'cursor t 'face line-face)
     (propertize "\n" 'face line-face)
     (propertize "\n" 'face padding-face)
     card
     (unless blank-below
       (propertize filler 'face padding-face)))))

(defun agent-shell-annotation--delete-overlay (item)
  "Delete ITEM's overlay, if any."
  (when-let* ((overlay (map-elt item :overlay)))
    (delete-overlay overlay)))

(defun agent-shell-annotation--on-refresh ()
  "Restore overlays after the current buffer is redrawn.

Added to the :refresh-hook of `agent-shell-annotation-handlers'."
  (agent-shell-annotation--restore-overlays :redrawn t))

(cl-defun agent-shell-annotation--restore-overlays (&key redrawn)
  "Restore overlays of annotations whose text is no longer where it was.

That is, those whose text was removed, as it may be back after undoing.
When REDRAWN is non-nil, also those on text that changed.  Otherwise it
was edited, so leave them where they are."
  (seq-do (lambda (item)
            (when (if redrawn
                      (agent-shell-annotation--changed-p item)
                    (not (agent-shell-annotation--overlay-bounds item)))
              (agent-shell-annotation--relocate-overlay item)))
          agent-shell-annotation--items))

(defun agent-shell-annotation--relocate-overlay (item)
  "Move ITEM's overlay to where its text is now, if found.

Text found more than once resolves to the one nearest to ITEM's line.
Unless it is on that same line, ITEM's placement is guessed, as it may be
on the wrong one.

For example, for an ITEM on line 5:

  Text now only on line 8   => line 8
  Text now on lines 2 and 5 => line 5
  Text now on lines 2 and 6 => line 6, guessed"
  (when-let* ((matches (agent-shell-annotation--find-matches item))
              (nearest (seq-first (seq-sort-by (lambda (match)
                                                 (map-elt match :distance))
                                               #'< matches))))
    (map-put! item :placement
              (if (or (zerop (map-elt nearest :distance))
                      (length= matches 1))
                  'exact
                'guessed))
    (agent-shell-annotation--add-overlay
     :item item
     :start (map-elt nearest :start)
     :end (+ (map-elt nearest :start) (length (map-elt item :text))))))

(defun agent-shell-annotation--find-matches (item)
  "Return where ITEM's text is found, with the distance to ITEM's line.

Only consider matches in the same version of the same source, as buffers
may be reused to show another.

For example, for text on lines 2 and 5, annotated on the latter:

  (((:start . 10) (:distance . 3))
   ((:start . 40) (:distance . 0)))"
  (let ((case-fold-search nil)
        (location (map-elt item :location))
        (matches nil))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (search-forward (map-elt item :text) nil t)
          ;; Handlers may search too, changing the match data.
          (let ((start (match-beginning 0)))
            (when-let* (((eolp))
                        ((save-excursion (goto-char start) (bolp)))
                        (candidate (agent-shell-annotation--make-location-at start))
                        ((seq-every-p (lambda (key)
                                        (equal (map-elt candidate key)
                                               (map-elt location key)))
                                      '(:file :name)))
                        ((or (equal (map-elt candidate :revision)
                                    (map-elt location :revision))
                             ;; Changes may be staged after annotating them.
                             (not (or (stringp (map-elt candidate :revision))
                                      (stringp (map-elt location :revision)))))))
              (push (list (cons :start start)
                          (cons :distance (abs (- (or (map-elt candidate :line) 0)
                                                  (or (map-elt location :line) 0)))))
                    matches))
            ;; Matches may overlap, for example repeated lines.
            (goto-char start)
            (forward-line 1)))))
    (nreverse matches)))


;;; Formatting

(cl-defun agent-shell-annotation--make-item-text (&key item agent-cwd)
  "Return ITEM as text for the agent, with paths relative to AGENT-CWD.

Quotes the text as it was when commented on, even if it has since
changed.  For example:

  foo.el:42

  > (foo)

  Extract this"
  (format "%s

%s

%s"
          (agent-shell-annotation--make-location-text :item item :agent-cwd agent-cwd)
          (agent-shell--block-quote (map-elt item :text))
          (map-elt item :comment)))

(cl-defun agent-shell-annotation--make-location-text (&key item agent-cwd)
  "Return where ITEM is, with its path relative to AGENT-CWD.

For example:

  \"foo.el\"
  \"foo.el:42\"
  \"foo.el:42-44\"
  \"foo.el:42 (in abc123)\"
  \"foo.el:42 (staged)\"
  \"https://example.com, line 42\"
  \"buffer *Help*, line 42\""
  (let* ((bounds (agent-shell-annotation--overlay-bounds item))
         ;; Lines shift as the buffer is edited.
         (location (if bounds
                       (agent-shell-annotation--make-location :start (car bounds)
                                                              :end (cdr bounds))
                     (map-elt item :location)))
         (file (map-elt location :file))
         (line (map-elt location :line))
         (line-end (map-elt location :line-end))
         (revision (map-elt location :revision))
         (label (concat (if file
                            (agent-shell-annotation--relative-path
                             :file file :agent-cwd agent-cwd)
                          (or (map-elt location :name)
                              (format "buffer %s" (buffer-name))))
                        (when line
                          (format (if file ":%s" ", line %s") line))
                        (when line-end
                          (format "-%s" line-end)))))
    (cond
     ((stringp revision)
      (format "%s (in %s)" label revision))
     ((eq revision 'staged)
      (format "%s (staged)" label))
     ;; Only link to lines known to be in the file as it is now.
     ((and file
           bounds
           (not revision)
           (file-exists-p file))
      (agent-shell--make-file-link
       :label label
       :file file
       :line-start line
       :line-end (or line-end line)
       :hint "open file"))
     (t
      label))))

(cl-defun agent-shell-annotation--relative-path (&key file agent-cwd)
  "Return FILE relative to AGENT-CWD if inside it, or unchanged otherwise.

For example, with \"/project/\" as AGENT-CWD:

  \"/project/src/foo.el\" => \"src/foo.el\"
  \"/other/foo.el\" => \"/other/foo.el\""
  (if (and agent-cwd (file-in-directory-p file agent-cwd))
      ;; Either may be reached through a symlink.
      (file-relative-name (file-truename file) (file-truename agent-cwd))
    file))

(provide 'agent-shell-annotation)

;;; agent-shell-annotation.el ends here
