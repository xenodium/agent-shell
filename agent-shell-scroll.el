;;; agent-shell-scroll.el --- Follow output or hold the view -*- lexical-binding: t; -*-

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
;; Decides, for each window showing a shell or viewport, whether output
;; keeps the end in view or leaves the view where the user scrolled it.
;;
;; Take `agent-shell--window-positions' before changing the buffer and
;; hand it to `agent-shell--restore-window-positions' after.
;;
;; For interactive edits, pair `agent-shell--record-following-windows'
;; with `agent-shell--pin-following-windows'.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues

;;; Code:

(require 'agent-shell-prompt)
(require 'map)
(require 'seq)
(require 'shell-maker)

(declare-function agent-shell-chat--relabel-buffer "agent-shell-chat-mode")

(defvar agent-shell-chat--labeled)

(defun agent-shell--pin-end-to-window-bottom (&optional windows)
  "Show the end of the current buffer at the bottom of WINDOWS.

WINDOWS defaults to those with point at the end.  A buffer too short to
fill its window still starts at the top.
Leaves a window alone if pinning would hide its point (such as a draft
taller than the window).

Leaves a single blank line below the end, so scrolling back by a couple
of lines hides it, which stops following (see
`agent-shell--window-scroll-action').  For example, in a window six
lines tall:

  before          after

  | line 5   |    | line 4   |
  | line 6   |    | line 5   |
  | line 7   |    | line 6   |
  | > prompt |    | line 7   |
  |          |    | > prompt |
  |          |    |          |"
  (dolist (window (or windows
                      (seq-filter (lambda (window)
                                    (= (window-point window) (point-max)))
                                  (get-buffer-window-list nil 'no-mini 'visible))))
    (with-selected-window window
      ;; Not using `recenter': until the next redisplay, it has point moved
      ;; to the middle of the window if hidden.  That's so for a permission
      ;; request's button while chat mode has yet to redraw its labels.
      (when-let* ((start (agent-shell--window-start-displaying-buffer-end))
                  ((<= start (window-point window))))
        (set-window-vscroll window 0 t)
        (set-window-start window start t)
        (set-window-parameter window 'agent-shell--pinned-start
                              (copy-marker (window-start window)))))))

(defun agent-shell--window-start-displaying-buffer-end ()
  "Return the `window-start' displaying the buffer's end at the bottom.

For the selected window.  Leaves a blank line below the end, plus
`scroll-margin' lines.  Measures in pixels, as rows with chat mode
labels or images are taller.

For example, returns the start of line 6 for a ten line buffer in a
window six lines tall."
  (save-excursion
    (goto-char (point-max))
    (let* ((above (max 0 (- (window-body-height nil t)
                            (line-pixel-height)
                            (* (1+ scroll-margin) (default-line-height)))))
           ;; (WIDTH HEIGHT START) of the rows covering ABOVE pixels.
           (size (window-text-pixel-size nil (cons (point-max) (- above))
                                         (point-max) nil nil nil t)))
      (goto-char (or (nth 2 size) (point-min)))
      ;; The first row may be there only in part.
      (when (> (nth 1 size) above)
        (vertical-motion 1))
      (point))))

(defun agent-shell--window-jump-target (window)
  "Return the marker WINDOW jumped to, or nil once point moved off it.

For example, returns a marker at 100 after
`agent-shell--jump-to-position' took WINDOW there, and nil once point is
at 90."
  (when-let* ((target (window-parameter window 'agent-shell--jump-target))
              ((eq (marker-buffer target) (window-buffer window)))
              ((= target (window-point window))))
    target))

(defun agent-shell--show-jump-target (window)
  "Show what WINDOW jumped to, with as much as fits of what follows.

Redisplay alone may leave the row point is on mostly out of view.

For example, in a window six lines tall, having jumped to \"[ Allow ]\":

  end fits        end doesn't fit

  | line 8    |   | line 8    |
  | line 9    |   | line 9    |
  | [ Allow ] |   | [ Allow ] |
  | line 11   |   | line 11   |
  | > prompt  |   | line 12   |
  |           |   | line 13   |"
  (with-selected-window window
    (goto-char (window-parameter window 'agent-shell--jump-target))
    (set-window-vscroll window 0 t)
    (set-window-start window
                      (min (agent-shell--window-start-displaying-buffer-end)
                           (save-excursion
                             (vertical-motion -2)
                             (point)))
                      t)
    (set-window-parameter window 'agent-shell--pinned-start
                          (copy-marker (window-start window)))))

(defun agent-shell--window-scrolled-back-p (window)
  "Return non-nil if WINDOW was scrolled back since last pinned.

For example, pinned with line 40 at the top, a window now starting at
line 38 was scrolled back.  Resizing it leaves its start alone."
  (when-let* ((pinned-start (window-parameter window 'agent-shell--pinned-start))
              ((eq (marker-buffer pinned-start) (window-buffer window))))
    (< (window-start window) pinned-start)))

(defun agent-shell--window-scroll-action (window)
  "Return what output does to WINDOW, showing the current buffer.

  `jump'    Keep what WINDOW jumped to in view, like a permission request.
  `follow'  Keep the end in view.  Point is at the end, or in the live
            prompt's input with the end in view.
  `hold'    Keep the view still.  The window was scrolled back, and
            redisplay could otherwise chase point.
  nil       Leave it to redisplay, which holds the view for point up in
            the output and follows point in a draft taller than WINDOW.

For example, in a buffer ending in \"Claude> list\", with the end in
view, point after \"li\" returns `follow'.  Scrolled back a page, with
point up in the output, returns `hold'."
  ;; Checked first to skip a visibility check per insertion.
  (unless shell-maker-inhibit-auto-scroll
    (let ((point (window-point window))
          (input-start (agent-shell--prompt-input-start))
          (end-visible (pos-visible-in-window-p (point-max) window)))
      (cond
       ((and (agent-shell--window-jump-target window)
             (not (agent-shell--window-scrolled-back-p window)))
        'jump)
       ((= point (point-max))
        ;; The end can also be out of view after resizing the window, or
        ;; jumping to the end without a redisplay since.
        (if (and (not end-visible)
                 (pos-visible-in-window-p point window t)
                 (agent-shell--window-scrolled-back-p window))
            'hold
          'follow))
       ((and input-start (>= point input-start))
        (when end-visible 'follow))
       ((and (agent-shell--window-scrolled-back-p window)
             ;; Point out of view was moved since the last redisplay, which
             ;; has yet to scroll to it.
             (pos-visible-in-window-p point window t))
        'hold)))))

(defun agent-shell--window-positions ()
  "Return the position of each window showing the current buffer.

Take it before changing the buffer, for
`agent-shell--restore-window-positions' to restore after.  Returns a
list of alists like:

  (((:window . #<window 3>)
    (:action . follow)
    (:start . 3021)
    (:vscroll . 0)
    (:from-end . 4)))

:action is as returned by `agent-shell--window-scroll-action', :vscroll
is in pixels and :from-end is how far point is from the end."
  (save-restriction
    (widen)
    (seq-map (lambda (window)
               `((:window . ,window)
                 (:action . ,(agent-shell--window-scroll-action window))
                 (:start . ,(window-start window))
                 (:vscroll . ,(window-vscroll window t))
                 (:from-end . ,(- (point-max) (window-point window)))))
             (get-buffer-window-list nil 'no-mini 'visible))))

(defun agent-shell--restore-window-positions (positions)
  "Show the jump, follow the end or hold the view in windows in POSITIONS.

POSITIONS is as returned by `agent-shell--window-positions'."
  (dolist (position positions)
    (when-let* ((window (map-elt position :window))
                ((window-live-p window))
                ((eq (window-buffer window) (current-buffer))))
      (pcase (map-elt position :action)
        ('jump
         (agent-shell--show-jump-target window))
        ('follow
         (set-window-point window (- (point-max) (map-elt position :from-end)))
         (agent-shell--pin-end-to-window-bottom (list window)))
        ('hold
         (set-window-start window (map-elt position :start) t)
         (set-window-vscroll window (map-elt position :vscroll) t t)
         ;; Redisplay scrolls to a point out of view, so bring it back in.
         ;; Forcing the start instead would also override whatever moves
         ;; point next, like jumping to a permission request.
         (unless (pos-visible-in-window-p (window-point window) window)
           (with-selected-window window
             (goto-char (window-start))
             (vertical-motion (/ (window-body-height) 2)))))
        (_
         (set-window-start window (map-elt position :start) t))))))

(defun agent-shell--jump-to-position (position)
  "Move point to POSITION in every window showing the current buffer.

Covers all frames, so POSITION is revealed even when the window showing
it is not the selected one (a bare `goto-char' would only move point in
the selected window).  Windows scrolled back leave where they were.

Output keeps POSITION in view until point moves off it or the window is
scrolled back."
  (goto-char position)
  ;; The live prompt's label hides text just added above it until redrawn,
  ;; and redisplay moves a hidden point elsewhere.
  (when agent-shell-chat--labeled
    (agent-shell-chat--relabel-buffer (current-buffer)))
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-parameter window 'agent-shell--pinned-start nil)
    (set-window-point window position)
    (if (= position (point-max))
        (set-window-parameter window 'agent-shell--jump-target nil)
      (set-window-parameter window 'agent-shell--jump-target (copy-marker position t))
      (agent-shell--show-jump-target window))))

(defvar-local agent-shell--pre-command-scroll-state nil
  "Following windows and edit tick captured before a command.

An alist like:

  ((:tick . 42)
   (:windows . (#<window 3>)))")

(defun agent-shell--record-following-windows ()
  "Snapshot the edit tick and following windows before a command runs.

Pair on `pre-command-hook' with `agent-shell--pin-following-windows'."
  (setq agent-shell--pre-command-scroll-state
        (save-restriction
          (widen)
          (when-let* ((windows (seq-filter
                                (lambda (window)
                                  (eq (agent-shell--window-scroll-action window) 'follow))
                                (get-buffer-window-list nil 'no-mini 'visible))))
            `((:tick . ,(buffer-chars-modified-tick))
              (:windows . ,windows))))))

(defun agent-shell--pin-following-windows ()
  "Pin following windows after an edit pushes the buffer end out of view.

Pair on `post-command-hook' with `agent-shell--record-following-windows'.
For example, typing in the middle of a draft that wraps past the window
bottom pins the end back in view as long as point still fits."
  (when-let* ((state (prog1 agent-shell--pre-command-scroll-state
                       (setq agent-shell--pre-command-scroll-state nil)))
              ((/= (buffer-chars-modified-tick) (map-elt state :tick)))
              (windows (seq-filter
                        (lambda (window)
                          (and (window-live-p window)
                               (eq (window-buffer window) (current-buffer))
                               (not (pos-visible-in-window-p (point-max) window))))
                        (map-elt state :windows))))
    (agent-shell--pin-end-to-window-bottom windows)))

(provide 'agent-shell-scroll)

;;; agent-shell-scroll.el ends here
