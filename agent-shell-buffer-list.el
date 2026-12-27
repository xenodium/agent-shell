;;; agent-shell-buffer-list.el --- List agent-shell buffers. -*- lexical-binding: t; -*-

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
;; `agent-shell-list-buffers' lists every shell in a `tabulated-list-mode'
;; buffer that keeps itself up to date.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'tabulated-list)

(declare-function agent-shell--shell-buffer-rows "agent-shell")
(declare-function agent-shell--status-face "agent-shell")
(declare-function agent-shell--format-relative-time "agent-shell")
(declare-function agent-shell--truncate-location "agent-shell")
(declare-function agent-shell-last-activity-time "agent-shell")
(declare-function agent-shell-rename-session "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function agent-shell-viewport--buffer "agent-shell-viewport")

(defvar agent-shell-mode-hook)
(defvar agent-shell-prefer-viewport-interaction)

(defvar agent-shell-buffer-list--buffer-name "*Agent Shells*"
  "Name of the buffer `agent-shell-list-buffers' displays.")

(defvar agent-shell-buffer-list--refresh-timer nil
  "Timer for the pending refresh of the shell list, if any.")

(defvar agent-shell-buffer-list--clock-timer nil
  "Timer refreshing the shell list every minute, keeping its Active column current.")

(defvar-local agent-shell-buffer-list--marked nil
  "Shell buffers marked in the shell list.")

(defvar-local agent-shell-buffer-list--full-names nil
  "Non-nil when the shell list shows full buffer names.

See `agent-shell-buffer-list-toggle-full-names'.")

(defvar-local agent-shell-buffer-list--subscriptions nil
  "Alist of shell buffers to the event subscriptions keeping the list current.")

(defvar-keymap agent-shell-buffer-list-mode-map
  :doc "Keymap for `agent-shell-buffer-list-mode'."
  :parent tabulated-list-mode-map
  "RET" #'agent-shell-buffer-list-visit
  "m" #'agent-shell-buffer-list-mark
  "M" #'agent-shell-buffer-list-mark-all
  "A" #'agent-shell-buffer-list-mark-all
  "u" #'agent-shell-buffer-list-unmark
  "U" #'agent-shell-buffer-list-unmark-all
  "t" #'agent-shell-buffer-list-toggle-marks
  "k" #'agent-shell-buffer-list-kill
  "R" #'agent-shell-buffer-list-rename
  "(" #'agent-shell-buffer-list-toggle-full-names)

(define-derived-mode agent-shell-buffer-list-mode tabulated-list-mode "Agent Shells"
  "Major mode listing agent shells, as shown by `agent-shell-list-buffers'.

\\{agent-shell-buffer-list-mode-map}"
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Active" . nil))
  (setq tabulated-list-printer #'agent-shell-buffer-list--print-entry)
  (add-hook 'tabulated-list-revert-hook #'agent-shell-buffer-list--refresh-entries nil t)
  (add-hook 'agent-shell-mode-hook #'agent-shell-buffer-list--schedule-refresh)
  ;; Column widths follow the window's (see
  ;; `agent-shell-buffer-list--refresh-entries').
  (add-hook 'window-size-change-functions
            #'agent-shell-buffer-list--schedule-refresh nil t)
  (unless (timerp agent-shell-buffer-list--clock-timer)
    (setq agent-shell-buffer-list--clock-timer
          (run-with-timer 60 60 #'agent-shell-buffer-list--on-clock-timer)))
  (add-hook 'kill-buffer-hook #'agent-shell-buffer-list--clean-up nil t))

;;;###autoload
(defun agent-shell-list-buffers ()
  "Display a list of all agent shells, with their status, activity and title.

Mark shells with \\<agent-shell-buffer-list-mode-map>\\[agent-shell-buffer-list-mark] \
and kill them with \\[agent-shell-buffer-list-kill].  The list
updates as shells start, change status or title, and get killed."
  (interactive)
  (let ((buffer (get-buffer-create agent-shell-buffer-list--buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'agent-shell-buffer-list-mode)
        (agent-shell-buffer-list-mode))
      (revert-buffer))
    (pop-to-buffer buffer)))

(defun agent-shell-buffer-list--refresh-entries ()
  "Set the shell list's columns and entries from the open shells.

Title takes whatever width the other columns leave, so Location ends
flush with the window's right edge.  Locations longer than a third of
the window lose their start (see `agent-shell--truncate-location').

With `agent-shell-buffer-list--full-names', Name shows full buffer
names, which tell shells apart on their own, so Title is left out and
Name takes its width instead.

Also subscribes to each newly listed shell's events, so the list
refreshes when they change."
  (let* ((rows (agent-shell--shell-buffer-rows :buffers (agent-shell-buffers)))
         (show-icons (seq-some (lambda (row) (map-elt row :icon)) rows))
         (show-titles (not agent-shell-buffer-list--full-names))
         (window-width (if-let* ((window (get-buffer-window (current-buffer) t)))
                           (window-width window)
                         (frame-width)))
         (names (mapcar (lambda (row)
                          (if agent-shell-buffer-list--full-names
                              (buffer-name (map-elt row :buffer))
                            (map-elt row :name)))
                        rows))
         (locations (mapcar (lambda (row)
                              (agent-shell--truncate-location
                               :location (map-elt row :location)
                               :max-width (/ window-width 3)))
                            rows))
         (name-width (apply #'max 4 (mapcar #'string-width names)))
         (status-width (apply #'max 6 (mapcar (lambda (row)
                                                 (length (map-elt row :status)))
                                               rows)))
         (actives (mapcar (lambda (row)
                            (or (agent-shell--format-relative-time
                                 (map-elt row :last-activity-time))
                                ""))
                          rows))
         (active-width (apply #'max 6 (mapcar #'length actives)))
         (location-width (apply #'max 8 (mapcar #'string-width locations)))
         ;; Each column but the last is followed by a space, and the
         ;; last line character is left free so lines don't wrap.
         (flexible-width (max 5 (- window-width tabulated-list-padding
                                   (if show-icons 3 0)
                                   (if show-titles (1+ name-width) 0)
                                   (1+ status-width) (1+ active-width) 1
                                   location-width 1))))
    (setq agent-shell-buffer-list--marked
          (seq-filter #'buffer-live-p agent-shell-buffer-list--marked))
    ;; Sorting by a missing column errors.
    (when (and (not show-titles)
               (equal (car tabulated-list-sort-key) "Title"))
      (setq tabulated-list-sort-key '("Active" . nil)))
    (setq tabulated-list-format
          (vconcat
           (when show-icons
             '(("" 2 nil)))
           `(("Name" ,(if show-titles name-width flexible-width) t)
             ("Status" ,status-width t)
             ;; Most recently active first.
             ("Active" ,active-width
              ,(lambda (a b)
                 (time-less-p (or (agent-shell-last-activity-time :shell-buffer (car b)) 0)
                              (or (agent-shell-last-activity-time :shell-buffer (car a)) 0)))
              :right-align t))
           (when show-titles
             `(("Title" ,flexible-width t)))
           `(("Location" ,location-width
              ,(lambda (a b)
                 (string< (buffer-local-value 'default-directory (car a))
                          (buffer-local-value 'default-directory (car b))))
              :right-align t))))
    (setq tabulated-list-entries
          (seq-mapn (lambda (row name active location)
                      (list (map-elt row :buffer)
                            (vconcat
                             (when show-icons
                               (list (or (map-elt row :icon) "")))
                             (list (propertize name 'face 'agent-shell-buffer-name)
                                   (propertize (map-elt row :status)
                                               'face (agent-shell--status-face
                                                      (map-elt row :status)))
                                   (propertize active 'face 'agent-shell-session-date))
                             (when show-titles
                               (list (propertize (map-elt row :title)
                                                 'face 'agent-shell-session-title)))
                             (list (propertize location
                                               'face 'agent-shell-session-directory)))))
                    rows names actives locations))
    (tabulated-list-init-header)
    (agent-shell-buffer-list--subscribe
     :shell-buffers (mapcar (lambda (row) (map-elt row :buffer)) rows))))

(cl-defun agent-shell-buffer-list--subscribe (&key shell-buffers)
  "Refresh the shell list on events from SHELL-BUFFERS not yet subscribed to.

Forgets the subscriptions of shells no longer open."
  (setq agent-shell-buffer-list--subscriptions
        (seq-filter (lambda (subscription)
                      (buffer-live-p (car subscription)))
                    agent-shell-buffer-list--subscriptions))
  (dolist (shell-buffer shell-buffers)
    (unless (assq shell-buffer agent-shell-buffer-list--subscriptions)
      (push (cons shell-buffer
                  (mapcar (lambda (event)
                            (agent-shell-subscribe-to
                             :shell-buffer shell-buffer
                             :event event
                             :on-event #'agent-shell-buffer-list--schedule-refresh))
                          '(status-changed session-title-changed clean-up)))
            agent-shell-buffer-list--subscriptions))))

(defun agent-shell-buffer-list--schedule-refresh (&rest _)
  "Refresh the shell list once the current command finishes.

Deferred so a killed shell is gone by then, and so a burst of events
refreshes the list just once."
  (when (and (get-buffer agent-shell-buffer-list--buffer-name)
             (not (timerp agent-shell-buffer-list--refresh-timer)))
    (setq agent-shell-buffer-list--refresh-timer
          (run-with-timer 0 nil #'agent-shell-buffer-list--refresh))))

(defun agent-shell-buffer-list--on-clock-timer ()
  "Refresh the shell list if it's on display, so its Active column stays current."
  (when-let* ((buffer (get-buffer agent-shell-buffer-list--buffer-name))
              ((get-buffer-window buffer t)))
    (agent-shell-buffer-list--schedule-refresh)))

(defun agent-shell-buffer-list--refresh ()
  "Refresh the shell list, keeping point on the same shell."
  (setq agent-shell-buffer-list--refresh-timer nil)
  (when-let* ((buffer (get-buffer agent-shell-buffer-list--buffer-name)))
    (with-current-buffer buffer
      (revert-buffer))))

(defun agent-shell-buffer-list--clean-up ()
  "Stop keeping the shell list current, as its buffer is being killed."
  (map-do (lambda (shell-buffer subscriptions)
            (when (buffer-live-p shell-buffer)
              (with-current-buffer shell-buffer
                (dolist (subscription subscriptions)
                  (agent-shell-unsubscribe :subscription subscription)))))
          agent-shell-buffer-list--subscriptions)
  (remove-hook 'agent-shell-mode-hook #'agent-shell-buffer-list--schedule-refresh)
  (when (timerp agent-shell-buffer-list--refresh-timer)
    (cancel-timer agent-shell-buffer-list--refresh-timer)
    (setq agent-shell-buffer-list--refresh-timer nil))
  (when (timerp agent-shell-buffer-list--clock-timer)
    (cancel-timer agent-shell-buffer-list--clock-timer)
    (setq agent-shell-buffer-list--clock-timer nil)))

(defun agent-shell-buffer-list--print-entry (id cols)
  "Print the shell list entry ID with COLS, tagged with * when marked."
  (let ((start (point)))
    (tabulated-list-print-entry id cols)
    (when (memq id agent-shell-buffer-list--marked)
      (save-excursion
        (goto-char start)
        (tabulated-list-put-tag "*")))))

(defun agent-shell-buffer-list--shell-at-point ()
  "Return the shell buffer listed at point, or signal a `user-error'."
  (or (tabulated-list-get-id)
      (user-error "No shell on this line")))

(defun agent-shell-buffer-list-rename ()
  "Rename the session of the marked shell, or the shell at point if none.

Signals an error when more than one shell is marked.
See `agent-shell-rename-session'."
  (interactive nil agent-shell-buffer-list-mode)
  (let ((marked (seq-filter #'buffer-live-p agent-shell-buffer-list--marked)))
    (when (cdr marked)
      (user-error "Rename only one session at a time"))
    (with-current-buffer (or (car marked)
                             (agent-shell-buffer-list--shell-at-point))
      (call-interactively #'agent-shell-rename-session))))

(defun agent-shell-buffer-list-visit ()
  "Switch to the shell at point.

When `agent-shell-prefer-viewport-interaction' is non-nil and the shell
has a viewport, switch to that instead."
  (interactive nil agent-shell-buffer-list-mode)
  (let ((shell-buffer (agent-shell-buffer-list--shell-at-point)))
    (switch-to-buffer (or (when agent-shell-prefer-viewport-interaction
                            (agent-shell-viewport--buffer
                             :shell-buffer shell-buffer
                             :existing-only t))
                          shell-buffer))))

(defun agent-shell-buffer-list-toggle-full-names ()
  "Toggle between short and full buffer names in the shell list.

Full names tell shells apart on their own, so the Title column is left
out while they're shown."
  (interactive nil agent-shell-buffer-list-mode)
  (setq agent-shell-buffer-list--full-names
        (not agent-shell-buffer-list--full-names))
  (revert-buffer))

(defun agent-shell-buffer-list-mark ()
  "Mark the shell at point and move to the next line."
  (interactive nil agent-shell-buffer-list-mode)
  (let ((shell-buffer (agent-shell-buffer-list--shell-at-point)))
    (unless (memq shell-buffer agent-shell-buffer-list--marked)
      (push shell-buffer agent-shell-buffer-list--marked))
    (tabulated-list-put-tag "*" t)))

(defun agent-shell-buffer-list-unmark ()
  "Unmark the shell at point and move to the next line."
  (interactive nil agent-shell-buffer-list-mode)
  (setq agent-shell-buffer-list--marked
        (delq (agent-shell-buffer-list--shell-at-point)
              agent-shell-buffer-list--marked))
  (tabulated-list-put-tag "" t))

(defun agent-shell-buffer-list-mark-all ()
  "Mark all shells."
  (interactive nil agent-shell-buffer-list-mode)
  (setq agent-shell-buffer-list--marked
        (mapcar #'car tabulated-list-entries))
  (tabulated-list-print t))

(defun agent-shell-buffer-list-unmark-all ()
  "Unmark all shells."
  (interactive nil agent-shell-buffer-list-mode)
  (setq agent-shell-buffer-list--marked nil)
  (tabulated-list-print t))

(defun agent-shell-buffer-list-toggle-marks ()
  "Mark the unmarked shells and unmark the marked ones."
  (interactive nil agent-shell-buffer-list-mode)
  (setq agent-shell-buffer-list--marked
        (seq-remove (lambda (shell-buffer)
                      (memq shell-buffer agent-shell-buffer-list--marked))
                    (mapcar #'car tabulated-list-entries)))
  (tabulated-list-print t))

(defun agent-shell-buffer-list-kill ()
  "Kill the marked shells, or the shell at point if none are marked.

Asks for confirmation first."
  (interactive nil agent-shell-buffer-list-mode)
  (let ((shell-buffers (or (seq-filter #'buffer-live-p agent-shell-buffer-list--marked)
                           (list (agent-shell-buffer-list--shell-at-point)))))
    (when (y-or-n-p (if (cdr shell-buffers)
                        (format "Kill %d shells? " (length shell-buffers))
                      (format "Kill %s? " (buffer-name (car shell-buffers)))))
      (seq-do #'kill-buffer shell-buffers)
      (revert-buffer))))

(provide 'agent-shell-buffer-list)

;;; agent-shell-buffer-list.el ends here
