;;; agent-shell-button.el --- Text buttons following the button.el API -*- lexical-binding: t; -*-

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
;; Provides `agent-shell--make-button-properties', which returns the text
;; properties making text a button as far as button.el is concerned.
;; Anything built on `button-at' and `push-button', such as accessibility
;; tools, can then find and press it.
;;
;; Only identity and action come from here.  Keys, faces and pointer
;; stay with the caller, so becoming a button changes neither how text
;; looks nor which keys work on it.

;;; Code:

(require 'button)

;; Each nil overrides a `default-button' property that would otherwise
;; reach the text through its `category': link styling, a hover
;; highlight, generic help, and a `rear-nonsticky' standing in for the
;; one the text sets itself.
(define-button-type 'agent-shell--button
  'face nil
  'mouse-face nil
  'help-echo nil
  'rear-nonsticky nil)

(defun agent-shell--make-button-properties (command)
  "Return a plist of text properties making text a button running COMMAND.

COMMAND is called interactively with point on the button, so commands
acting on the text at point work wherever point was when pressed.

Apply the plist to the whole button in one go.  Its `button' value is
unique per call, which is what tells adjacent buttons apart.

For example, after inserting:

  (apply #\\='propertize \"Allow\"
         (agent-shell--make-button-properties #\\='my-allow-command))

`button-at' finds a button anywhere on \"Allow\", and `push-button'
runs `my-allow-command'."
  (list 'button (list t)
        'category (button-category-symbol 'agent-shell--button)
        'action (lambda (button)
                  (goto-char button)
                  (call-interactively command))))

(provide 'agent-shell-button)

;;; agent-shell-button.el ends here
