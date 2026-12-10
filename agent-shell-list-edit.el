;;; agent-shell-list-edit.el --- Markdown list editing minor mode  -*- lexical-binding: t; -*-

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
;; A small minor mode for editing markdown-style bullet and numbered
;; lists.  Typing a newline continues the current item (or breaks out
;; when the item is empty), TAB indents, and `<backtab>' de-indents.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; Support the work https://github.com/sponsors/xenodium

;;; Code:

(require 'map)
(require 'subr-x)

(defconst agent-shell-list-edit--indent-step 2
  "Number of spaces used when indenting/de-indenting a list item.")

(defconst agent-shell-list-edit--bullet-re
  (rx line-start
      (group (zero-or-more (any " \t")))
      (group (any "-*+"))
      " "
      (group (zero-or-more not-newline)))
  "Regexp matching a markdown bullet list item.
Group 1 is the leading indent, group 2 is the bullet character,
group 3 is the item content.")

(defconst agent-shell-list-edit--numbered-re
  (rx line-start
      (group (zero-or-more (any " \t")))
      (group (one-or-more digit))
      "."
      " "
      (group (zero-or-more not-newline)))
  "Regexp matching a markdown numbered list item.
Group 1 is the leading indent, group 2 is the number,
group 3 is the item content.")

(defun agent-shell-list-edit--at-item ()
  "Return an alist describing the list item on the current line, or nil.

The alist contains :type (\\='bullet or \\='numbered), :indent, :marker
and :content.

For example, a line \"  - hello\" returns:

  ((:type . bullet) (:indent . \"  \") (:marker . \"-\") (:content . \"hello\"))

And \"1. step\" returns:

  ((:type . numbered) (:indent . \"\") (:marker . \"1\") (:content . \"step\"))"
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at agent-shell-list-edit--bullet-re)
      `((:type . bullet)
        (:indent . ,(match-string-no-properties 1))
        (:marker . ,(match-string-no-properties 2))
        (:content . ,(match-string-no-properties 3))))
     ((looking-at agent-shell-list-edit--numbered-re)
      `((:type . numbered)
        (:indent . ,(match-string-no-properties 1))
        (:marker . ,(match-string-no-properties 2))
        (:content . ,(match-string-no-properties 3)))))))

(defun agent-shell-list-edit-continue-item ()
  "Continue the list item on the line above point, just after a newline.

Inserts the item's next marker at point.  When the item above is
empty, removes its marker instead, ending the list.  Does nothing
when the line above is not a list item.

For example, with point after \"- first\\n\" inserts \"- \", after
\"1. step\\n\" inserts \"2. \", and \"- \\n\" becomes \"\\n\"."
  (when-let* ((item (save-excursion
                      (forward-line -1)
                      (agent-shell-list-edit--at-item))))
    (if (string-empty-p (string-trim (map-elt item :content)))
        (delete-region (line-beginning-position 0) (line-end-position 0))
      (insert (map-elt item :indent)
              (pcase (map-elt item :type)
                ('bullet (concat (map-elt item :marker) " "))
                ('numbered (format "%d. " (1+ (string-to-number
                                               (map-elt item :marker))))))))))

(defun agent-shell-list-edit--continue-on-newline ()
  "Continue the list item above point once a newline is typed.

For `post-self-insert-hook', which `newline' runs, so \\`RET', \\`C-j'
or any other key inserting a newline continues the list.  Pasted or
programmatic text is left alone.

For example, typing a newline after \"- first\" leaves \"- first\\n- \"
\(see `agent-shell-list-edit-continue-item')."
  (when (eq last-command-event ?\n)
    (agent-shell-list-edit-continue-item)))

(defun agent-shell-list-edit-indent-line ()
  "Indent the current list item.

Adds `agent-shell-list-edit--indent-step' spaces at the start of the
line.  When point is not on a list item, falls back to
`indent-for-tab-command'."
  (declare (modes agent-shell-list-edit-mode))
  (interactive)
  (if (agent-shell-list-edit--at-item)
      (save-excursion
        (beginning-of-line)
        (insert (make-string agent-shell-list-edit--indent-step ?\s)))
    (indent-for-tab-command)))

(defun agent-shell-list-edit-dedent-line ()
  "De-indent the current list item.

Removes `agent-shell-list-edit--indent-step' spaces from the start of
the line.  When point is not on an indented list item, does nothing."
  (declare (modes agent-shell-list-edit-mode))
  (interactive)
  (when-let* ((indent (map-elt (agent-shell-list-edit--at-item) :indent))
              ((>= (length indent) agent-shell-list-edit--indent-step)))
    (save-excursion
      (beginning-of-line)
      (delete-char agent-shell-list-edit--indent-step))))

(defvar agent-shell-list-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'agent-shell-list-edit-indent-line)
    (define-key map (kbd "<backtab>") #'agent-shell-list-edit-dedent-line)
    map)
  "Keymap for `agent-shell-list-edit-mode'.")

(define-minor-mode agent-shell-list-edit-mode
  "Minor mode for editing markdown-style lists.

Continues bullet (\"- \", \"* \", \"+ \") and numbered (\"1. \") items
when a newline is typed, by \\`RET', \\`C-j' or any other key.  Typing a
newline on an empty list item removes the marker and breaks out of the
list.  TAB and \\`<backtab>' indent and de-indent the current item."
  :lighter " ListEdit"
  :interactive (agent-shell-viewport-edit-mode)
  :keymap agent-shell-list-edit-mode-map
  (if agent-shell-list-edit-mode
      (add-hook 'post-self-insert-hook
                #'agent-shell-list-edit--continue-on-newline nil t)
    (remove-hook 'post-self-insert-hook
                 #'agent-shell-list-edit--continue-on-newline t)))

(provide 'agent-shell-list-edit)

;;; agent-shell-list-edit.el ends here
