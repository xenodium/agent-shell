;;; agent-shell-path.el --- Path display for agent-shell -*- lexical-binding: t; -*-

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
;; Quieter paths in tool call labels.  Home directory paths read as
;; `~/', and long paths hide their middle components behind "...",
;; revealing them while point is on their line.
;;

;;; Code:

(require 'agent-shell-markdown)
(require 'cl-lib)

(defcustom agent-shell-elided-path-max-width 35
  "Chars a long path in a tool call label is shortened to fit.

Its middle components display as \"...\" until point is on its line.
Paths no longer than this are left whole.  When nil, paths are never
shortened.

For example, with 35,
\"/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp/emacs-lisp\"
displays as \"/opt/homebrew/.../lisp/emacs-lisp\"."
  :type '(choice (integer :tag "Max width")
                 (const :tag "Never shorten" nil))
  :group 'agent-shell)

(defconst agent-shell--elided-path-ellipsis "..."
  "What an elided path shows in place of its middle components.")

(defconst agent-shell--path-regexp
  (format "\\(?:\\`\\|[^:%s]\\)\\(~?/[%s]+\\)"
          agent-shell-markdown--file-reference-path-chars
          agent-shell-markdown--file-reference-path-chars)
  "Regexp matching an absolute path in text, the path in group 1.

The path starts with `/' or `~/' and runs over
`agent-shell-markdown--file-reference-path-chars'.  It must not follow
a path char, nor `:', so neither the tail of a relative path nor the
`//host/page' of a URL counts.")

(defun agent-shell--abbreviate-home (text)
  "Return TEXT with paths under the home directory starting with `~/'.

Only whole paths are rewritten: the home directory must start the path
and be followed by `/'.  Returns nil for nil TEXT.

For example, with home at \"/Users/me\":

  \"cd /Users/me/code; ls\" => \"cd ~/code; ls\"
  \"/Users/meow/code\"      => \"/Users/meow/code\"
  \"/tmp/Users/me/code\"    => \"/tmp/Users/me/code\""
  (when text
    (if-let* ((home (directory-file-name (expand-file-name "~" "/")))
              ((not (string-empty-p home)))
              ((not (equal home "/"))))
        (replace-regexp-in-string
         (format "\\(?:\\`\\|[^:%s]\\)\\(%s\\)/"
                 agent-shell-markdown--file-reference-path-chars
                 (regexp-quote home))
         "~" text t t 1)
      text)))

(defun agent-shell--elided-path-range (path)
  "Return (START . END) of the PATH components to hide, or nil.

Hides as little as fits PATH in `agent-shell-elided-path-max-width'
chars, the hidden components showing as
`agent-shell--elided-path-ellipsis'.  The first component (after `~/'
or `/') and the last one are always shown, so an elided path starts
and ends with real chars.  Components are shown back alternately from
the end and from the start, the end first, until the next one would
not fit.

Returns nil when PATH already fits, has no middle components, hiding
them would not make it shorter, or `agent-shell-elided-path-max-width'
is nil.

For example:

  \"/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp/emacs-lisp\"
  => (14 . 56), displaying \"/opt/homebrew/.../lisp/emacs-lisp\"

  \"~/stuff/code/ready-player\" => nil"
  (when-let* ((max-width agent-shell-elided-path-max-width)
              ((> (length path) max-width))
              ((string-match "\\`~?/[^/]+/\\(.+\\)/[^/]+/?\\'" path)))
    (let ((start (match-beginning 1))
          (end (match-end 1))
          (from-end t)
          (growing t))
      (while growing
        (let ((shown (if from-end
                         (when-let* ((slash (string-match-p
                                             "/[^/]*\\'" (substring path 0 end)))
                                     ((> slash start)))
                           (cons start slash))
                       (when-let* ((slash (string-search "/" path start))
                                   ((< (1+ slash) end)))
                         (cons (1+ slash) end)))))
          (if (and shown
                   (<= (+ (car shown)
                          (length agent-shell--elided-path-ellipsis)
                          (- (length path) (cdr shown)))
                       max-width))
              (setq start (car shown)
                    end (cdr shown)
                    from-end (not from-end))
            (setq growing nil))))
      (when (> (- end start) (length agent-shell--elided-path-ellipsis))
        (cons start end)))))

(defun agent-shell--elide-paths (text)
  "Return a copy of TEXT with the middle of its long paths elided.

The middle components of each long path carry `agent-shell-elided-path'
along with a `display' of `agent-shell--elided-path-ellipsis'.  The
text itself is left intact, so copying a path still yields all of it.
Returns nil for nil TEXT.

See `agent-shell--reveal-elided-paths' for revealing paths on point's
line.

For example, \"ls /opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp\"
displays as \"ls /opt/homebrew/.../emacs/31.1/lisp\"."
  (when text
    (let ((text (copy-sequence text))
          (start 0))
      (while (string-match agent-shell--path-regexp text start)
        (let ((path-start (match-beginning 1))
              (path-end (match-end 1)))
          (when-let* ((range (agent-shell--elided-path-range
                              (match-string 1 text))))
            (add-text-properties (+ path-start (car range))
                                 (+ path-start (cdr range))
                                 (list 'agent-shell-elided-path t
                                       'display agent-shell--elided-path-ellipsis)
                                 text))
          (setq start path-end)))
      text)))

(defvar-local agent-shell--revealed-paths-line nil
  "Marker at the start of the line whose elided paths are revealed.")

(defun agent-shell--reveal-elided-paths ()
  "Reveal the elided paths on point's line, eliding those on the line left.

Meant for `post-command-hook', so paths read whole on whichever line
point is, however it got there (`agent-shell-next-item' landing on a
tool call, say).

For example, with point moving onto the line displaying
\"ls /opt/homebrew/.../emacs/31.1/lisp\", it displays the
path whole until point moves to another line."
  (let ((line-start (line-beginning-position)))
    (unless agent-shell--revealed-paths-line
      (setq agent-shell--revealed-paths-line (make-marker)))
    (when-let* ((revealed (marker-position agent-shell--revealed-paths-line))
                ((/= revealed line-start)))
      (save-excursion
        (goto-char revealed)
        (agent-shell--display-elided-paths
         :start (line-beginning-position)
         :end (line-end-position)
         :reveal nil)))
    (set-marker agent-shell--revealed-paths-line line-start)
    (agent-shell--display-elided-paths
     :start line-start
     :end (line-end-position)
     :reveal t)))

(cl-defun agent-shell--display-elided-paths (&key start end reveal)
  "Show elided paths between START and END whole when REVEAL, else elided.

Only spans `agent-shell--elide-paths' elided are touched, and only
those not already displayed as asked.

For example, over a line holding
\"ls /opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp\",
REVEAL t displays the path whole and REVEAL nil displays
\"ls /opt/homebrew/.../emacs/31.1/lisp\"."
  (let ((position start)
        (display (unless reveal agent-shell--elided-path-ellipsis)))
    (with-silent-modifications
      (let ((inhibit-read-only t))
        (while (< position end)
          (let ((next (next-single-property-change
                       position 'agent-shell-elided-path nil end)))
            (when (and (get-text-property position 'agent-shell-elided-path)
                       (not (equal (get-text-property position 'display)
                                   display)))
              (put-text-property position next 'display display))
            (setq position next)))))))

(provide 'agent-shell-path)

;;; agent-shell-path.el ends here
