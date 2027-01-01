;;; agent-shell-annotation-tests.el --- Buffer annotation tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for annotating buffers and sending annotations as context.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agent-shell)
(require 'diff-mode)

(defvar magit-display-buffer-function)

(declare-function magit-diff-setup-buffer "magit-diff")
(declare-function magit-refresh-buffer "magit-mode")
(declare-function magit-status-setup-buffer "magit-status")
(declare-function vc-diff-internal "vc")

(defun agent-shell-annotation-tests--annotate-at-point (comment)
  "Annotate the region, or the current line, with COMMENT."
  (cl-letf (((symbol-function 'read-string) (lambda (&rest _) comment)))
    (agent-shell-annotate)))

(defun agent-shell-annotation-tests--annotate (text comment)
  "Annotate the line with TEXT in the current buffer with COMMENT."
  (goto-char (point-min))
  (search-forward text)
  (agent-shell-annotation-tests--annotate-at-point comment))

(defun agent-shell-annotation-tests--send (&optional agent-cwd)
  "Return the current buffer's annotations as sent, relative to AGENT-CWD."
  (when-let* ((text (agent-shell-annotation--make-buffer-context-text :agent-cwd agent-cwd)))
    (agent-shell-annotation--clear-from-context-text text)
    (substring-no-properties text)))

(defmacro agent-shell-annotation-tests--with-file (content &rest body)
  "Evaluate BODY in a buffer visiting foo.txt with CONTENT.

Binds `directory' to the file's directory."
  (declare (indent 1))
  `(let* ((directory (file-name-as-directory (file-truename (make-temp-file "annotations-" t))))
          (file (expand-file-name "foo.txt" directory))
          (buffer (progn (write-region ,content nil file nil 'silent)
                         (find-file-noselect file))))
     (unwind-protect
         (with-current-buffer buffer
           ,@body)
       (with-current-buffer buffer
         (set-buffer-modified-p nil))
       (kill-buffer buffer)
       (delete-directory directory t))))

(defmacro agent-shell-annotation-tests--with-repository (content &rest body)
  "Evaluate BODY in a git repository with foo.txt committed with CONTENT.

Binds `directory' to the repository's and `file' to the file's path."
  (declare (indent 1))
  `(let* ((directory (file-name-as-directory (file-truename (make-temp-file "annotations-" t))))
          (default-directory directory)
          (file (expand-file-name "foo.txt" directory))
          (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))
     (unwind-protect
         (progn
           (write-region ,content nil file nil 'silent)
           (dolist (arguments '(("init" "-q")
                                ("add" "foo.txt")
                                ("-c" "user.name=Test" "-c" "user.email=test@example.com"
                                 "commit" "-qm" "Initial")))
             (should (zerop (apply #'process-file "git" nil nil nil arguments))))
           ,@body)
       (seq-do (lambda (buffer)
                 (when (file-in-directory-p (buffer-local-value 'default-directory buffer)
                                            directory)
                   (kill-buffer buffer)))
               (buffer-list))
       (delete-directory directory t))))

(defun agent-shell-annotation-tests--rewrite (content)
  "Write CONTENT to the current buffer's file from outside, then revert."
  (write-region content nil buffer-file-name nil 'silent)
  (revert-buffer t t))

(ert-deftest agent-shell-annotation-send-file-test ()
  "Test sending annotations in order, then clearing them."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "three" "Last")
    (agent-shell-annotation-tests--annotate "one" "First")
    (should agent-shell-annotation-mode)
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:1

> one

First

foo.txt:3

> three

Last"))
    (should-not agent-shell-annotation-mode)
    (should-not agent-shell-annotation--items)
    (should-not (overlays-in (point-min) (point-max)))
    (should-not (agent-shell-annotation-tests--send directory))))

(ert-deftest agent-shell-annotation-region-test ()
  "Test annotating a region covers its full lines."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (let ((transient-mark-mode t))
      (goto-char 2)
      (push-mark (point) t t)
      ;; Beginning of "three", which is not included.
      (goto-char 9)
      (agent-shell-annotation-tests--annotate-at-point "Both"))
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:1-2

> one
> two

Both"))))

(ert-deftest agent-shell-annotation-block-quote-test ()
  "Test annotated text is displayed as a block quote, unlike its comment."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (let ((text (agent-shell-annotation--make-item-text
                 :item (seq-first agent-shell-annotation--items)
                 :agent-cwd directory)))
      (should (equal (get-text-property (string-search "> two" text) 'display text) "▌"))
      (should (get-text-property (string-search "two" text) 'agent-shell-block-quote text))
      (should-not (get-text-property (string-search "Comment" text)
                                     'agent-shell-block-quote text)))))

(ert-deftest agent-shell-annotation-narrowed-test ()
  "Test annotations outside of the narrowed region are sent in full."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (narrow-to-region 1 2)
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:2\n\n> two\n\nComment"))
    (should (buffer-narrowed-p))))

(ert-deftest agent-shell-annotation-narrowed-elsewhere-test ()
  "Test annotations outside of the narrowed region are left as they are."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "three" "Comment")
    (narrow-to-region 1 5)
    (agent-shell-annotation--on-post-command)
    (agent-shell-annotation--restore-overlays :redrawn t)
    (should (equal (agent-shell-annotation--buffer-count-label-text) "1 comment"))
    (widen)
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:3\n\n> three\n\nComment"))))

(ert-deftest agent-shell-annotation-edit-and-delete-test ()
  "Test annotating an annotated line edits it, and deleting removes it."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (agent-shell-annotation-tests--annotate "one" "Before")
    (agent-shell-annotation-tests--annotate "one" "After")
    (should (equal (seq-map (lambda (item) (map-elt item :comment))
                            agent-shell-annotation--items)
                   '("After")))
    (goto-char (point-max))
    (should-error (agent-shell-annotation-delete) :type 'user-error)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (agent-shell-annotation-delete))
    (should-not agent-shell-annotation-mode)))

(ert-deftest agent-shell-annotation-confirm-delete-test ()
  "Test deleting asks first, showing the start of the comment."
  (dolist (case `(((:comment . "Short")
                   (:prompt . "Delete comment \"Short\"? "))
                  ((:comment . "First\nSecond")
                   (:prompt . "Delete comment \"First…\"? "))
                  ((:comment . ,(make-string 60 ?a))
                   (:prompt . ,(format "Delete comment \"%s…\"? " (make-string 49 ?a))))))
    (agent-shell-annotation-tests--with-file "one\n"
      (agent-shell-annotation-tests--annotate "one" (map-elt case :comment))
      (let ((asked nil))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (push prompt asked) nil)))
          (agent-shell-annotation-delete))
        (should (equal asked (list (map-elt case :prompt))))
        (should agent-shell-annotation--items)))))

(ert-deftest agent-shell-annotation-confirm-disable-mode-test ()
  "Test disabling the mode interactively asks before deleting annotations."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (let ((asked nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt asked) nil)))
        (call-interactively #'agent-shell-annotation-mode)
        (should (equal asked '("Delete 1 comment? ")))
        (should agent-shell-annotation-mode)
        (should agent-shell-annotation--items)
        (should (overlays-in (point-min) (point-max)))))
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (call-interactively #'agent-shell-annotation-mode))
    (should-not agent-shell-annotation-mode)
    (should-not agent-shell-annotation--items)))

(ert-deftest agent-shell-annotation-card-text-test ()
  "Test drawing a comment as a card, apart from the line it is on."
  (let* ((text (agent-shell-annotation--make-card-text :comment "foo\nbar"))
         (padding-face '(:inherit default :extend t))
         (card-face '(:inherit (agent-shell-annotation-card default) :extend t))
         (card-start (- (string-search "Me" text) 1))
         (card-end (1- (length text))))
    (should (equal (substring-no-properties text)
                   " \n\n\nMe  foo\nbar\n\n "))
    ;; Keeps the background of the annotated line up to its end.
    (should-not (get-text-property 0 'face text))
    (should-not (get-text-property 1 'face text))
    (should (equal (get-text-property (1- card-start) 'face text) padding-face))
    (should (equal (get-text-property card-end 'face text) padding-face))
    (should (equal (get-text-property (string-search "Me" text) 'face text)
                   (list 'agent-shell-annotation-card-me-label card-face)))
    (should (equal (get-text-property (string-search "foo" text) 'face text) card-face))
    ;; Draws the bar next to the card's lines only.
    (should-not (get-text-property (1- card-start) 'line-prefix text))
    (should-not (get-text-property card-end 'line-prefix text))
    (dolist (position (list card-start
                            (string-search "Me" text)
                            (string-search "bar" text)
                            (1- card-end)))
      (should (eq (get-text-property 0 'face (get-text-property position 'line-prefix text))
                  'agent-shell-annotation-card-bar)))
    ;; Aligns the comment's lines.
    (should (equal (length (get-text-property (string-search "bar" text) 'line-prefix text))
                   (+ (length (get-text-property (string-search "Me" text) 'line-prefix text))
                      (length "Me  "))))))

(ert-deftest agent-shell-annotation-padding-test ()
  "Test there is a single blank line on either side of a comment."
  (agent-shell-annotation-tests--with-file "one\ntwo\n\nthree\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (cl-flet ((displayed ()
                (agent-shell-annotation--on-post-command)
                (substring-no-properties
                 (overlay-get (map-elt (seq-first agent-shell-annotation--items) :overlay)
                              'after-string))))
      (should (equal (displayed) " \n\n\nMe  Comment\n\n "))
      ;; Blank line added below.
      (goto-char (point-min))
      (forward-line)
      (insert "  \n")
      (should (equal (displayed) " \n\n\nMe  Comment\n "))
      (delete-region (line-beginning-position 0) (point))
      (should (equal (displayed) " \n\n\nMe  Comment\n\n ")))))

(ert-deftest agent-shell-annotation-trailing-blank-lines-test ()
  "Test leaving out blank lines at the end of the region."
  (agent-shell-annotation-tests--with-file "one\n\ntwo \n\n  \nthree\n"
    (let ((transient-mark-mode t))
      (goto-char (point-min))
      (push-mark (point) t t)
      (search-forward "three")
      (beginning-of-line)
      (agent-shell-annotation-tests--annotate-at-point "Comment"))
    (let ((overlay (map-elt (seq-first agent-shell-annotation--items) :overlay)))
      (should (equal (buffer-substring-no-properties (overlay-start overlay)
                                                     (overlay-end overlay))
                     "one\n\ntwo ")))
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:1-3\n\n> one\n> \n> two \n\nComment"))))

(ert-deftest agent-shell-annotation-highlight-at-point-test ()
  "Test highlighting annotated text only while point is on it."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "one" "First")
    (agent-shell-annotation-tests--annotate "two" "Last")
    (should (memq #'agent-shell-annotation--on-post-command post-command-hook))
    (cl-flet ((faces-at (line)
                (goto-char (point-min))
                (forward-line (1- line))
                (agent-shell-annotation--on-post-command)
                (seq-map (lambda (item)
                           (let ((overlay (map-elt item :overlay)))
                             (list (overlay-get overlay 'face)
                                   ;; The line's end.
                                   (get-text-property
                                    1 'face (overlay-get overlay 'after-string)))))
                         (agent-shell-annotation--buffer-items))))
      (should (equal (faces-at 1) '((agent-shell-annotation-selected-text
                                     agent-shell-annotation-selected-text)
                                    (nil nil))))
      (should (equal (faces-at 2) '((nil nil)
                                    (agent-shell-annotation-selected-text
                                     agent-shell-annotation-selected-text))))
      (should (equal (faces-at 3) '((nil nil) (nil nil)))))))

(ert-deftest agent-shell-annotation-clear-test ()
  "Test clearing asks first, then removes all annotations."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (should-error (agent-shell-annotation-clear-all) :type 'user-error)
    (agent-shell-annotation-tests--annotate "one" "First")
    (agent-shell-annotation-tests--annotate "two" "Last")
    (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
      (agent-shell-annotation-clear-all))
    (should (equal (length agent-shell-annotation--items) 2))
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (agent-shell-annotation-clear-all))
    (should-not agent-shell-annotation--items)
    (should-not agent-shell-annotation-mode)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest agent-shell-annotation-confirm-kill-buffer-test ()
  "Test killing an annotated buffer asks first, also after reverting it."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (agent-shell-annotation-tests--annotate "one" "First")
    (agent-shell-annotation-tests--annotate "two" "Last")
    (agent-shell-annotation-tests--rewrite "zero\none\ntwo\n")
    (let ((noninteractive nil)
          (asked nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt asked) nil)))
        (should-not (kill-buffer buffer))
        (should (equal asked '("2 comments not sent.  Kill anyway?")))
        (setq asked nil)
        (agent-shell-annotation-mode -1)
        (should (run-hook-with-args-until-failure 'kill-buffer-query-functions))
        (should-not asked)))))

(ert-deftest agent-shell-annotation-confirm-kill-emacs-test ()
  "Test exiting asks once, listing annotated buffers and their comments."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (agent-shell-annotation-tests--annotate "two" "Last")
    (agent-shell-annotation-tests--annotate "one" "First")
    (should (memq #'agent-shell-annotation--confirm-kill-emacs
                  (default-value 'kill-emacs-query-functions)))
    (let ((noninteractive nil)
          (asked nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (push (list prompt
                               (with-current-buffer "*agent-shell comments*"
                                 (buffer-substring-no-properties (point-min) (point-max))))
                         asked)
                   t)))
        (should (agent-shell-annotation--confirm-kill-emacs))
        (should (equal asked (list (list "agent-shell: Comments not sent yet.  Exit anyway?"
                                         "foo.txt

Comments: 2

  1: \"First\"
  2: \"Last\""))))
        (should-not (get-buffer "*agent-shell comments*"))
        (setq asked nil)
        ;; Closing the listing may leave another buffer current.
        (with-current-buffer buffer
          (agent-shell-annotation-mode -1))
        (should (agent-shell-annotation--confirm-kill-emacs))
        (should-not asked)))))

(ert-deftest agent-shell-annotation-shell-buffer-test ()
  "Test shell and viewport buffers cannot be annotated."
  (dolist (mode '(agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
    (with-temp-buffer
      (insert "one")
      (setq major-mode mode)
      (should-error (agent-shell-annotate) :type 'user-error)
      (should-not agent-shell-annotation--items))))

(ert-deftest agent-shell-annotation-navigation-test ()
  "Test moving between annotations."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "one" "First")
    (agent-shell-annotation-tests--annotate "three" "Last")
    (goto-char (point-min))
    (agent-shell-annotation-next)
    (should (looking-at-p "three"))
    (should-error (agent-shell-annotation-next) :type 'user-error)
    (agent-shell-annotation-previous)
    (should (looking-at-p "one"))))

(ert-deftest agent-shell-annotation-decline-test ()
  "Test declining keeps annotations and falls through to other sources."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (let ((agent-shell-context-sources (list 'annotations (lambda () "other")))
          (prompt nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (text) (setq prompt text) nil)))
        (should (equal (agent-shell--context) "other")))
      (should (equal prompt "Send 1 comment? ")))
    (should agent-shell-annotation--items)))

(ert-deftest agent-shell-annotation-asks-once-in-viewport-test ()
  "Test declining is not asked again when nothing else is found to send."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (let ((shell-buffer (generate-new-buffer "*annotations shell*"))
          (viewport-buffer (generate-new-buffer "*annotations viewport*"))
          (agent-shell-prefer-viewport-interaction t)
          (agent-shell-context-sources '(annotations))
          (asked 0))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                     (lambda (&rest _) shell-buffer))
                    ((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest _) viewport-buffer))
                    ((symbol-function 'agent-shell-viewport--busy-p) #'ignore)
                    ((symbol-function 'agent-shell-viewport-edit-mode) #'ignore)
                    ((symbol-function 'agent-shell-viewport--initialize) #'ignore)
                    ((symbol-function 'agent-shell--display-buffer) #'ignore)
                    ((symbol-function 'agent-shell--show-input) #'ignore)
                    ((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (setq asked (1+ asked)) nil)))
            (with-current-buffer shell-buffer
              (setq-local agent-shell-session-strategy 'new)
              (setq-local agent-shell--state nil))
            (agent-shell--dwim)
            (should (equal asked 1)))
        (kill-buffer shell-buffer)
        (kill-buffer viewport-buffer)))))

(ert-deftest agent-shell-annotation-insert-test ()
  "Test annotations are cleared once in the prompt, which may not be ready."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (let ((shell-buffer (generate-new-buffer "*annotations shell*"))
          (on-ready nil))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell--user-error-if-failed) #'ignore)
                    ((symbol-function 'agent-shell--display-buffer) #'ignore)
                    ((symbol-function 'agent-shell--show-input) #'ignore)
                    ((symbol-function 'agent-shell--prompt-input-start) #'point-min)
                    ((symbol-function 'shell-maker-busy) #'ignore)
                    ((symbol-function 'agent-shell-unsubscribe) #'ignore)
                    ((symbol-function 'agent-shell-subscribe-to)
                     (lambda (&rest args) (setq on-ready (plist-get args :on-event)))))
            (with-current-buffer shell-buffer
              (setq-local agent-shell-session-strategy 'new)
              (setq-local comint-last-prompt nil)
              (setq-local agent-shell--state nil))
            (agent-shell--insert-to-shell-buffer
             :text (agent-shell-annotation--make-buffer-context-text)
             :shell-buffer shell-buffer)
            (should (equal (length agent-shell-annotation--items) 1))
            ;; Not part of what was sent.
            (agent-shell-annotation-tests--annotate "two" "Later")
            (with-current-buffer shell-buffer
              (setq-local agent-shell--state '((:session . ((:id . "id"))))))
            (funcall on-ready nil)
            (should (with-current-buffer shell-buffer
                      (string-search "Comment" (buffer-string))))
            (should (equal (seq-map (lambda (item) (map-elt item :comment))
                                    agent-shell-annotation--items)
                           '("Later"))))
        (kill-buffer shell-buffer)))))

(ert-deftest agent-shell-annotation-viewport-insert-test ()
  "Test annotations are cleared once in the viewport."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (let ((viewport-buffer (generate-new-buffer "*annotations viewport*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-viewport--buffer)
                     (lambda (&rest _) viewport-buffer))
                    ((symbol-function 'agent-shell-viewport--busy-p) #'ignore)
                    ((symbol-function 'agent-shell-viewport-edit-mode) #'ignore)
                    ((symbol-function 'agent-shell-viewport--initialize) #'ignore)
                    ((symbol-function 'agent-shell--display-buffer) #'ignore)
                    ((symbol-function 'agent-shell--show-input) #'ignore))
            (save-current-buffer
              (agent-shell-viewport--show-buffer
               :append (agent-shell-annotation--make-buffer-context-text)
               :shell-buffer (current-buffer)))
            (should (with-current-buffer viewport-buffer
                      (string-search "Comment" (buffer-string))))
            (should-not agent-shell-annotation--items))
        (kill-buffer viewport-buffer)))))

(ert-deftest agent-shell-annotation-stale-test ()
  "Test labelling comments as stale only while their text is changed."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "foo\nbar")
    (cl-flet ((displayed ()
                (agent-shell-annotation--on-post-command)
                (overlay-get (map-elt (seq-first agent-shell-annotation--items) :overlay)
                             'after-string)))
      (should (string-search "Me  foo" (displayed)))
      (goto-char 2)
      (insert "!")
      (should (string-search "Me (stale)  foo" (displayed)))
      ;; Aligns the comment's lines.
      (should (equal (length (get-text-property (string-search "bar" (displayed))
                                                'line-prefix (displayed)))
                     (length "|  Me (stale)  ")))
      (delete-region 2 3)
      (should (string-search "Me  foo" (displayed))))))

(ert-deftest agent-shell-annotation-placement-test ()
  "Test comments are stale when another copy of their text may be theirs."
  (dolist (case '(;; Moved, and the only one.
                  ((:before . "one\n")
                   (:after . "zero\none\n")
                   (:count . "1 comment"))
                  ;; Still on the same line.
                  ((:before . "one\nx\none\n")
                   (:after . "one\ny\none\n")
                   (:count . "1 comment"))
                  ;; Replaced along with the other one, both on other lines.
                  ((:before . "one\nx\none\n")
                   (:after . "zero\none\ny\none\nz\n")
                   (:count . "1 comment (1 stale)"))
                  ;; Gone.
                  ((:before . "one\n")
                   (:after . "changed\n")
                   (:count . "1 comment (1 stale)"))))
    (agent-shell-annotation-tests--with-file (map-elt case :before)
      (agent-shell-annotation-tests--annotate "one" "Comment")
      (agent-shell-annotation-tests--rewrite (map-elt case :after))
      (should (equal (agent-shell-annotation--buffer-count-label-text) (map-elt case :count))))))

(ert-deftest agent-shell-annotation-revert-moves-test ()
  "Test annotations follow their text when lines around it change."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (agent-shell-annotation-tests--rewrite "zero\nchanged\ntwo\nchanged too\n")
    (should agent-shell-annotation-mode)
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:3\n\n> two\n\nComment"))))

(ert-deftest agent-shell-annotation-revert-nearest-test ()
  "Test repeated text resolves to the match nearest to the original line."
  (agent-shell-annotation-tests--with-file "}\na\nb\nc\n}\n"
    (goto-char (point-max))
    (forward-line -1)
    (agent-shell-annotation-tests--annotate-at-point "Comment")
    (agent-shell-annotation-tests--rewrite "x\n}\nA\nB\nC\n}\ny\n")
    ;; May be on the wrong one.
    (should (equal (agent-shell-annotation--buffer-count-label-text)
                   "1 comment (1 stale)"))
    (should (string-prefix-p "foo.txt:6\n"
                             (agent-shell-annotation-tests--send directory)))))

(ert-deftest agent-shell-annotation-text-gone-test ()
  "Test comments are still sent when their text is gone."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (agent-shell-annotation-tests--rewrite "1\n2\n3\n")
    (should (equal (agent-shell-annotation--buffer-count-label-text)
                   "1 comment (1 stale)"))
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:2\n\n> two\n\nComment"))))

(ert-deftest agent-shell-annotation-text-edited-test ()
  "Test comments on edited lines are sent with the text commented on."
  (agent-shell-annotation-tests--with-file "one\ntwo\n"
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (goto-char (point-min))
    (insert "zero\n")
    (search-forward "two")
    (insert "!")
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:3\n\n> two\n\nComment"))))

(ert-deftest agent-shell-annotation-other-buffer-test ()
  "Test annotating a buffer not visiting a file."
  (with-temp-buffer
    (insert "one\ntwo")
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (should (equal (agent-shell-annotation-tests--send)
                   (format "buffer %s, line 2

> two

Comment"
                           (buffer-name))))))

(ert-deftest agent-shell-annotation-custom-handler-test ()
  "Test handlers added go first, and may have no location to tell."
  (with-temp-buffer
    (rename-buffer "*annotations custom*" t)
    (insert "listed\nnamed\nother")
    (let* ((received nil)
           (agent-shell-annotation-handlers
            (cons (list (cons :predicate (lambda (args)
                                           (eq (map-elt args :buffer) (current-buffer))))
                        (cons :location (lambda (args)
                                          (push args received)
                                          (cond ((looking-at-p "listed")
                                                 (list (cons :file "/path/to/foo.txt")))
                                                ((looking-at-p "named")
                                                 (list (cons :name "https://example.com")
                                                       (cons :line 7)))))))
                  agent-shell-annotation-handlers)))
      (agent-shell-annotation-tests--annotate "listed" "First")
      (should (equal (seq-first received)
                     (list (cons :buffer (current-buffer)) (cons :position 1))))
      (agent-shell-annotation-tests--annotate "named" "Second")
      (agent-shell-annotation-tests--annotate "other" "Last")
      (should (equal (agent-shell-annotation-tests--send)
                     (format "/path/to/foo.txt

> listed

First

https://example.com, line 7

> named

Second

buffer %s, line 3

> other

Last"
                             (buffer-name)))))))

(ert-deftest agent-shell-annotation-searching-handler-test ()
  "Test finding text again with a handler searching the buffer itself."
  (with-temp-buffer
    (insert "one\ntwo\ntwo\n")
    (let* ((calls 0)
           (agent-shell-annotation-handlers
            (list (list (cons :predicate #'always)
                        (cons :location (lambda (_args)
                                          ;; Fail rather than loop forever.
                                          (when (> (setq calls (1+ calls)) 20)
                                            (error "Too many calls"))
                                          (let ((line (line-number-at-pos)))
                                            (goto-char (point-min))
                                            (search-forward "one")
                                            (list (cons :line line)))))))))
      (agent-shell-annotation-tests--annotate "two" "Comment")
      (should (equal (seq-map (lambda (match) (map-elt match :start))
                              (agent-shell-annotation--find-matches
                               (seq-first agent-shell-annotation--items)))
                     '(5 9))))))

(ert-deftest agent-shell-annotation-vc-diff-test ()
  "Test annotating a diff outside of Magit, then refreshing it."
  (require 'vc)
  (agent-shell-annotation-tests--with-repository "one\nold\n"
    (write-region "a\n" nil "added.txt" nil 'silent)
    (should (zerop (process-file "git" nil nil nil "add" "added.txt")))
    (write-region "one\nnew\nnewer\n" nil file nil 'silent)
    (cl-flet ((wait ()
                (with-timeout (10 (ert-fail "Timed out"))
                  (while (get-buffer-process (current-buffer))
                    (accept-process-output nil 0.01))))
              (sent ()
                (seq-map (lambda (item)
                           (substring-no-properties
                            (agent-shell-annotation--make-location-text
                             :item item :agent-cwd directory)))
                         (agent-shell-annotation--buffer-items))))
      (save-window-excursion
        (vc-diff-internal nil (list 'Git (list directory)) nil nil))
      (unwind-protect
          (with-current-buffer "*vc-diff*"
            (wait)
            (agent-shell-annotation-tests--annotate "+a" "Other file")
            (agent-shell-annotation-tests--annotate "-old" "Removed")
            (agent-shell-annotation-tests--annotate "+newer" "Added")
            (agent-shell-annotation-tests--annotate "diff --git a/foo" "Heading")
            (should (equal (sent)
                           (list "added.txt:1"
                                 (format "buffer *vc-diff*, line %d" (line-number-at-pos))
                                 "foo.txt:2"
                                 "foo.txt:3")))
            (write-region "zero\none\nnew\nnewer\n" nil file nil 'silent)
            (save-window-excursion
              (revert-buffer nil t))
            (wait)
            (should (seq-every-p (lambda (item)
                                   (overlay-buffer (map-elt item :overlay)))
                                 agent-shell-annotation--items))
            (should (equal (seq-elt (sent) 3) "foo.txt:4"))
            ;; Was not loaded by opening it.
            (should-not (get-file-buffer file)))
        (kill-buffer "*vc-diff*")))))

(ert-deftest agent-shell-annotation-diff-revisions-test ()
  "Test telling which version of a file the lines of a diff are in."
  (agent-shell-annotation-tests--with-file "one\nnew\n"
    (with-temp-buffer
      (setq default-directory directory)
      (insert "--- foo.txt
+++ foo.txt
@@ -1,2 +1,2 @@
 one
-old
+new
")
      (diff-mode)
      (setq-local diff-vc-revisions '("abc123" "def456"))
      (agent-shell-annotation-tests--annotate "-old" "Removed")
      (agent-shell-annotation-tests--annotate "+new" "Added")
      (should (equal (seq-map (lambda (item)
                                (agent-shell-annotation--make-location-text
                                 :item item :agent-cwd directory))
                              (agent-shell-annotation--buffer-items))
                     '("foo.txt:2 (in abc123)" "foo.txt:2 (in def456)"))))))

(ert-deftest agent-shell-annotation-old-magit-test ()
  "Test Magit versions unable to tell a hunk's line use the buffer's."
  (with-temp-buffer
    (setq major-mode 'magit-mode)
    (insert "one\n+two")
    (cl-letf (((symbol-function 'magit-diff-hunk-line) nil))
      (agent-shell-annotation-tests--annotate "+two" "Comment")
      (should (equal (agent-shell-annotation-tests--send)
                     (format "buffer %s, line 2

> +two

Comment"
                             (buffer-name)))))))

(ert-deftest agent-shell-annotation-magit-refresh-test ()
  "Test annotations in a Magit diff survive it being refreshed."
  (skip-unless (require 'magit nil t))
  (agent-shell-annotation-tests--with-repository "a\nb\nc\nd\ne\nf\nold\n"
    (write-region "a\nb\nc\nd\ne\nf\nnew\n" nil file nil 'silent)
    (with-current-buffer (magit-diff-setup-buffer nil nil nil nil 'unstaged)
      (agent-shell-annotation-tests--annotate "-old" "Why remove?")
      (agent-shell-annotation-tests--annotate "+new" "Rename")
      (let ((overlays (seq-map (lambda (item) (map-elt item :overlay))
                               agent-shell-annotation--items)))
        (write-region "A\nb\nc\nd\ne\nf\nnew\nnewer\n" nil file nil 'silent)
        (magit-refresh-buffer)
        ;; Make sure the refresh did take the original overlays.
        (should-not (seq-some #'overlay-buffer overlays)))
      (should (seq-every-p (lambda (item)
                             (overlay-buffer (map-elt item :overlay)))
                           agent-shell-annotation--items))
      ;; Reuses the buffer, calling its major mode.
      (magit-diff-setup-buffer nil nil nil nil 'unstaged)
      (should agent-shell-annotation-mode)
      ;; Removed lines are not in the file to link to.
      (should (equal (seq-map (lambda (item)
                                (and (text-property-not-all
                                      0 1 'keymap nil
                                      (agent-shell-annotation--make-location-text
                                       :item item :agent-cwd directory))
                                     t))
                              (agent-shell-annotation--buffer-items))
                     '(nil t)))
      (should (equal (agent-shell-annotation-tests--send directory)
                     "foo.txt:7

> -old

Why remove?

foo.txt:7

> +new

Rename")))))

(ert-deftest agent-shell-annotation-magit-heading-test ()
  "Test annotating from a file or hunk heading tells the file."
  (skip-unless (require 'magit nil t))
  (agent-shell-annotation-tests--with-repository "one\n"
    (write-region "one\ntwo\n" nil file nil 'silent)
    (with-current-buffer (magit-diff-setup-buffer nil nil nil nil 'unstaged)
      (agent-shell-annotation-tests--annotate "modified" "File")
      (agent-shell-annotation-tests--annotate "@@" "Hunk")
      (magit-refresh-buffer)
      (should (equal (agent-shell-annotation--buffer-count-label-text) "2 comments"))
      (should (equal (seq-map (lambda (item)
                                (substring-no-properties
                                 (agent-shell-annotation--make-location-text
                                  :item item :agent-cwd directory)))
                              (agent-shell-annotation--buffer-items))
                     '("foo.txt" "foo.txt:2"))))))

(ert-deftest agent-shell-annotation-magit-staged-test ()
  "Test lines of staged changes are not taken for those of the file."
  (skip-unless (require 'magit nil t))
  (agent-shell-annotation-tests--with-repository "one\n"
    (write-region "one\ntwo\n" nil file nil 'silent)
    (should (zerop (process-file "git" nil nil nil "add" "foo.txt")))
    (write-region "zero\none\ntwo\n" nil file nil 'silent)
    (with-current-buffer (magit-diff-setup-buffer nil "--cached" nil nil 'staged)
      (agent-shell-annotation-tests--annotate "+two" "Comment")
      (let ((location (agent-shell-annotation--make-location-text
                       :item (seq-first agent-shell-annotation--items)
                       :agent-cwd directory)))
        (should (equal location "foo.txt:2 (staged)"))
        (should-not (get-text-property 0 'keymap location))))))

(ert-deftest agent-shell-annotation-magit-stage-test ()
  "Test annotations follow their text when staging it."
  (skip-unless (require 'magit nil t))
  (agent-shell-annotation-tests--with-repository "one\n"
    (write-region "one\ntwo\n" nil file nil 'silent)
    (with-current-buffer (magit-status-setup-buffer directory)
      (agent-shell-annotation-tests--annotate "+two" "Comment")
      (should (zerop (process-file "git" nil nil nil "add" "foo.txt")))
      (magit-refresh-buffer)
      (should (equal (agent-shell-annotation--buffer-count-label-text) "1 comment"))
      (should (equal (agent-shell-annotation-tests--send directory)
                     "foo.txt:2 (staged)\n\n> +two\n\nComment")))))

(ert-deftest agent-shell-annotation-magit-range-test ()
  "Test only lines in the same version of the file are sent as a range."
  (skip-unless (require 'magit nil t))
  (agent-shell-annotation-tests--with-repository "one\nold\n"
    (write-region "zero\none\nnew\nnewer\nnewest\n" nil file nil 'silent)
    (with-current-buffer (magit-diff-setup-buffer nil nil nil nil 'unstaged)
      (cl-flet ((location (from to)
                  (goto-char (point-min))
                  (search-forward from)
                  (let ((start (line-beginning-position)))
                    (goto-char start)
                    (search-forward to)
                    (seq-map (lambda (key)
                               (map-elt (agent-shell-annotation--make-location
                                         :start start :end (point))
                                        key))
                             '(:line :line-end :revision)))))
        (should (equal (location "+new" "+newest") '(3 5 nil)))
        (should (equal (location "+new" "+new") '(3 nil nil)))
        (should (equal (location "-old" "+newest") '(2 nil old)))))))

(ert-deftest agent-shell-annotation-magit-revision-test ()
  "Test telling which version of a file the lines of a diff are in."
  (cl-letf (((symbol-function 'magit-diff-type) (lambda (&rest _) 'committed)))
    (dolist (case '(((:revision . "abc123") (:added . "abc123") (:removed . "abc123^"))
                    ((:range . "main..feature") (:added . "feature") (:removed . "main"))
                    ((:range . "main...feature") (:added . "feature") (:removed . "main...feature"))
                    ((:range . "main..") (:added . "HEAD") (:removed . "main"))
                    ((:range . "HEAD") (:added . nil) (:removed . "HEAD"))
                    ((:added . nil) (:removed . old))))
      (with-temp-buffer
        (setq-local magit-buffer-revision (map-elt case :revision))
        (setq-local magit-buffer-diff-range (map-elt case :range))
        (should (equal (agent-shell-annotation--make-magit-revision) (map-elt case :added)))
        (should (equal (agent-shell-annotation--make-magit-revision :removed t)
                       (map-elt case :removed)))))))

(ert-deftest agent-shell-annotation-symlinked-directory-test ()
  "Test paths are relative to directories reached through a symlink."
  (agent-shell-annotation-tests--with-file "one\n"
    (let ((link (make-temp-name (expand-file-name "annotations-link-" temporary-file-directory))))
      (make-symbolic-link directory link)
      (unwind-protect
          (should (equal (agent-shell-annotation--relative-path
                          :file buffer-file-name :agent-cwd (file-name-as-directory link))
                         "foo.txt"))
        (delete-file link)))))

(ert-deftest agent-shell-annotation-edited-stays-test ()
  "Test comments on edited lines stay, rather than move to identical ones."
  (agent-shell-annotation-tests--with-file "return nil;\nother\nreturn nil;\n"
    (goto-char (point-min))
    (agent-shell-annotation-tests--annotate-at-point "Comment")
    (search-forward "nil")
    (replace-match "x")
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:1\n\n> return nil;\n\nComment"))))

(ert-deftest agent-shell-annotation-changed-while-commenting-test ()
  "Test the buffer changing while writing a comment."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (goto-char (point-min))
    (search-forward "two")
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _)
                 (save-excursion
                   (goto-char (point-min))
                   (insert "a\nb\nc\nd\n"))
                 "Comment")))
      (agent-shell-annotate))
    (should (equal (agent-shell-annotation--buffer-count-label-text) "1 comment"))
    (should (equal (agent-shell-annotation-tests--send directory)
                   "foo.txt:6\n\n> two\n\nComment"))))

(ert-deftest agent-shell-annotation-undo-test ()
  "Test annotations are found again after undoing the removal of their text."
  (agent-shell-annotation-tests--with-file "one\ntwo\nthree\n"
    (agent-shell-annotation-tests--annotate "two" "Comment")
    (delete-region (line-beginning-position) (line-beginning-position 2))
    (insert "two\n")
    (forward-line -1)
    (cl-letf (((symbol-function 'y-or-n-p) #'always))
      (agent-shell-annotation-delete))
    (should-not agent-shell-annotation--items)))

(defmacro agent-shell-annotation-tests--with-busy-shell (&rest body)
  "Evaluate BODY sending to a busy shell without a prompt to insert into."
  (declare (indent 0))
  `(let ((shell-buffer (generate-new-buffer "*annotations shell*")))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                    (lambda (&rest _) shell-buffer))
                   ((symbol-function 'agent-shell--can-insert-into-prompt-p) #'ignore)
                   ((symbol-function 'y-or-n-p) #'always))
           ,@body)
       (kill-buffer shell-buffer))))

(ert-deftest agent-shell-annotation-cancel-queueing-test ()
  "Test annotations are kept when quitting before they are queued."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (agent-shell-annotation-tests--with-busy-shell
      (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                 (lambda (&rest _) (signal 'quit nil))))
        (dolist (agent-shell-prefer-viewport-interaction '(nil t))
          (should (equal (condition-case nil
                             (agent-shell-send-dwim)
                           (quit 'quit))
                         'quit))
          (should agent-shell-annotation--items))))))

(ert-deftest agent-shell-annotation-queue-test ()
  "Test annotations are cleared once queued."
  (agent-shell-annotation-tests--with-file "one\n"
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (agent-shell-annotation-tests--with-busy-shell
      (let ((agent-shell-prefer-viewport-interaction nil)
            (queued nil))
        (cl-letf (((symbol-function 'agent-shell--prompt-queue-read)
                   (lambda (&rest args) (plist-get args :initial)))
                  ((symbol-function 'agent-shell-prompt-queue)
                   (lambda (prompt) (setq queued prompt))))
          (agent-shell-send-dwim))
        (should (string-search "Comment" queued))))
    (should-not agent-shell-annotation--items)
    (should-not agent-shell-annotation-mode)))

(ert-deftest agent-shell-annotation-submit-all-test ()
  "Test submitting depends on what the shell is doing and any draft."
  (dolist (case '(;; Idle.
                  ((:sent . submitted))
                  ((:viewport . t)
                   (:sent . submitted))
                  ((:busy . t)
                   (:sent . queued))
                  ;; Drafts are kept when queueing.
                  ((:busy . t)
                   (:draft . "draft")
                   (:sent . queued))
                  ((:draft . "draft")
                   (:sent . inserted-to-shell))
                  ((:viewport . t)
                   (:draft . "draft")
                   (:sent . inserted-to-shell))
                  ((:viewport . t)
                   (:viewport-draft . "draft")
                   (:sent . inserted-to-viewport))
                  ;; Not where the prompt goes.
                  ((:viewport-draft . "draft")
                   (:sent . submitted))))
    (agent-shell-annotation-tests--with-file "one\n"
      (agent-shell-annotation-tests--annotate "one" "Comment")
      (let ((agent-shell-prefer-viewport-interaction (map-elt case :viewport))
            (agent-shell-busy-submit-default-function #'agent-shell-busy-submit-queue)
            (sent nil)
            (messaged nil))
        (agent-shell-annotation-tests--with-busy-shell
          (cl-flet ((record (how text)
                      (push (list how (substring-no-properties text)) sent)
                      (agent-shell-annotation--clear-from-context-text text)))
            (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () directory))
                      ((symbol-function 'shell-maker-busy) (lambda () (map-elt case :busy)))
                      ((symbol-function 'agent-shell--prompt-input)
                       (lambda () (map-elt case :draft)))
                      ((symbol-function 'agent-shell-viewport--draft)
                       (lambda (&rest _) (map-elt case :viewport-draft)))
                      ((symbol-function 'y-or-n-p)
                       (lambda (_prompt) (ert-fail "Should not ask")))
                      ((symbol-function 'agent-shell--prompt-queue-enqueue)
                       (lambda (&rest args)
                         (record 'queued (plist-get args :prompt))))
                      ((symbol-function 'agent-shell-insert)
                       (lambda (&rest args)
                         (record (cond ((plist-get args :submit) 'submitted)
                                       (agent-shell-prefer-viewport-interaction
                                        'inserted-to-viewport)
                                       (t 'inserted-to-shell))
                                 (plist-get args :text))))
                      ((symbol-function 'message)
                       (lambda (&rest args) (setq messaged (apply #'format args)))))
              (agent-shell-annotation-submit-all))))
        (should (equal sent (list (list (map-elt case :sent)
                                        "foo.txt:1\n\n> one\n\nComment"))))
        (should (equal messaged
                       (when (memq (map-elt case :sent) '(inserted-to-shell inserted-to-viewport))
                         "Not submitted.  Added 1 comment to your unsent prompt")))
        (should-not agent-shell-annotation--items)))))

(ert-deftest agent-shell-annotation-viewport-submit-test ()
  "Test submitting from the viewport, which shows the prompt sent."
  (let ((shell-buffer (generate-new-buffer "*annotations shell*"))
        (submitted nil))
    (cl-letf (((symbol-function 'agent-shell-viewport--shell-buffer)
               (lambda (&rest _) shell-buffer))
              ((symbol-function 'agent-shell-viewport--busy-p) #'ignore)
              ((symbol-function 'agent-shell-viewport--position) #'ignore)
              ((symbol-function 'agent-shell-viewport--update-header) #'ignore)
              ((symbol-function 'agent-shell-viewport--clean-up) #'ignore)
              ((symbol-function 'agent-shell--insert-to-shell-buffer)
               (lambda (&rest args) (setq submitted args))))
      (unwind-protect
          (save-window-excursion
            (should-not (agent-shell-viewport--draft :shell-buffer shell-buffer))
            (agent-shell-viewport--show-buffer
             :append "foo" :submit t :shell-buffer shell-buffer)
            (should (equal (plist-get submitted :text) "foo"))
            (should (plist-get submitted :submit))
            (with-current-buffer (agent-shell-viewport--buffer :shell-buffer shell-buffer)
              (should (derived-mode-p 'agent-shell-viewport-view-mode))
              (should (string-search "foo" (buffer-string)))
              ;; Sent, so no longer a draft.
              (should-not (agent-shell-viewport--draft :shell-buffer shell-buffer))
              (setq agent-shell-viewport--compose-snapshot
                    '((:content . "set aside\n") (:location . 1)))
              (should (equal (agent-shell-viewport--draft :shell-buffer shell-buffer)
                             "set aside"))
              (agent-shell-viewport-edit-mode)
              (insert "typed")
              (should (equal (agent-shell-viewport--draft :shell-buffer shell-buffer)
                             "typed"))))
        (when-let* ((viewport-buffer (agent-shell-viewport--buffer
                                      :shell-buffer shell-buffer :existing-only t)))
          (kill-buffer viewport-buffer))
        (kill-buffer shell-buffer)))))

(ert-deftest agent-shell-annotation-submit-all-stale-test ()
  "Test submitting stale comments asks first, keeping them if declined."
  (agent-shell-annotation-tests--with-file "one\n"
    (should-error (agent-shell-annotation-submit-all) :type 'user-error)
    (agent-shell-annotation-tests--annotate "one" "Comment")
    (insert "!")
    (let ((asked nil))
      (agent-shell-annotation-tests--with-busy-shell
        (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () directory))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest _) (ert-fail "Should not submit")))
                  ((symbol-function 'y-or-n-p)
                   (lambda (prompt) (push prompt asked) nil)))
          (agent-shell-annotation-submit-all)))
      (should (equal asked '("Submit 1 comment (1 stale)? "))))
    (should agent-shell-annotation--items)))

(provide 'agent-shell-annotation-tests)

;;; agent-shell-annotation-tests.el ends here
