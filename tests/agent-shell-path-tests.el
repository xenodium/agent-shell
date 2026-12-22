;;; agent-shell-path-tests.el --- Tests for agent-shell-path -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-path)

;;; Code:

(ert-deftest agent-shell--abbreviate-home-test ()
  "Paths under the home directory start with `~/'."
  (let ((process-environment (cons "HOME=/home/me" process-environment)))
    (should (equal (agent-shell--abbreviate-home "cd /home/me/code/app; make")
                   "cd ~/code/app; make"))
    (should (equal (agent-shell--abbreviate-home "/home/me/a /home/me/b")
                   "~/a ~/b"))
    ;; Home must be a whole leading component.
    (should (equal (agent-shell--abbreviate-home "/home/meow/code")
                   "/home/meow/code"))
    (should (equal (agent-shell--abbreviate-home "/tmp/home/me/code")
                   "/tmp/home/me/code"))
    (should (equal (agent-shell--abbreviate-home "/home/me")
                   "/home/me"))
    (should (equal (agent-shell--abbreviate-home nil) nil))))

(ert-deftest agent-shell--abbreviate-home-root-home-test ()
  "A home directory at `/' leaves text alone."
  (let ((process-environment (cons "HOME=/" process-environment)))
    (should (equal (agent-shell--abbreviate-home "cd /usr/local")
                   "cd /usr/local"))))

(ert-deftest agent-shell--elided-path-range-test ()
  "Long paths hide as little of their middle as fits the budget."
  (let ((elide (lambda (path)
                 (when-let* ((range (agent-shell--elided-path-range path)))
                   (concat (substring path 0 (car range))
                           "..."
                           (substring path (cdr range)))))))
    ;; Components come back from the end first, then the start.
    (should (equal (funcall elide "/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp/emacs-lisp")
                   "/opt/homebrew/.../lisp/emacs-lisp"))
    (should (equal (funcall elide "/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp")
                   "/opt/homebrew/.../emacs/31.1/lisp"))
    ;; Stops at the first component that does not fit.
    (should (equal (funcall elide "~/stuff/code/agent-shell/tests/agent-shell-path-tests.el")
                   "~/stuff/.../agent-shell-path-tests.el"))
    ;; A trailing slash stays with the last component.
    (should (equal (funcall elide "/usr/local/share/emacs/site-lisp/elpa/magit-20261201/magit.el/")
                   "/usr/.../magit-20261201/magit.el/"))
    ;; Long ends with little between are still elided where they can be.
    (should (equal (funcall elide "~/a-very-long-directory-name-indeed/another-long-one/file.el")
                   "~/a-very-long-directory-name-indeed/.../file.el"))
    ;; Fits the budget.
    (should-not (agent-shell--elided-path-range "~/stuff/code/ready-player"))
    (should-not (agent-shell--elided-path-range "~/stuff/code/shell-maker/main.el"))
    ;; Long, but its middle is no longer than the ellipsis.
    (should-not (agent-shell--elided-path-range
                 "~/a-very-long-directory-name-indeed/abc/file-name.el"))
    ;; Long, but with no middle components.
    (should-not (agent-shell--elided-path-range
                 "~/a-very-long-directory-name-indeed/file-name.el"))))

(ert-deftest agent-shell--elided-path-range-max-width-test ()
  "The max width decides how much hides, and nil hides nothing."
  (let ((agent-shell-elided-path-max-width 40))
    (should (equal (agent-shell--elided-path-range
                    "/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp/emacs-lisp")
                   '(14 . 51))))
  (let ((agent-shell-elided-path-max-width nil))
    (should-not (agent-shell--elided-path-range
                 "/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp/emacs-lisp"))
    (should (equal (agent-shell--elide-paths
                    "ls /opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp")
                   "ls /opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp"))))

(defconst agent-shell-path-tests--long-path
  "/opt/homebrew/Cellar/emacs-plus@31/31.1/share/emacs/31.1/lisp/emacs-lisp"
  "A path elided as \"/opt/homebrew/.../lisp/emacs-lisp\".")

(ert-deftest agent-shell--elide-paths-test ()
  "Long paths display elided while keeping their text."
  (let* ((command (concat "cd " agent-shell-path-tests--long-path "; make"))
         (text (agent-shell--elide-paths command)))
    (should (equal (substring-no-properties text) command))
    (should (equal (get-text-property (string-search "Cellar" text) 'display text)
                   "..."))
    ;; Both ends of the path stay visible.
    (should-not (get-text-property (string-search "/opt" text) 'display text))
    (should-not (get-text-property (string-search "lisp/emacs-lisp" text)
                                   'display text))
    ;; Text around the path is untouched.
    (should-not (get-text-property 0 'display text))
    (should-not (get-text-property (string-search ";" text) 'display text))))

(ert-deftest agent-shell--elide-paths-skips-urls-and-short-paths-test ()
  "URLs and short paths are left alone."
  (dolist (text '("open https://example.com/aaaaaaaaaaaaaaaaaaaa/bbbbbbbbbbbbbbbbbbbbbbbb/c"
                  "cd ~/stuff/code/ready-player"
                  "no paths here"))
    (let ((elided (agent-shell--elide-paths text)))
      (should (equal elided text))
      (should-not (text-property-not-all 0 (length elided) 'display nil elided))))
  (should (equal (agent-shell--elide-paths nil) nil)))

(ert-deftest agent-shell--reveal-elided-paths-test ()
  "Elided paths reveal on point's line and elide again once it leaves."
  (with-temp-buffer
    (insert "intro\n"
            (agent-shell--elide-paths
             (concat "cd " agent-shell-path-tests--long-path "; make"))
            " "
            (agent-shell--elide-paths
             "ls ~/stuff/code/agent-shell/tests/agent-shell-path-tests.el")
            "\noutro")
    (let ((first (1+ (string-search "Cellar" (buffer-string))))
          (second (1+ (string-search "code/agent-shell" (buffer-string)))))
      (goto-char (point-min))
      (agent-shell--reveal-elided-paths)
      (should (equal (get-text-property first 'display) "..."))
      ;; Every path on point's line reveals, wherever point is on it.
      (forward-line 1)
      (agent-shell--reveal-elided-paths)
      (should-not (get-text-property first 'display))
      (should-not (get-text-property second 'display))
      (end-of-line)
      (agent-shell--reveal-elided-paths)
      (should-not (get-text-property first 'display))
      (forward-line 1)
      (agent-shell--reveal-elided-paths)
      (should (equal (get-text-property first 'display) "..."))
      (should (equal (get-text-property second 'display) "...")))))

(ert-deftest agent-shell--reveal-elided-paths-replaced-text-test ()
  "Text elided anew on point's line reveals on the next command."
  (with-temp-buffer
    (insert (agent-shell--elide-paths (concat "cd " agent-shell-path-tests--long-path)))
    (agent-shell--reveal-elided-paths)
    (erase-buffer)
    (insert (agent-shell--elide-paths (concat "ls " agent-shell-path-tests--long-path)))
    (agent-shell--reveal-elided-paths)
    (should-not (get-text-property (1+ (string-search "Cellar" (buffer-string)))
                                   'display))))

(provide 'agent-shell-path-tests)
;;; agent-shell-path-tests.el ends here
