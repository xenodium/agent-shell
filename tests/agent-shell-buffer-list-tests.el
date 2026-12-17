;;; agent-shell-buffer-list-tests.el --- Tests for agent-shell-buffer-list -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-buffer-list)

;;; Code:

(cl-defun agent-shell-buffer-list-tests--make-shell (&key name title (directory "/tmp/"))
  "Return a fake Claude shell buffer NAME with session TITLE in DIRECTORY."
  (with-current-buffer (generate-new-buffer name)
    (setq major-mode 'agent-shell-mode)
    (setq default-directory directory)
    (setq-local shell-maker--config '((:name . "test")))
    (setq-local agent-shell--state
                (agent-shell--make-state
                 :buffer (current-buffer)
                 :agent-config '((:buffer-name . "Claude")
                                 (:identifier . claude))))
    (map-put! (map-elt agent-shell--state :session) :title title)
    (current-buffer)))

(defmacro agent-shell-buffer-list-tests--with-list (shells &rest body)
  "Run BODY in the shell list showing SHELLS, killing all of them afterwards.

BODY can refer to the shells as `shells'."
  (declare (indent 1))
  `(let ((agent-shell-show-config-icons nil)
         (shells ,shells))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-buffers)
                    (lambda () (seq-filter #'buffer-live-p shells)))
                   ((symbol-function 'agent-shell-status)
                    (lambda (&rest _) 'ready))
                   ((symbol-function 'pop-to-buffer) #'ignore))
           (agent-shell-list-buffers)
           (with-current-buffer agent-shell-buffer-list--buffer-name
             ,@body))
       (when-let* ((buffer (get-buffer agent-shell-buffer-list--buffer-name)))
         (kill-buffer buffer))
       (seq-do #'kill-buffer (seq-filter #'buffer-live-p shells)))))

(defun agent-shell-buffer-list-tests--goto (shell-buffer)
  "Move point to SHELL-BUFFER's line in the shell list, or fail the test."
  (goto-char (point-min))
  (while (and (not (eq (tabulated-list-get-id) shell-buffer))
              (zerop (forward-line 1))
              (not (eobp))))
  (should (eq (tabulated-list-get-id) shell-buffer)))

(ert-deftest agent-shell-list-buffers-lists-shells-test ()
  "Test each shell is listed with its name, status, title and location."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell
             :name "Claude @ proj" :title "Fix flaky tests"
             :directory (expand-file-name "~/src/proj/"))
            (agent-shell-buffer-list-tests--make-shell
             :name "Claude @ other"))
    (should (derived-mode-p 'agent-shell-buffer-list-mode))
    (should (equal (mapcar (lambda (entry)
                             (seq-map #'substring-no-properties (cadr entry)))
                           tabulated-list-entries)
                   '(("proj" "ready" "" "Fix flaky tests" "~/src/proj")
                     ("other" "ready" "" "" "/tmp"))))))

(ert-deftest agent-shell-buffer-list-active-test ()
  "Test the Active column shows time since activity, most recent first."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ c"))
    (with-current-buffer (nth 0 shells)
      (map-put! agent-shell--state :last-activity-time (time-subtract nil 7200)))
    (with-current-buffer (nth 2 shells)
      (map-put! agent-shell--state :last-activity-time (time-subtract nil 180)))
    (setq tabulated-list-sort-key '("Active" . nil))
    (revert-buffer)
    (should (equal (mapcar (lambda (entry)
                             (substring-no-properties (aref (cadr entry) 0)))
                           tabulated-list-entries)
                   '("c" "a" "b")))
    (should (equal (mapcar (lambda (entry)
                             (substring-no-properties (aref (cadr entry) 2)))
                           tabulated-list-entries)
                   '("3m" "2h" "")))
    (should (timerp agent-shell-buffer-list--clock-timer))))

(ert-deftest agent-shell-buffer-list-location-flush-right-test ()
  "Test Title fills the window, so Location ends at its right edge.

Locations longer than a third of the window keep their end."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell
             :name "Claude @ proj"
             :directory "/very/long/path/to/some/worktrees/fix-flaky-tests/"))
    (cl-letf (((symbol-function 'get-buffer-window) #'ignore)
              ((symbol-function 'frame-width) (lambda (&rest _) 60)))
      (revert-buffer))
    (should (equal (seq-map (lambda (column) (seq-take column 2))
                            tabulated-list-format)
                   '(("Name" 4) ("Status" 6) ("Active" 6) ("Title" 17) ("Location" 20))))
    (should (equal (substring-no-properties
                    (aref (cadr (car tabulated-list-entries)) 4))
                   "…ees/fix-flaky-tests"))
    (goto-char (point-min))
    (let ((line (buffer-substring-no-properties (line-beginning-position)
                                                (line-end-position))))
      (should (string-prefix-p "  proj ready " line))
      (should (string-suffix-p " …ees/fix-flaky-tests" line))
      (should (= (string-width line) 59)))))

(ert-deftest agent-shell-buffer-list-toggle-full-names-test ()
  "Test ( shows full buffer names and leaves out Title."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell
             :name "Claude @ proj: Fix flaky tests" :title "Fix flaky tests")
            (agent-shell-buffer-list-tests--make-shell
             :name "Claude @ other"))
    (should (eq (keymap-lookup agent-shell-buffer-list-mode-map "(")
                #'agent-shell-buffer-list-toggle-full-names))
    (setq tabulated-list-sort-key '("Title" . nil))
    (agent-shell-buffer-list-toggle-full-names)
    (should (equal (seq-map #'car tabulated-list-format)
                   '("Name" "Status" "Active" "Location")))
    (should (equal tabulated-list-sort-key '("Active" . nil)))
    (should (equal (mapcar (lambda (entry)
                             (substring-no-properties (aref (cadr entry) 0)))
                           tabulated-list-entries)
                   '("Claude @ proj: Fix flaky tests" "Claude @ other")))
    (agent-shell-buffer-list-toggle-full-names)
    (should (equal (seq-map #'car tabulated-list-format)
                   '("Name" "Status" "Active" "Title" "Location")))))

(ert-deftest agent-shell-buffer-list-kill-marked-test ()
  "Test k kills only the marked shells, which show a * tag."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ c"))
    (agent-shell-buffer-list-tests--goto (nth 0 shells))
    (agent-shell-buffer-list-mark)
    (agent-shell-buffer-list-tests--goto (nth 2 shells))
    (agent-shell-buffer-list-mark)
    (agent-shell-buffer-list-tests--goto (nth 0 shells))
    (should (looking-at-p "\\* "))
    (agent-shell-buffer-list-tests--goto (nth 1 shells))
    (should (looking-at-p "  "))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (should (equal prompt "Kill 2 shells? "))
                 t)))
      (agent-shell-buffer-list-kill))
    (should (equal (seq-map #'buffer-live-p shells) '(nil t nil)))
    (should (equal (mapcar #'car tabulated-list-entries)
                   (list (nth 1 shells))))))

(ert-deftest agent-shell-buffer-list-kill-at-point-test ()
  "Test k kills the shell at point when none are marked, if confirmed."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b"))
    (agent-shell-buffer-list-tests--goto (nth 1 shells))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_prompt) nil)))
      (agent-shell-buffer-list-kill))
    (should (seq-every-p #'buffer-live-p shells))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (should (equal prompt "Kill Claude @ b? "))
                 t)))
      (agent-shell-buffer-list-kill))
    (should (equal (seq-map #'buffer-live-p shells) '(t nil)))))

(ert-deftest agent-shell-buffer-list-marks-survive-refresh-test ()
  "Test marks stay on their shells as the list refreshes."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b"))
    (agent-shell-buffer-list-tests--goto (nth 1 shells))
    (agent-shell-buffer-list-mark)
    (revert-buffer)
    (agent-shell-buffer-list-tests--goto (nth 1 shells))
    (should (looking-at-p "\\* "))
    (agent-shell-buffer-list-toggle-marks)
    (agent-shell-buffer-list-tests--goto (nth 0 shells))
    (should (looking-at-p "\\* "))
    (agent-shell-buffer-list-tests--goto (nth 1 shells))
    (should (looking-at-p "  "))))

(ert-deftest agent-shell-buffer-list-mark-all-test ()
  "Test M and A mark every shell, for k to kill them all."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b"))
    (should (eq (keymap-lookup agent-shell-buffer-list-mode-map "M")
                #'agent-shell-buffer-list-mark-all))
    (should (eq (keymap-lookup agent-shell-buffer-list-mode-map "A")
                #'agent-shell-buffer-list-mark-all))
    (agent-shell-buffer-list-mark-all)
    (dolist (shell shells)
      (agent-shell-buffer-list-tests--goto shell)
      (should (looking-at-p "\\* ")))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (should (equal prompt "Kill 2 shells? "))
                 t)))
      (agent-shell-buffer-list-kill))
    (should-not (seq-some #'buffer-live-p shells))))

(ert-deftest agent-shell-buffer-list-refreshes-on-title-change-test ()
  "Test a shell's title change refreshes the list."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ proj"))
    (with-current-buffer (car shells)
      (agent-shell--set-session-title "Fix flaky tests"))
    (should (timerp agent-shell-buffer-list--refresh-timer))
    (agent-shell-buffer-list--refresh)
    (should (equal (substring-no-properties
                    (aref (cadr (car tabulated-list-entries)) 3))
                   "Fix flaky tests"))))

(ert-deftest agent-shell-buffer-list-rename-test ()
  "Test renaming the shell at point updates its title in the list."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b"))
    (with-current-buffer (nth 1 shells)
      (map-put! agent-shell--state :supports-session-set-title t)
      (map-put! (map-elt agent-shell--state :session) :id "session-b"))
    (agent-shell-buffer-list-tests--goto (nth 1 shells))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Fix flaky tests"))
              ((symbol-function 'agent-shell--send-request)
               (cl-function
                (lambda (&key on-success &allow-other-keys)
                  (funcall on-success '((title . "Fix flaky tests")))))))
      (agent-shell-buffer-list-rename))
    (agent-shell-buffer-list--refresh)
    (should (equal (seq-map (lambda (entry)
                              (substring-no-properties (aref (cadr entry) 3)))
                            tabulated-list-entries)
                   '("" "Fix flaky tests")))))

(ert-deftest agent-shell-buffer-list-rename-marked-test ()
  "Test renaming refuses multiple marked shells and uses a single marked one."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ a")
            (agent-shell-buffer-list-tests--make-shell :name "Claude @ b"))
    (let ((renamed nil))
      (cl-letf (((symbol-function 'agent-shell-rename-session)
                 (lambda ()
                   (interactive)
                   (push (current-buffer) renamed))))
        (agent-shell-buffer-list-mark-all)
        (should-error (agent-shell-buffer-list-rename) :type 'user-error)
        (should-not renamed)
        (agent-shell-buffer-list-unmark-all)
        (agent-shell-buffer-list-tests--goto (nth 1 shells))
        (agent-shell-buffer-list-mark)
        (agent-shell-buffer-list-tests--goto (nth 0 shells))
        (agent-shell-buffer-list-rename)
        (should (equal renamed (list (nth 1 shells))))))))

(ert-deftest agent-shell-buffer-list-unsubscribes-when-killed-test ()
  "Test killing the list removes its subscriptions from the shells."
  (agent-shell-buffer-list-tests--with-list
      (list (agent-shell-buffer-list-tests--make-shell :name "Claude @ proj"))
    (should (map-elt (buffer-local-value 'agent-shell--state (car shells))
                     :event-subscriptions))
    (kill-buffer (current-buffer))
    (should-not (map-elt (buffer-local-value 'agent-shell--state (car shells))
                         :event-subscriptions))
    (should-not (memq #'agent-shell-buffer-list--schedule-refresh
                      agent-shell-mode-hook))))

(provide 'agent-shell-buffer-list-tests)

;;; agent-shell-buffer-list-tests.el ends here
