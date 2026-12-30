;;; agent-shell-session-restore-tests.el --- Tests for agent-shell-session-restore -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell)
(require 'agent-shell-session-restore)

;;; Code:

(cl-defun agent-shell-session-restore-tests--make-shell (&key session-id
                                                                resume-session-id
                                                                supports-session-load
                                                                supports-session-resume
                                                                (request-count 0))
  "Return a fake shell buffer with the given session state.

Its state holds SESSION-ID, RESUME-SESSION-ID, SUPPORTS-SESSION-LOAD,
SUPPORTS-SESSION-RESUME and REQUEST-COUNT."
  (let ((buffer (generate-new-buffer "*agent-shell-session-restore-test*")))
    (with-current-buffer buffer
      (setq default-directory "/tmp/")
      (setq-local agent-shell--state
                  (agent-shell--make-state
                   :buffer buffer
                   :agent-config (agent-shell-make-agent-config
                                  :identifier 'test
                                  :mode-line-name "Test")))
      (map-put! agent-shell--state :session (list (cons :id session-id)))
      (map-put! agent-shell--state :resume-session-id resume-session-id)
      (map-put! agent-shell--state :supports-session-load supports-session-load)
      (map-put! agent-shell--state :supports-session-resume supports-session-resume)
      (map-put! agent-shell--state :request-count request-count))
    buffer))

(ert-deftest agent-shell--restorable-session-test ()
  "Test only used sessions their agent can restore are restorable.

Used means resumed into the shell, or prompted from it."
  (let ((loadable (agent-shell-session-restore-tests--make-shell
                   :session-id "loadable" :supports-session-load t
                   :request-count 1))
        (resumable (agent-shell-session-restore-tests--make-shell
                    :session-id "resumable" :resume-session-id "resumable"
                    :supports-session-resume t))
        (unsupported (agent-shell-session-restore-tests--make-shell
                      :session-id "unsupported" :request-count 1))
        (no-session (agent-shell-session-restore-tests--make-shell
                     :supports-session-load t :request-count 1))
        (unprompted (agent-shell-session-restore-tests--make-shell
                     :session-id "unprompted" :supports-session-load t))
        (resumed-another (agent-shell-session-restore-tests--make-shell
                          :session-id "new" :resume-session-id "old"
                          :supports-session-load t)))
    (unwind-protect
        (progn
          (should (equal (agent-shell--restorable-session loadable)
                         `((:identifier . test)
                           (:session-id . "loadable")
                           (:cwd . "/tmp/")
                           (:buffer-name . ,(buffer-name loadable))
                           (:fixed-name . nil)
                           (:last-activity-time . nil))))
          (should (equal (map-elt (agent-shell--restorable-session resumable)
                                  :session-id)
                         "resumable"))
          (with-current-buffer resumable
            (setq default-directory "/tmp"))
          (should (equal (map-elt (agent-shell--restorable-session resumable)
                                  :cwd)
                         "/tmp/"))
          (should-not (agent-shell--restorable-session unsupported))
          (should-not (agent-shell--restorable-session no-session))
          (should-not (agent-shell--restorable-session unprompted))
          (should-not (agent-shell--restorable-session resumed-another)))
      (seq-do #'kill-buffer (list loadable resumable unsupported no-session
                                  unprompted resumed-another)))))

(ert-deftest agent-shell--saved-sessions-file-test ()
  "Test saved sessions follow `shell-maker-root-path' as it changes."
  (let ((shell-maker-root-path "/first/"))
    (should (equal (agent-shell--saved-sessions-file)
                   (expand-file-name "/first/agent-shell/sessions.eld")))
    (setq shell-maker-root-path "/second")
    (should (equal (agent-shell--saved-sessions-file)
                   (expand-file-name "/second/agent-shell/sessions.eld")))))

(ert-deftest agent-shell--save-sessions-test ()
  "Test saving writes restorable sessions, and deletes the file without any."
  (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (noninteractive nil)
         (restorable (agent-shell-session-restore-tests--make-shell
                      :session-id "restorable" :supports-session-load t
                      :request-count 1))
         (unsupported (agent-shell-session-restore-tests--make-shell
                       :session-id "unsupported" :request-count 1))
         (shells (list restorable unsupported)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'agent-shell-buffers) (lambda () shells)))
          (agent-shell--save-sessions)
          (should (equal (agent-shell--read-saved-sessions saved-sessions-file)
                         `(((:identifier . test)
                            (:session-id . "restorable")
                            (:cwd . "/tmp/")
                            (:buffer-name . ,(buffer-name restorable))
                            (:fixed-name . nil)
                            (:last-activity-time . nil)))))
          (setq shells (list unsupported))
          (agent-shell--save-sessions)
          (should-not (file-exists-p saved-sessions-file)))
      (seq-do #'kill-buffer (list restorable unsupported))
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell--save-sessions-batch-test ()
  "Test saving is skipped in batch mode."
  (let ((saved-sessions-file
         (expand-file-name "sessions.eld" (make-temp-file "sessions" t)))
        (noninteractive t)
        (shell (agent-shell-session-restore-tests--make-shell
                :session-id "restorable" :supports-session-load t
                :request-count 1)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'agent-shell-buffers)
                   (lambda () (list shell))))
          (agent-shell--save-sessions)
          (should-not (file-exists-p saved-sessions-file)))
      (kill-buffer shell))))

(ert-deftest agent-shell--save-sessions-not-remembered-test ()
  "Test the saved sessions file is left as is when not remembering sessions."
  (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (noninteractive nil)
         (agent-shell-remember-sessions nil)
         (saved '(((:session-id . "from-another-emacs"))))
         (shell (agent-shell-session-restore-tests--make-shell
                 :session-id "restorable" :supports-session-load t
                 :request-count 1))
         (shells (list shell)))
    (agent-shell--write-sessions :sessions saved :file saved-sessions-file)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'agent-shell-buffers) (lambda () shells)))
          (agent-shell--save-sessions)
          (should (equal (agent-shell--read-saved-sessions saved-sessions-file)
                         saved))
          ;; Without sessions to save, the file isn't deleted either.
          (setq shells nil)
          (agent-shell--save-sessions)
          (should (equal (agent-shell--read-saved-sessions saved-sessions-file)
                         saved)))
      (kill-buffer shell)
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell--schedule-save-sessions-test ()
  "Test scheduled saves run once, leaving out killed shells.

Once Emacs is exiting, the sessions saved on exit are kept."
  (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (noninteractive nil)
         (agent-shell--emacs-exiting nil)
         (agent-shell--save-sessions-timer nil)
         (kept (agent-shell-session-restore-tests--make-shell
                :session-id "kept" :supports-session-load t :request-count 1))
         (killed (agent-shell-session-restore-tests--make-shell
                  :session-id "killed" :supports-session-load t :request-count 1))
         (shells (list kept killed))
         (scheduled nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'agent-shell-buffers) (lambda () shells))
                  ((symbol-function 'run-at-time)
                   (lambda (_time _repeat function)
                     (push function scheduled)
                     'timer)))
          (cl-flet ((saved-ids ()
                      (seq-map (lambda (session) (map-elt session :session-id))
                               (agent-shell--read-saved-sessions
                                saved-sessions-file))))
            (agent-shell--save-sessions)
            (setq shells (list kept))
            (agent-shell--schedule-save-sessions)
            (agent-shell--schedule-save-sessions)
            (should (= (seq-length scheduled) 1))
            ;; Nothing saved until the timer runs.
            (should (equal (saved-ids) '("kept" "killed")))
            (funcall (pop scheduled))
            (should (equal (saved-ids) '("kept")))
            (should-not agent-shell--save-sessions-timer)
            ;; Exiting saves every shell, and killing them after keeps them.
            (setq shells (list kept killed))
            (agent-shell--save-sessions-on-exit)
            (setq shells (list kept))
            (agent-shell--schedule-save-sessions)
            (funcall (pop scheduled))
            (should (equal (saved-ids) '("kept" "killed")))))
      (seq-do #'kill-buffer (list kept killed))
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell-restore-all-sessions-test ()
  "Test restoring starts each restorable session and skips the rest."
  (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (cwd (file-name-as-directory (make-temp-file "cwd" t)))
         (taken (generate-new-buffer "Taken @ proj"))
         (open (agent-shell-session-restore-tests--make-shell
                :session-id "open" :supports-session-load t))
         (resuming (agent-shell-session-restore-tests--make-shell
                    :resume-session-id "resuming"))
         (config (agent-shell-make-agent-config
                  :identifier 'test
                  :mode-line-name "Test"))
         (agent-shell-agent-configs (list config))
         (started nil)
         (started-buffers nil)
         (displayed nil)
         (agent-shell-prefer-viewport-interaction nil)
         (warnings nil)
         (prompt nil))
    (with-temp-file saved-sessions-file
      (prin1 `(((:identifier . test)
                (:session-id . "free")
                (:cwd . ,cwd)
                (:buffer-name . "Free @ proj")
                (:last-activity-time . (1 2 0 0)))
               ((:identifier . test)
                (:session-id . "taken")
                (:cwd . ,cwd)
                (:buffer-name . ,(buffer-name taken)))
               ((:identifier . unknown)
                (:session-id . "unknown")
                (:cwd . ,cwd)
                (:buffer-name . "Unknown @ proj"))
               ((:identifier . test)
                (:session-id . "gone")
                (:cwd . "/no/such/dir/")
                (:buffer-name . "Gone @ proj"))
               ((:identifier . test)
                (:session-id . "open")
                (:cwd . ,cwd)
                (:buffer-name . "Open @ proj"))
               ((:identifier . test)
                (:session-id . "resuming")
                (:cwd . ,cwd)
                (:buffer-name . "Resuming @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'y-or-n-p)
                   (lambda (question) (setq prompt question) t))
                  ((symbol-function 'agent-shell-buffers)
                   (lambda () (list open resuming)))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (push args started)
                     (car (push (generate-new-buffer (plist-get args :session-id))
                                started-buffers))))
                  ((symbol-function 'agent-shell--display-buffer)
                   (lambda (buffer) (push buffer displayed)))
                  ((symbol-function 'display-warning)
                   (lambda (_type message &rest _) (push message warnings))))
          (agent-shell-restore-all-sessions)
          (should (equal prompt "Restore 4 agent-shell sessions?"))
          (should (equal displayed (last started-buffers)))
          (should (equal (nreverse started)
                         `((:config ,config :session-id "free" :cwd ,cwd
                                    :buffer-name "Free @ proj"
                                    :fixed-buffer-name nil
                                    :last-activity-time (1 2 0 0)
                                    :new-session t :no-focus t)
                           (:config ,config :session-id "taken" :cwd ,cwd
                                    :buffer-name nil
                                    :fixed-buffer-name nil
                                    :last-activity-time nil
                                    :new-session t :no-focus t))))
          (should (equal (nreverse warnings)
                         '("unknown: no such agent config, skipping restoration"
                           "test: /no/such/dir/ no longer exists, skipping restoration")))
          (should (equal (seq-take (seq-remove (lambda (buffer)
                                                 (get-buffer-window buffer))
                                               (buffer-list))
                                   2)
                         (reverse started-buffers)))
          (should-not (file-exists-p saved-sessions-file)))
      (seq-do #'kill-buffer (append (list taken open resuming) started-buffers))
      (delete-directory cwd)
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell--restored-last-activity-time-test ()
  "Test a restored shell keeps its saved activity time until prompted."
  (let ((shell (agent-shell-session-restore-tests--make-shell
                :session-id "restored" :resume-session-id "restored"
                :supports-session-load t))
        (saved-time '(1 2 0 0)))
    (unwind-protect
        (with-current-buffer shell
          (setq major-mode 'agent-shell-mode)
          (map-put! agent-shell--state :last-activity-time saved-time)
          (map-put! agent-shell--state :client (acp-make-client
                                                :command "unused"
                                                :context-buffer shell))
          (cl-letf (((symbol-function 'agent-shell--on-notification) #'ignore)
                    ((symbol-function 'agent-shell--schedule-save-sessions) #'ignore)
                    ((symbol-function 'agent-shell--emit-event) #'ignore))
            (agent-shell--subscribe-to-client-events :state agent-shell--state)
            (cl-flet ((notify ()
                        (dolist (handler (map-nested-elt agent-shell--state
                                                         '(:client :notification-handlers)))
                          (funcall handler '((method . "session/update"))))))
              ;; From loading the session.
              (notify)
              (should (equal (agent-shell-last-activity-time) saved-time))
              ;; Saved again unprompted, it's still the original time.
              (should (equal (map-elt (agent-shell--restorable-session shell)
                                      :last-activity-time)
                             saved-time))
              ;; Once prompted, notifications are activity too.
              (map-put! agent-shell--state :request-count 1)
              (notify)
              (should (time-less-p saved-time (agent-shell-last-activity-time))))
            ;; Starting the agent isn't activity, unlike prompting.  Either
            ;; may fail past recording it, with no agent to talk to.
            (map-put! agent-shell--state :client nil)
            (map-put! agent-shell--state :last-activity-time saved-time)
            (ignore-errors (agent-shell--handle :shell-buffer shell))
            (should (equal (agent-shell-last-activity-time) saved-time))
            (ignore-errors (agent-shell--handle :command "hi" :shell-buffer shell))
            (should (time-less-p saved-time (agent-shell-last-activity-time)))))
      (kill-buffer shell))))

(ert-deftest agent-shell--restorable-session-fixed-name-test ()
  "Test a shell with a fixed name saves it as fixed."
  (let ((shell (agent-shell-session-restore-tests--make-shell
                :session-id "fixed" :supports-session-load t :request-count 1)))
    (unwind-protect
        (progn
          (with-current-buffer shell
            (setq-local agent-shell-buffer-name-format 'fixed))
          (should (map-elt (agent-shell--restorable-session shell) :fixed-name)))
      (kill-buffer shell))))

(ert-deftest agent-shell--restorable-session-base-name-test ()
  "Test generated names save their base, so the title is generated again.
Names from symbol formats, and fixed ones, save as they are."
  (dolist (case '((agent-shell-buffer-name-with-title "Test @ proj<2>")
                  (default "Test @ proj: Fix flaky tests")
                  (fixed "Test @ proj: Fix flaky tests")))
    (let ((shell (agent-shell-session-restore-tests--make-shell
                  :session-id "titled" :supports-session-load t :request-count 1)))
      (unwind-protect
          (with-current-buffer shell
            (rename-buffer "Test @ proj: Fix flaky tests")
            (map-put! agent-shell--state :base-buffer-name "Test @ proj<2>")
            (setq-local agent-shell-buffer-name-format (nth 0 case))
            (should (equal (map-elt (agent-shell--restorable-session shell)
                                    :buffer-name)
                           (nth 1 case))))
        (kill-buffer shell)))))

(ert-deftest agent-shell-restore-all-sessions-fixed-name-test ()
  "Test only a fixed name restored as saved stays fixed."
  (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (config (agent-shell-make-agent-config :identifier 'test :buffer-name "Test"))
         (agent-shell-agent-configs (list config))
         (cwd (file-name-as-directory (make-temp-file "cwd" t)))
         (taken (generate-new-buffer "Taken @ proj"))
         (started nil)
         (started-buffers nil))
    (with-temp-file saved-sessions-file
      (prin1 `(((:identifier . test) (:session-id . "free") (:cwd . ,cwd)
                (:buffer-name . "Free @ proj") (:fixed-name . t))
               ((:identifier . test) (:session-id . "taken") (:cwd . ,cwd)
                (:buffer-name . ,(buffer-name taken)) (:fixed-name . t)))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'y-or-n-p) (lambda (_) t))
                  ((symbol-function 'agent-shell-buffers) (lambda () nil))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (push args started)
                     (car (push (generate-new-buffer (plist-get args :session-id))
                                started-buffers))))
                  ((symbol-function 'agent-shell--display-buffer) #'ignore))
          (agent-shell-restore-all-sessions)
          (should (equal (mapcar (lambda (args)
                                   (plist-get args :fixed-buffer-name))
                                 (nreverse started))
                         '(t nil))))
      (seq-do #'kill-buffer (cons taken started-buffers))
      (delete-directory cwd)
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell-restore-all-sessions-upgrades-default-names-test ()
  "Test restoring names saved with the `default' prefix names them as titled.
Fixed names are restored as saved, and so is everything under other formats."
  (dolist (case '((agent-shell-buffer-name-with-title nil "Test @ proj<2>")
                  (agent-shell-buffer-name-with-title t "Test Agent @ proj<2>")
                  (default nil "Test Agent @ proj<2>")))
    (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
           (agent-shell-buffer-name-format (nth 0 case))
           (config (agent-shell-make-agent-config :identifier 'test :buffer-name "Test"))
           (agent-shell-agent-configs (list config))
           (cwd (file-name-as-directory (make-temp-file "cwd" t)))
           (started nil)
           (started-buffers nil))
      (with-temp-file saved-sessions-file
        (prin1 `(((:identifier . test) (:session-id . "old") (:cwd . ,cwd)
                  (:buffer-name . "Test Agent @ proj<2>")
                  (:fixed-name . ,(nth 1 case))))
               (current-buffer)))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                     (lambda () saved-sessions-file))
                    ((symbol-function 'y-or-n-p) (lambda (_) t))
                    ((symbol-function 'agent-shell-buffers) (lambda () nil))
                    ((symbol-function 'agent-shell--start)
                     (lambda (&rest args)
                       (push args started)
                       (car (push (generate-new-buffer (plist-get args :session-id))
                                  started-buffers))))
                    ((symbol-function 'agent-shell--display-buffer) #'ignore))
            (agent-shell-restore-all-sessions)
            (should (equal (plist-get (car started) :buffer-name) (nth 2 case))))
        (seq-do #'kill-buffer started-buffers)
        (delete-directory cwd)
        (when (file-exists-p saved-sessions-file)
          (delete-file saved-sessions-file))))))

(ert-deftest agent-shell--raise-buffers-test ()
  "Test raising buffers puts them on top, in order, leaving windows as they were."
  (let ((first (generate-new-buffer "first"))
        (second (generate-new-buffer "second"))
        (shown (window-buffer)))
    (unwind-protect
        (progn
          (agent-shell--raise-buffers (list first second))
          (should (eq (window-buffer) shown))
          (should (equal (seq-take (seq-remove (lambda (buffer)
                                                 (get-buffer-window buffer))
                                               (buffer-list))
                                   2)
                         (list first second))))
      (seq-do #'kill-buffer (list first second)))))

(ert-deftest agent-shell-restore-all-sessions-viewport-test ()
  "Test restoring shows the first restored shell's viewport when preferred."
  (let* ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (cwd (file-name-as-directory (make-temp-file "cwd" t)))
         (agent-shell-agent-configs (list (agent-shell-make-agent-config
                                           :identifier 'test
                                           :mode-line-name "Test")))
         (agent-shell-prefer-viewport-interaction t)
         (started-buffers nil)
         (viewport-shells nil))
    (with-temp-file saved-sessions-file
      (prin1 `(((:identifier . test)
                (:session-id . "first")
                (:cwd . ,cwd)
                (:buffer-name . "First @ proj"))
               ((:identifier . test)
                (:session-id . "second")
                (:cwd . ,cwd)
                (:buffer-name . "Second @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'agent-shell-buffers) #'ignore)
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (car (push (generate-new-buffer (plist-get args :session-id))
                                started-buffers))))
                  ((symbol-function 'agent-shell-viewport--show-buffer)
                   (lambda (&rest args)
                     (push (plist-get args :shell-buffer) viewport-shells)))
                  ((symbol-function 'agent-shell--display-buffer)
                   (lambda (&rest _) (error "Should show the viewport instead"))))
          (agent-shell-restore-all-sessions)
          (should (equal viewport-shells (last started-buffers))))
      (seq-do #'kill-buffer started-buffers)
      (delete-directory cwd)
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell-restore-all-sessions-declined-test ()
  "Test declining forgets the saved sessions, so they're not offered again."
  (let ((saved-sessions-file (make-temp-file "sessions" nil ".eld")))
    (with-temp-file saved-sessions-file
      (prin1 '(((:identifier . test)
                (:session-id . "kept")
                (:cwd . "/tmp/")
                (:buffer-name . "Kept @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'y-or-n-p) #'ignore)
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest _) (error "Should not start"))))
          (agent-shell-restore-all-sessions)
          (should-not (file-exists-p saved-sessions-file)))
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell-save-sessions-test ()
  "Test saving writes restorable sessions to the given file.

Asks before overwriting, and errors without any session to save."
  (let* ((file (expand-file-name "saved/sessions.eld" (make-temp-file "sessions" t)))
         (restorable (agent-shell-session-restore-tests--make-shell
                      :session-id "restorable" :supports-session-load t
                      :request-count 1))
         (unsupported (agent-shell-session-restore-tests--make-shell
                       :session-id "unsupported" :request-count 1))
         (shells (list restorable unsupported))
         (overwrite nil)
         (prompts nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () shells))
                  ((symbol-function 'y-or-n-p)
                   (lambda (question) (push question prompts) overwrite)))
          (agent-shell-save-sessions file)
          (should-not prompts)
          (should (equal (agent-shell--read-saved-sessions file)
                         `(((:identifier . test)
                            (:session-id . "restorable")
                            (:cwd . "/tmp/")
                            (:buffer-name . ,(buffer-name restorable))
                            (:fixed-name . nil)
                            (:last-activity-time . nil)))))
          ;; Declining to overwrite keeps the file as it was.
          (setq shells (list restorable restorable))
          (agent-shell-save-sessions file)
          (should (equal prompts (list (format "Overwrite %s?"
                                               (abbreviate-file-name file)))))
          (should (equal (seq-length (agent-shell--read-saved-sessions file)) 1))
          (setq overwrite t)
          (agent-shell-save-sessions file)
          (should (equal (seq-length (agent-shell--read-saved-sessions file)) 2))
          (setq shells (list unsupported))
          (should (equal (cadr (should-error (agent-shell-save-sessions file)
                                             :type 'user-error))
                         "No sessions to save"))
          (should (file-exists-p file)))
      (seq-do #'kill-buffer (list restorable unsupported))
      (delete-directory (file-name-directory (directory-file-name
                                              (file-name-directory file)))
                        t))))

(ert-deftest agent-shell-restore-sessions-test ()
  "Test restoring from a file skips open sessions and keeps the file."
  (let ((file (make-temp-file "sessions" nil ".eld"))
        (cwd (file-name-as-directory (make-temp-file "cwd" t)))
        (open (agent-shell-session-restore-tests--make-shell
               :session-id "open" :supports-session-load t))
        (agent-shell-agent-configs (list (agent-shell-make-agent-config
                                          :identifier 'test
                                          :mode-line-name "Test")))
        (agent-shell-prefer-viewport-interaction nil)
        (started nil)
        (started-buffers nil))
    (with-temp-file file
      (prin1 `(((:identifier . test)
                (:session-id . "free")
                (:cwd . ,cwd)
                (:buffer-name . "Free @ proj"))
               ((:identifier . test)
                (:session-id . "open")
                (:cwd . ,cwd)
                (:buffer-name . "Open @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (error "Should not ask")))
                  ((symbol-function 'agent-shell-buffers)
                   (lambda () (cons open started-buffers)))
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest args)
                     (push (plist-get args :session-id) started)
                     (car (push (generate-new-buffer (plist-get args :session-id))
                                started-buffers))))
                  ((symbol-function 'agent-shell--display-buffer) #'ignore))
          (should (equal (agent-shell-restore-sessions file) started-buffers))
          (should (equal started '("free")))
          (should (file-exists-p file))
          ;; Restoring again finds every session already open.
          (cl-letf (((symbol-function 'agent-shell--session-open-p) (lambda (_) t)))
            (should (equal (cadr (should-error (agent-shell-restore-sessions file)
                                               :type 'user-error))
                           (format "No sessions to restore from %s"
                                   (abbreviate-file-name file))))))
      (seq-do #'kill-buffer (cons open started-buffers))
      (delete-directory cwd)
      (delete-file file))))

(ert-deftest agent-shell--offer-saved-sessions-test ()
  "Test saved sessions are offered only with none open and some saved.

Never in batch mode, while restoring or when not remembering sessions."
  (let ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
        (noninteractive nil)
        (agent-shell--restoring-sessions nil)
        (shell (generate-new-buffer "shell"))
        (shells nil)
        (offered nil)
        (restores nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'agent-shell-buffers) (lambda () shells))
                  ((symbol-function 'agent-shell-restore-all-sessions)
                   (lambda () (setq offered t shells restores))))
          ;; Nothing saved.
          (should-not (agent-shell--offer-saved-sessions))
          (should-not offered)
          (with-temp-file saved-sessions-file
            (prin1 '(((:identifier . test)
                      (:session-id . "saved")
                      (:cwd . "/tmp/")
                      (:buffer-name . "Saved @ proj")))
                   (current-buffer)))
          ;; A shell is already open.
          (setq shells (list shell))
          (should-not (agent-shell--offer-saved-sessions))
          (should-not offered)
          (setq shells nil)
          (let ((noninteractive t))
            (should-not (agent-shell--offer-saved-sessions)))
          (let ((agent-shell--restoring-sessions t))
            (should-not (agent-shell--offer-saved-sessions)))
          (let ((agent-shell-remember-sessions nil))
            (should-not (agent-shell--offer-saved-sessions)))
          (should-not offered)
          ;; Declined, or every session skipped.
          (setq shells nil)
          (should-not (agent-shell--offer-saved-sessions))
          (should offered)
          (setq shells nil offered nil restores (list shell))
          (should (equal (agent-shell--offer-saved-sessions) (list shell)))
          (should offered))
      (kill-buffer shell)
      (when (file-exists-p saved-sessions-file)
        (delete-file saved-sessions-file)))))

(ert-deftest agent-shell--restore-sessions-offers-none-test ()
  "Test starting restored shells offers no saved sessions."
  (let ((cwd (file-name-as-directory (make-temp-file "cwd" t)))
        (agent-shell-agent-configs (list (agent-shell-make-agent-config
                                          :identifier 'test
                                          :mode-line-name "Test")))
        (restoring nil)
        (started-buffers nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--start)
                   (lambda (&rest _)
                     (push agent-shell--restoring-sessions restoring)
                     (car (push (generate-new-buffer "restored") started-buffers))))
                  ((symbol-function 'agent-shell--display-buffer) #'ignore))
          (agent-shell--restore-sessions `(((:identifier . test)
                                            (:session-id . "saved")
                                            (:cwd . ,cwd)
                                            (:buffer-name . "Saved @ proj"))))
          (should (equal restoring '(t)))
          (should-not agent-shell--restoring-sessions))
      (seq-do #'kill-buffer started-buffers)
      (delete-directory cwd))))

(ert-deftest agent-shell-restore-sessions-offers-saved-first-test ()
  "Test restoring from a file first offers sessions saved on exit.

Restoring from the file would otherwise save over them."
  (let ((file (make-temp-file "sessions" nil ".eld"))
        (calls nil))
    (with-temp-file file
      (prin1 '(((:identifier . test)
                (:session-id . "free")
                (:cwd . "/tmp/")
                (:buffer-name . "Free @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--offer-saved-sessions)
                   (lambda () (push 'offer calls) nil))
                  ((symbol-function 'agent-shell--restore-sessions)
                   (lambda (_) (push 'restore calls) nil)))
          (agent-shell-restore-sessions file)
          (should (equal (nreverse calls) '(offer restore))))
      (delete-file file))))

(ert-deftest agent-shell--start-offers-saved-sessions-test ()
  "Test starting a shell first offers saved sessions.

Restoring them leaves the starting buffer and windows as they were."
  (let ((origin (current-buffer))
        (windows (current-window-configuration))
        (other (generate-new-buffer "other"))
        (offered nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--offer-saved-sessions)
                   (lambda ()
                     (setq offered t)
                     (switch-to-buffer other)
                     nil))
                  ((symbol-function 'agent-shell--make-shell-maker-config)
                   (lambda (&rest _)
                     (throw 'started (list (current-buffer)
                                           (compare-window-configurations
                                            windows (current-window-configuration)))))))
          (should (equal (catch 'started
                           (agent-shell--start :config (agent-shell-make-agent-config
                                                        :identifier 'test
                                                        :mode-line-name "Test")))
                         (list origin t)))
          (should offered))
      (kill-buffer other))))

(ert-deftest agent-shell--set-session-from-response-saves-sessions-test ()
  "Test setting a shell's session saves sessions, so a resumed one is kept."
  (let ((saved nil))
    (with-temp-buffer
      (setq-local agent-shell--state (list (cons :session nil)))
      (cl-letf (((symbol-function 'agent-shell--session-from-response)
                 (lambda (&rest _) '((:id . "abc"))))
                ((symbol-function 'agent-shell--save-config-options) #'ignore)
                ((symbol-function 'agent-shell--schedule-save-sessions)
                 (lambda ()
                   (setq saved (map-nested-elt agent-shell--state '(:session :id))))))
        (agent-shell--set-session-from-response :acp-response nil :acp-session-id "abc")
        (should (equal saved "abc"))))))

(ert-deftest agent-shell-offers-saved-sessions-test ()
  "Test `agent-shell' starts no shell when it restored saved ones.

A prefix argument skips the offer."
  (let ((restored nil)
        (dwim-args nil))
    (cl-letf (((symbol-function 'agent-shell--offer-saved-sessions)
               (lambda () restored))
              ((symbol-function 'agent-shell--dwim)
               (lambda (&rest args) (push (or args 'plain) dwim-args))))
      (agent-shell)
      (should (equal dwim-args '(plain)))
      (setq dwim-args nil restored (list 'shell))
      (agent-shell)
      (should-not dwim-args)
      (agent-shell '(4))
      (should (equal dwim-args '((:new-shell t)))))))

(ert-deftest agent-shell-restore-all-sessions-all-open-test ()
  "Test restoring when every saved session is already open."
  (let ((saved-sessions-file (make-temp-file "sessions" nil ".eld"))
        (open (agent-shell-session-restore-tests--make-shell
               :session-id "open" :supports-session-load t)))
    (with-temp-file saved-sessions-file
      (prin1 '(((:identifier . test)
                (:session-id . "open")
                (:cwd . "/tmp/")
                (:buffer-name . "Open @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
                   (lambda () saved-sessions-file))
                  ((symbol-function 'agent-shell-buffers)
                   (lambda () (list open))))
          (should (equal (cadr (should-error (agent-shell-restore-all-sessions)
                                             :type 'user-error))
                         "No sessions to restore")))
      (kill-buffer open)
      (delete-file saved-sessions-file))))

(ert-deftest agent-shell-restore-all-sessions-without-sessions-test ()
  "Test restoring without saved sessions."
  (cl-letf (((symbol-function 'agent-shell--saved-sessions-file)
             (lambda ()
               (expand-file-name "sessions.eld" (make-temp-file "sessions" t)))))
    (should (equal (cadr (should-error (agent-shell-restore-all-sessions)
                                       :type 'user-error))
                   "No sessions to restore"))))

(ert-deftest agent-shell--start-buffer-name-test ()
  "Test `agent-shell--start' names the shell BUFFER-NAME when given."
  (let ((config (agent-shell-make-agent-config
                 :identifier 'test
                 :mode-line-name "Test"
                 :buffer-name "Test")))
    (cl-letf (((symbol-function 'shell-maker-start-v2)
               (lambda (&rest args)
                 (throw 'started (plist-get args :buffer-name)))))
      (should (equal (catch 'started
                       (agent-shell--start :config config
                                           :cwd "/tmp/"
                                           :buffer-name "Restored @ proj"))
                     "Restored @ proj"))
      (should (string-prefix-p "Test @ "
                               (catch 'started
                                 (agent-shell--start :config config
                                                     :cwd "/tmp/")))))))

(ert-deftest agent-shell--start-last-activity-time-test ()
  "Test `agent-shell--start' starts the shell with LAST-ACTIVITY-TIME."
  (let ((buffer (generate-new-buffer "*agent-shell-session-restore-test*"))
        (fake-process (start-process "fake-agent" nil "cat")))
    (unwind-protect
        (cl-letf (((symbol-function 'shell-maker-start-v2)
                   (lambda (&rest _args)
                     (with-current-buffer buffer
                       (setq major-mode 'agent-shell-mode))
                     buffer))
                  ((symbol-function 'shell-maker--process) (lambda () fake-process))
                  ((symbol-function 'agent-shell--finish-output) #'ignore)
                  ((symbol-function 'agent-shell--handle) #'ignore)
                  (agent-shell-file-completion-enabled nil))
          (should (equal (agent-shell-last-activity-time
                          :shell-buffer
                          (agent-shell--start
                           :config `((:buffer-name . "Test")
                                     (:client-maker . ,(lambda (_buffer)
                                                         '((:command . "cat")))))
                           :session-id "restored"
                           :last-activity-time '(1 2 0 0)
                           :no-focus t
                           :new-session t))
                         '(1 2 0 0))))
      (when (process-live-p fake-process)
        (delete-process fake-process))
      (kill-buffer buffer))))

(provide 'agent-shell-session-restore-tests)
;;; agent-shell-session-restore-tests.el ends here
