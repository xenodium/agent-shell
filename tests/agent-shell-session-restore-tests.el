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
                           (:buffer-name . ,(buffer-name loadable)))))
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

(ert-deftest agent-shell--save-sessions-test ()
  "Test saving writes restorable sessions, and deletes the file without any."
  (let* ((agent-shell--saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (noninteractive nil)
         (restorable (agent-shell-session-restore-tests--make-shell
                      :session-id "restorable" :supports-session-load t
                      :request-count 1))
         (unsupported (agent-shell-session-restore-tests--make-shell
                       :session-id "unsupported" :request-count 1))
         (shells (list restorable unsupported)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () shells)))
          (agent-shell--save-sessions)
          (should (equal (agent-shell--read-saved-sessions)
                         `(((:identifier . test)
                            (:session-id . "restorable")
                            (:cwd . "/tmp/")
                            (:buffer-name . ,(buffer-name restorable))))))
          (setq shells (list unsupported))
          (agent-shell--save-sessions)
          (should-not (file-exists-p agent-shell--saved-sessions-file)))
      (seq-do #'kill-buffer (list restorable unsupported))
      (when (file-exists-p agent-shell--saved-sessions-file)
        (delete-file agent-shell--saved-sessions-file)))))

(ert-deftest agent-shell--save-sessions-batch-test ()
  "Test saving is skipped in batch mode."
  (let ((agent-shell--saved-sessions-file
         (expand-file-name "sessions.eld" (make-temp-file "sessions" t)))
        (noninteractive t)
        (shell (agent-shell-session-restore-tests--make-shell
                :session-id "restorable" :supports-session-load t
                :request-count 1)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list shell))))
          (agent-shell--save-sessions)
          (should-not (file-exists-p agent-shell--saved-sessions-file)))
      (kill-buffer shell))))

(ert-deftest agent-shell-restore-all-sessions-test ()
  "Test restoring starts each restorable session and skips the rest."
  (let* ((agent-shell--saved-sessions-file (make-temp-file "sessions" nil ".eld"))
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
    (with-temp-file agent-shell--saved-sessions-file
      (prin1 `(((:identifier . test)
                (:session-id . "free")
                (:cwd . ,cwd)
                (:buffer-name . "Free @ proj"))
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
        (cl-letf (((symbol-function 'y-or-n-p)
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
          (should (equal prompt "Restore 4 sessions?"))
          (should (equal displayed (last started-buffers)))
          (should (equal (nreverse started)
                         `((:config ,config :session-id "free" :cwd ,cwd
                                    :buffer-name "Free @ proj"
                                    :new-session t :no-focus t)
                           (:config ,config :session-id "taken" :cwd ,cwd
                                    :buffer-name nil
                                    :new-session t :no-focus t))))
          (should (equal (nreverse warnings)
                         '("unknown: no such agent config, skipping restoration"
                           "test: /no/such/dir/ no longer exists, skipping restoration")))
          (should (equal (seq-take (seq-remove (lambda (buffer)
                                                 (get-buffer-window buffer))
                                               (buffer-list))
                                   2)
                         (reverse started-buffers)))
          (should-not (file-exists-p agent-shell--saved-sessions-file)))
      (seq-do #'kill-buffer (append (list taken open resuming) started-buffers))
      (delete-directory cwd)
      (when (file-exists-p agent-shell--saved-sessions-file)
        (delete-file agent-shell--saved-sessions-file)))))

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
  (let* ((agent-shell--saved-sessions-file (make-temp-file "sessions" nil ".eld"))
         (cwd (file-name-as-directory (make-temp-file "cwd" t)))
         (agent-shell-agent-configs (list (agent-shell-make-agent-config
                                           :identifier 'test
                                           :mode-line-name "Test")))
         (agent-shell-prefer-viewport-interaction t)
         (started-buffers nil)
         (viewport-shells nil))
    (with-temp-file agent-shell--saved-sessions-file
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
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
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
      (when (file-exists-p agent-shell--saved-sessions-file)
        (delete-file agent-shell--saved-sessions-file)))))

(ert-deftest agent-shell-restore-all-sessions-declined-test ()
  "Test declining forgets the saved sessions, so they're not offered again."
  (let ((agent-shell--saved-sessions-file (make-temp-file "sessions" nil ".eld")))
    (with-temp-file agent-shell--saved-sessions-file
      (prin1 '(((:identifier . test)
                (:session-id . "kept")
                (:cwd . "/tmp/")
                (:buffer-name . "Kept @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) #'ignore)
                  ((symbol-function 'agent-shell--start)
                   (lambda (&rest _) (error "Should not start"))))
          (agent-shell-restore-all-sessions)
          (should-not (file-exists-p agent-shell--saved-sessions-file)))
      (when (file-exists-p agent-shell--saved-sessions-file)
        (delete-file agent-shell--saved-sessions-file)))))

(ert-deftest agent-shell--offer-saved-sessions-test ()
  "Test saved sessions are offered only with none open and some saved."
  (let ((agent-shell--saved-sessions-file (make-temp-file "sessions" nil ".eld"))
        (shell (generate-new-buffer "shell"))
        (shells nil)
        (offered nil)
        (restores nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () shells))
                  ((symbol-function 'agent-shell-restore-all-sessions)
                   (lambda () (setq offered t shells restores))))
          ;; Nothing saved.
          (should-not (agent-shell--offer-saved-sessions))
          (should-not offered)
          (with-temp-file agent-shell--saved-sessions-file
            (prin1 '(((:identifier . test)
                      (:session-id . "saved")
                      (:cwd . "/tmp/")
                      (:buffer-name . "Saved @ proj")))
                   (current-buffer)))
          ;; A shell is already open.
          (setq shells (list shell))
          (should-not (agent-shell--offer-saved-sessions))
          (should-not offered)
          ;; Declined, or every session skipped.
          (setq shells nil)
          (should-not (agent-shell--offer-saved-sessions))
          (should offered)
          (setq shells nil offered nil restores (list shell))
          (should (equal (agent-shell--offer-saved-sessions) (list shell)))
          (should offered))
      (kill-buffer shell)
      (when (file-exists-p agent-shell--saved-sessions-file)
        (delete-file agent-shell--saved-sessions-file)))))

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
  (let ((agent-shell--saved-sessions-file (make-temp-file "sessions" nil ".eld"))
        (open (agent-shell-session-restore-tests--make-shell
               :session-id "open" :supports-session-load t)))
    (with-temp-file agent-shell--saved-sessions-file
      (prin1 '(((:identifier . test)
                (:session-id . "open")
                (:cwd . "/tmp/")
                (:buffer-name . "Open @ proj")))
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list open))))
          (should (equal (cadr (should-error (agent-shell-restore-all-sessions)
                                             :type 'user-error))
                         "No sessions to restore")))
      (kill-buffer open)
      (delete-file agent-shell--saved-sessions-file))))

(ert-deftest agent-shell-restore-all-sessions-without-sessions-test ()
  "Test restoring without saved sessions."
  (let ((agent-shell--saved-sessions-file
         (expand-file-name "sessions.eld" (make-temp-file "sessions" t))))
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
      (should (string-prefix-p "Test Agent @ "
                               (catch 'started
                                 (agent-shell--start :config config
                                                     :cwd "/tmp/")))))))

(provide 'agent-shell-session-restore-tests)
;;; agent-shell-session-restore-tests.el ends here
