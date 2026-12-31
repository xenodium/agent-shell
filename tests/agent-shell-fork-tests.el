;;; agent-shell-fork-tests.el --- Tests for agent-shell-fork -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for forking a session at the interaction at point.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-fork)

(cl-defun agent-shell-fork-tests--notify (&key state acp-updates)
  "Feed ACP-UPDATES to STATE as `session/update' notifications.

Buffers them as `session/load' does, so nothing is rendered."
  (map-put! state :pending-restore (agent-shell--make-pending-restore))
  (dolist (acp-update acp-updates)
    (agent-shell--on-notification
     :state state
     :acp-notification `((method . "session/update")
                         (params . ((update . ,acp-update)))))))

(cl-defun agent-shell-fork-tests--make-cursor-update (&key id type anchor-id position)
  "Make a fork `cursor_update' ID at POSITION of the TYPE with ANCHOR-ID."
  `((sessionUpdate . "cursor_update")
    (cursorId . ,id)
    (capabilities . ((fork)))
    (anchor . ((type . ,type)
               (,(if (equal type "tool_call") 'toolCallId 'messageId) . ,anchor-id)
               (position . ,position)))))

(ert-deftest agent-shell-fork--live-cursors-test ()
  "Test saving the cursors Claude announces during live turns."
  (let ((state (agent-shell--make-state)))
    (agent-shell-fork-tests--notify
     :state state
     :acp-updates
     (list '((sessionUpdate . "agent_message_chunk") (messageId . "m1"))
           (agent-shell-fork-tests--make-cursor-update
            :id "after:e1" :type "agent_message" :anchor-id "m1" :position "after")
           (agent-shell-fork-tests--make-cursor-update
            :id "before:u2" :type "agent_message" :anchor-id "m1" :position "after")
           '((sessionUpdate . "tool_call") (toolCallId . "t1"))
           (agent-shell-fork-tests--make-cursor-update
            :id "after:e2" :type "tool_call" :anchor-id "t1" :position "after")))
    (should (equal (map-elt state :session-cursors)
                   '(((:id . "after:e1") (:follows . "m1-agent_message_chunk"))
                     ((:id . "before:u2") (:follows . "m1-agent_message_chunk"))
                     ((:id . "after:e2") (:follows . "t1")))))))

(ert-deftest agent-shell-fork--replayed-cursors-test ()
  "Test saving cursors anchored before replayed user messages.

They follow whatever came before that message, not the reply after it."
  (let ((state (agent-shell--make-state)))
    (agent-shell-fork-tests--notify
     :state state
     :acp-updates
     (list '((sessionUpdate . "user_message_chunk") (messageId . "u1"))
           ;; Nothing comes before the first message.
           (agent-shell-fork-tests--make-cursor-update
            :id "before:u1" :type "user_message" :anchor-id "u1" :position "before")
           '((sessionUpdate . "agent_message_chunk") (messageId . "m1"))
           '((sessionUpdate . "user_message_chunk") (messageId . "u2"))
           '((sessionUpdate . "tool_call") (toolCallId . "t2"))
           ;; Late, once the reply is already streaming.
           (agent-shell-fork-tests--make-cursor-update
            :id "before:u2" :type "user_message" :anchor-id "u2" :position "before")
           '((sessionUpdate . "user_message_chunk") (messageId . "u3"))
           (agent-shell-fork-tests--make-cursor-update
            :id "before:u3" :type "user_message" :anchor-id "u3" :position "before")))
    (should (equal (map-elt state :session-cursors)
                   '(((:id . "before:u2") (:follows . "m1-agent_message_chunk"))
                     ((:id . "before:u3") (:follows . "t2")))))))

(ert-deftest agent-shell-fork--ignored-cursors-test ()
  "Test ignoring cursors that can't be forked at or located."
  (let ((state (agent-shell--make-state)))
    (agent-shell-fork-tests--notify
     :state state
     :acp-updates
     (list '((sessionUpdate . "cursor_update")
             (cursorId . "no-fork")
             (capabilities . ((rewind)))
             (anchor . ((type . "agent_message") (messageId . "m1") (position . "after"))))
           (agent-shell-fork-tests--make-cursor-update
            :id "thought" :type "agent_thought" :anchor-id "m1" :position "after")
           (agent-shell-fork-tests--make-cursor-update
            :id "unknown" :type "user_message" :anchor-id "u9" :position "before")))
    (should-not (map-elt state :session-cursors))))

(ert-deftest agent-shell-fork--cursor-id-test ()
  "Test picking the cursor that ends an interaction."
  (let ((cursors '(((:id . "steered") (:follows . "t1"))
                   ((:id . "after:e1") (:follows . "m1-agent_message_chunk"))
                   ((:id . "before:u2") (:follows . "m1-agent_message_chunk"))
                   ((:id . "after:e3") (:follows . "m3-agent_message_chunk")))))
    (should (equal (agent-shell-fork--cursor-id
                    :cursors cursors
                    :qualified-ids '("1-m1-agent_message_chunk" "1-t1"))
                   "after:e1"))
    (should (equal (agent-shell-fork--cursor-id
                    :cursors cursors :qualified-ids '("3-m3-agent_message_chunk"))
                   "after:e3"))
    (should-not (agent-shell-fork--cursor-id
                 :cursors cursors :qualified-ids '("2-m2-agent_message_chunk")))
    (should-not (agent-shell-fork--cursor-id
                 :cursors cursors :qualified-ids nil))))

(ert-deftest agent-shell-fork--prompt-summary-test ()
  "Test summarizing a prompt for the confirmation."
  (should (equal (agent-shell-fork--prompt-summary "\n  Add a test\nfor forking") "Add a test"))
  (should (equal (agent-shell-fork--prompt-summary (make-string 80 ?x))
                 (concat (make-string 49 ?x) "…"))))

(ert-deftest agent-shell-fork--confirm-cursor-id-test ()
  "Test forking at an earlier interaction is confirmed first."
  (with-temp-buffer
    (setq-local comint-last-prompt nil)
    (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
    (let ((turn-ends nil)
          (question nil)
          (answer t))
      (insert "Welcome\n")
      (push (point) turn-ends)
      (dolist (id '("m1" "m2" "m3"))
        (insert "prompt " id "\n"
                (propertize "reply" 'agent-shell-ui-state
                            (list (cons :qualified-id
                                        (format "1-%s-agent_message_chunk" id))))
                "\n")
        (push (point) turn-ends))
      (setq turn-ends (nreverse turn-ends))
      (cl-letf (((symbol-function 'shell-maker-narrow-to-prompt)
                 (lambda ()
                   (let ((end (seq-find (lambda (end) (< (point) end)) turn-ends (point-max))))
                     (narrow-to-region (or (seq-find (lambda (start) (< start end))
                                                     (reverse turn-ends))
                                           (point-min))
                                       end))))
                ((symbol-function 'shell-maker--command-and-response-at-point)
                 (lambda (&rest _)
                   (goto-char (point-min))
                   (when (looking-at "prompt .*")
                     (cons (match-string 0) "reply"))))
                ((symbol-function 'y-or-n-p)
                 (lambda (prompt)
                   (setq question prompt)
                   answer)))
        ;; Without cursors, fork the whole session from anywhere.
        (goto-char (seq-elt turn-ends 0))
        (should-not (agent-shell-fork--confirm-cursor-id))
        (should-not question)
        (map-put! agent-shell--state :session-cursors
                  '(((:id . "after:e1") (:follows . "m1-agent_message_chunk"))))
        (should (equal (agent-shell-fork--confirm-cursor-id) "after:e1"))
        (should (equal question "Fork at \"prompt m1\"? "))
        (should (= (point) (seq-elt turn-ends 0)))
        (setq answer nil)
        (should-error (agent-shell-fork--confirm-cursor-id) :type 'user-error)
        (setq question nil)
        ;; No cursor for the second interaction.
        (goto-char (seq-elt turn-ends 1))
        (should-error (agent-shell-fork--confirm-cursor-id) :type 'user-error)
        ;; The latest interaction, and the text before the first.
        (dolist (position (list (seq-elt turn-ends 2) (point-min)))
          (goto-char position)
          (should-not (agent-shell-fork--confirm-cursor-id)))
        (should-not question)))))

(ert-deftest agent-shell-fork--read-cursor-id-test ()
  "Test picking an earlier interaction to fork at."
  (let* ((reply (lambda (id)
                  (concat "Sure. "
                          (propertize "reply" 'agent-shell-ui-state
                                      (list (cons :qualified-id
                                                  (format "1-%s-agent_message_chunk" id)))))))
         (history (list (cons "Add a test\nfor forking" (funcall reply "m1"))
                        (cons "yes" (funcall reply "m2"))
                        (cons "no cursor" nil)
                        (cons "yes" (funcall reply "m4"))
                        (cons "latest" (funcall reply "m5"))))
         (agent-shell--state
          (list (cons :session-cursors
                      (seq-map (lambda (id)
                                 (list (cons :id (concat "after:" id))
                                       (cons :follows (concat id "-agent_message_chunk"))))
                               '("m1" "m2" "m4" "m5")))))
         (offered nil)
         (selection "-3: yes"))
    (cl-letf (((symbol-function 'shell-maker-history)
               (lambda () history))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest args)
                 (setq offered (all-completions "" collection))
                 (or selection (seq-elt args 4)))))
      (should (equal (agent-shell-fork--read-cursor-id) "after:m2"))
      (should (equal offered '("-1: yes" "-3: yes" "-4: Add a test")))
      ;; Newest by default.
      (setq selection nil)
      (should (equal (agent-shell-fork--read-cursor-id) "after:m4"))
      ;; Only the latest, or nothing at all.
      (setq history (last history))
      (should-error (agent-shell-fork--read-cursor-id) :type 'user-error)
      (setq history nil)
      (should-error (agent-shell-fork--read-cursor-id) :type 'user-error))))

(ert-deftest agent-shell-fork--make-colon-aligner-test ()
  "Test colons align through display-only padding."
  (should (equal (funcall (agent-shell-fork--make-colon-aligner
                           '("-1: yes" "-10: fix: build"))
                          '("-1: yes" "-10: fix: build"))
                 '(("-1: yes" " " "")
                   ("-10: fix: build" "" "")))))

(ert-deftest agent-shell-fork-request-test ()
  "Test the chosen cursor reaches the new shell's `session/fork' request.

Without one, the whole session is forked."
  (dolist (case '(((:pick . nil) (:cursor-id . "confirmed"))
                  ((:pick . nil) (:cursor-id . nil))
                  ((:pick . t) (:cursor-id . "picked"))))
    (let ((source (generate-new-buffer " *agent-shell-fork-source*"))
          (fork (generate-new-buffer " *agent-shell-fork*"))
          (fake-process (start-process "fake-agent" nil "cat"))
          (request nil))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-fork--confirm-cursor-id)
                     (lambda () (map-elt case :cursor-id)))
                    ((symbol-function 'agent-shell-fork--read-cursor-id)
                     (lambda () "picked"))
                    ((symbol-function 'shell-maker-start-v2)
                     (lambda (&rest _)
                       (with-current-buffer fork
                         (setq major-mode 'agent-shell-mode))
                       fork))
                    ((symbol-function 'shell-maker--process) (lambda () fake-process))
                    ((symbol-function 'agent-shell--finish-output) #'ignore)
                    ((symbol-function 'agent-shell--handle) #'ignore)
                    ((symbol-function 'agent-shell--display-buffer) #'ignore)
                    ((symbol-function 'agent-shell--update-bootstrapping-fragment) #'ignore)
                    ((symbol-function 'agent-shell--send-request)
                     (lambda (&rest args)
                       (setq request (plist-get args :request))))
                    (agent-shell-prefer-viewport-interaction nil)
                    (agent-shell-file-completion-enabled nil))
            (with-current-buffer source
              (setq major-mode 'agent-shell-mode)
              (setq-local agent-shell--state
                          (agent-shell--make-state
                           :buffer source
                           :agent-config (list (cons :buffer-name "test-agent")
                                               (cons :client-maker
                                                     (lambda (_buffer)
                                                       (list (cons :command "cat")))))))
              (map-put! agent-shell--state :supports-session-fork t)
              (map-put! (map-elt agent-shell--state :session) :id "session")
              (agent-shell-fork (map-elt case :pick)))
            (with-current-buffer fork
              (map-put! agent-shell--state :supports-session-fork t)
              (agent-shell--initiate-session :shell-buffer fork
                                             :on-session-init #'ignore))
            (should (equal (map-elt request :method) "session/fork"))
            (should (equal (map-nested-elt request '(:params sessionId)) "session"))
            (should (equal (map-nested-elt request '(:params cursorId))
                           (map-elt case :cursor-id))))
        (when (process-live-p fake-process)
          (delete-process fake-process))
        (kill-buffer source)
        (kill-buffer fork)))))

(ert-deftest agent-shell-fork--declares-cursors-capability-test ()
  "Test `initialize' declares cursor support.

Agents only announce cursors to clients that do."
  (with-temp-buffer
    (setq-local agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
    (let ((request nil))
      (cl-letf (((symbol-function 'agent-shell--update-bootstrapping-fragment) #'ignore)
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args)
                   (setq request (plist-get args :request)))))
        (agent-shell--initiate-handshake :shell-buffer (current-buffer)
                                         :on-initiated #'ignore))
      (should (map-contains-key
               (map-nested-elt request '(:params clientCapabilities session))
               'cursors)))))

(provide 'agent-shell-fork-tests)

;;; agent-shell-fork-tests.el ends here
