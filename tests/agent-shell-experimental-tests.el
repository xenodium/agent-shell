;;; agent-shell-experimental-tests.el --- Tests for agent-shell-experimental -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for server-initiated `session/push' handling.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'comint)
;; `agent-shell-experimental' only declares what it borrows from these.
(require 'agent-shell)
(require 'agent-shell-experimental)

(defun agent-shell-experimental-tests--push (&optional preceding-output)
  "Return the buffer text after a `session/push' request is handled.

PRECEDING-OUTPUT is inserted first, standing for the turn the push
arrives after.  The shell is faked the way `agent-shell-tests' does it:
a `cat' process the stubbed `shell-maker--process' hands back, so
`shell-maker-insert-end-of-prompt-marker' has a process mark to advance.

A prompt is printed last, and `agent-shell-persistent-prompt-enabled' is bound
on: this covers the shell keeping a prompt at the buffer end, so it says
so rather than inheriting whichever way the default currently points."
  (let* ((agent-shell-persistent-prompt-enabled t)
         (buffer (generate-new-buffer " *agent-shell-push-test*"))
         (fake-process (start-process "fake-agent" buffer "cat")))
    (set-process-query-on-exit-flag fake-process nil)
    (unwind-protect
        (with-current-buffer buffer
          (comint-mode)
          (setq-local comint-prompt-regexp "^Claude> ")
          (when preceding-output
            (insert preceding-output))
          (shell-maker--output-filter fake-process "Claude> ")
          (let ((agent-shell-show-busy-indicator nil)
                (state (list (cons :buffer (current-buffer))
                             (cons :client nil)
                             (cons :heartbeat nil)
                             (cons :active-requests nil)
                             (cons :last-activity-time nil)
                             (cons :last-entry-type nil))))
            (cl-letf (((symbol-function 'shell-maker--process) (lambda () fake-process)))
              (agent-shell-experimental--on-session-push-request
               :state state
               :acp-request '((jsonrpc . "2.0") (id . 100) (method . "session/push")))))
          (buffer-string))
      (kill-buffer buffer))))

(ert-deftest agent-shell-experimental-push-inserts-turn-boundary-test ()
  "A `session/push' gives the turn it pushes its own end-of-prompt boundary.

Without one the pushed content runs on from whatever preceded it, and
chat mode, which anchors the agent label on that boundary, renders the
pushed turn under the user's `Me' label (issue 37).

The boundary lands above the prompt waiting for input, which the push
leaves alone: it is where the pushed content renders, and it holds
anything the user has typed and not submitted."
  (should (string-suffix-p "<shell-maker-end-of-prompt>Claude> "
                           (agent-shell-experimental-tests--push
                            "A previous turn's output\n"))))

(ert-deftest agent-shell-experimental-push-boundary-follows-output-test ()
  "The boundary is appended, leaving the preceding turn's output intact."
  (should (string-prefix-p "A previous turn's output\n"
                           (agent-shell-experimental-tests--push
                            "A previous turn's output\n"))))

(ert-deftest agent-shell-experimental-push-records-activity-test ()
  "A `session/push' is activity, even in a restored shell never prompted."
  (with-temp-buffer
    (let ((agent-shell-show-busy-indicator nil)
          (state (list (cons :request-count 0)
                       (cons :active-requests nil)
                       (cons :last-activity-time '(1 2 0 0))
                       (cons :last-entry-type nil))))
      (agent-shell-experimental--on-session-push-request
       :state state
       :acp-request '((jsonrpc . "2.0") (id . 100) (method . "session/push")))
      (should (time-less-p '(1 2 0 0) (map-elt state :last-activity-time))))))

;; Recorded before the request goes out, so it is there however the
;; agent answers, including not at all.
(ert-deftest agent-shell-experimental--send-steering-adds-to-input-history-test ()
  "A steered prompt lands in the input history, without its properties."
  (with-temp-buffer
    (comint-mode)
    (cl-letf (((symbol-function 'agent-shell--send-request) #'ignore)
              ((symbol-function 'agent-shell--prompt-content-blocks)
               (lambda (text) (list `((type . "text") (text . ,text))))))
      (agent-shell-experimental--send-steering
       :state '((:client . test-client)
                (:session . ((:id . "test-session"))))
       :prompt (propertize "just the filenames" 'face 'bold)))
    (should (equal (ring-elements comint-input-ring)
                   '("just the filenames")))
    (should-not (text-properties-at 0 (ring-ref comint-input-ring 0)))))

(provide 'agent-shell-experimental-tests)

;;; agent-shell-experimental-tests.el ends here
