;;; agent-shell-usage.el --- Session usage tracking utilities -*- lexical-binding: t; -*-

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
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Commentary:
;;
;; Provides session usage tracking functionality for agent-shell.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'map)
(require 'seq)
(require 'text-property-search)
(require 'agent-shell-faces)

(defvar agent-shell--state)
(defvar agent-shell-mode)
(declare-function agent-shell--state "agent-shell")

(defcustom agent-shell-show-usage-at-turn-end t
  "Whether to display usage information when agent turn ends.

When non-nil, displays a collapsible section after each agent
response, summarizing context window usage and, for agents that
report it, plan usage.  Expanded, it shows the context, cost and plan
limits (see `agent-shell-usage-format-function')."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-usage-expand-by-default nil
  "Whether the usage section shown at turn end should be expanded by default.

When nil (the default), the usage section is collapsed.
When non-nil, the usage section is expanded.

Only applies when `agent-shell-show-usage-at-turn-end' is non-nil."
  :type 'boolean
  :group 'agent-shell)

(defcustom agent-shell-usage-format-function #'agent-shell-usage-multiline-format
  "Function returning the usage text shown at turn end.

Called with one argument, the usage alist, with keys like
`:input-tokens', `:output-tokens', `:thought-tokens',
`:cached-read-tokens', `:total-tokens', `:context-used',
`:context-size', `:cost-amount' and `:cost-currency'.  `:quota' holds
plan usage meters, for agents that report it: alists with `:name',
`:used-percent', `:resets-at', `:status', `:used', `:limit', `:unit'
and `:description'.  Should return a (possibly propertized) string,
empty when there is nothing to show.

Also used by `agent-shell-show-usage'.

Built-in choices are `agent-shell-usage-multiline-format' and
`agent-shell-usage-one-line-format'."
  :type '(choice (const :tag "Multiline" agent-shell-usage-multiline-format)
                 (const :tag "One line" agent-shell-usage-one-line-format)
                 (function :tag "Custom function"))
  :group 'agent-shell)

(defcustom agent-shell-show-context-usage-indicator 'detailed
  "Whether and how to show the context usage indicator.

When set to t, displays a vertical bar character indicating
fill level.  When set to `detailed', displays a numeric format
like \"➤ 29k/200k (29%%)\".  When nil, no indicator is shown.

Color-coded: green (low), yellow (high), red (critical).
Only appears when the ACP server provides usage information."
  :type '(choice (const :tag "Hidden" nil)
                 (const :tag "Bar" t)
                 (const :tag "Detailed" detailed))
  :group 'agent-shell)

(defcustom agent-shell-show-cost-indicator nil
  "Whether to show the session's cumulative cost in the header.

When non-nil, the header shows the cost reported by the agent, for
example \"$0.42\", after the context usage indicator.  Only appears
once the ACP server reports a cost above zero.

Has no effect when `agent-shell-header-style' is nil or none, since
the cost is not shown in the mode line."
  :type 'boolean
  :group 'agent-shell)

(cl-defun agent-shell--save-usage (&key state acp-usage)
  "Update usage STATE from PromptResponse ACP-USAGE field.
Extracts cumulative token counts from the response."
  (let ((usage-state (map-elt state :usage)))
    (when-let* ((total (map-elt acp-usage 'totalTokens)))
      (map-put! usage-state :total-tokens total))
    (when-let* ((input (map-elt acp-usage 'inputTokens)))
      (map-put! usage-state :input-tokens input))
    (when-let* ((output (map-elt acp-usage 'outputTokens)))
      (map-put! usage-state :output-tokens output))
    (when-let* ((thought (map-elt acp-usage 'thoughtTokens)))
      (map-put! usage-state :thought-tokens thought))
    (when-let* ((cached-read (map-elt acp-usage 'cachedReadTokens)))
      (map-put! usage-state :cached-read-tokens cached-read))
    (when-let* ((cached-write (map-elt acp-usage 'cachedWriteTokens)))
      (map-put! usage-state :cached-write-tokens cached-write))
    (map-put! state :usage usage-state)))

(cl-defun agent-shell--update-usage-from-notification (&key state acp-update)
  "Update usage STATE from session/update ACP-UPDATE.
Extracts context window and cost information from usage_update notification."
  (let ((usage-state (map-elt state :usage)))
    (when-let* ((used (map-elt acp-update 'used)))
      (map-put! usage-state :context-used used))
    (when-let* ((size (map-elt acp-update 'size)))
      (map-put! usage-state :context-size size))
    (when-let* ((cost (map-elt acp-update 'cost)))
      (when-let* ((amount (map-elt cost 'amount)))
        (map-put! usage-state :cost-amount amount))
      (when-let* ((currency (map-elt cost 'currency)))
        (map-put! usage-state :cost-currency currency)))
    (map-put! state :usage usage-state)))

(defun agent-shell--format-number-compact (num)
  "Format NUM compactly with k/m/b suffixes."
  (cond
   ((>= num 1000000000) (format "%.0fb" (/ num 1000000000.0)))
   ((>= num 1000000) (format "%.0fm" (/ num 1000000.0)))
   ((>= num 1000) (format "%.0fk" (/ num 1000.0)))
   (t (format "%d" num))))

(defun agent-shell--usage-has-data-p (usage)
  "Return non-nil if USAGE contains meaningful data.
Checks if any token counts or context size are non-zero, or if it has
plan usage (`:quota')."
  (or (> (or (map-elt usage :total-tokens) 0) 0)
      (> (or (map-elt usage :context-size) 0) 0)
      (map-elt usage :quota)))

(defun agent-shell--usage-with-quota (state)
  "Return STATE's :usage with its :quota added under `:quota'.

That is the alist `agent-shell-usage-format-function' receives.

For example, ((:context-used . 6000) (:context-size . 1000000)) with
a quota of METERS returns
\((:quota . METERS) (:context-used . 6000) (:context-size . 1000000))."
  (cons (cons :quota (map-elt state :quota))
        (map-elt state :usage)))

(defun agent-shell-show-usage ()
  "Display current session usage information in the minibuffer.
This is a stub UI function for testing usage tracking before implementing
a more polished presentation method."
  (declare (modes agent-shell-mode))
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in an agent-shell buffer"))
  (unless (agent-shell--usage-has-data-p (agent-shell--usage-with-quota agent-shell--state))
    (error "Usage not available"))
  (message "\n%s\n" (funcall agent-shell-usage-format-function
                              (agent-shell--usage-with-quota agent-shell--state))))

(defun agent-shell-usage-multiline-format (usage)
  "Return USAGE as a table of percentages, then money.

Rows without data are left out (see `agent-shell--usage-groups').

For example:

  Context       27.4% ██░░░░░░
  5-hour limit     2% ░░░░░░░░   Wed 02:20
  Weekly limit    16% █░░░░░░░   Wed 10:00

  Cost          $8.90

  Extra usage   Disabled by your organization"
  (agent-shell--format-usage usage t))

(defun agent-shell-usage-one-line-format (usage)
  "Return USAGE formatted as a single line.

Plan usage shows its most used limit only.

For example:

  Context: 0.6% (6k/1m) Cost: $0.01 Weekly limit: 15%"
  (agent-shell--format-usage usage))

(defun agent-shell--usage-context-percent (usage)
  "Return how much of USAGE's context window is used, or nil without a size.

For example, 6000 used of 1000000 returns 0.6."
  (when-let* ((size (map-elt usage :context-size))
              ((> size 0)))
    (* 100.0 (/ (float (or (map-elt usage :context-used) 0)) size))))

(defun agent-shell--format-usage-context (usage)
  "Return USAGE's context, percentage first, or nil without a size.

For example, 6000 used of 1000000 returns \"0.6% (6k/1m)\"."
  (when-let* ((percent (agent-shell--usage-context-percent usage)))
    (format "%.1f%% (%s/%s)"
            percent
            (agent-shell--format-number-compact (or (map-elt usage :context-used) 0))
            (agent-shell--format-number-compact (map-elt usage :context-size)))))

(defun agent-shell--format-usage (usage &optional multiline)
  "Return USAGE's context, cost and plan usage as a display string.

USAGE is the alist `agent-shell-usage-format-function' receives.  Rows
without data are left out, so this returns \"\" when there are none.

When MULTILINE is non-nil, returns a table (see
`agent-shell--format-usage-table').  Otherwise returns one line, showing
only the most used plan limit.

For example, multiline:

  Context       27.4% ██░░░░░░
  5-hour limit     2% ░░░░░░░░   Wed 02:20
  Weekly limit    16% █░░░░░░░   Wed 10:00

  Cost          $8.90

and one line:

  Context: 27.4% (274k/1m) Cost: $8.90 Weekly limit: 16%"
  (if multiline
      (agent-shell--format-usage-table (agent-shell--usage-groups usage))
    (mapconcat (lambda (row)
                 (concat (propertize (concat (car row) ":")
                                     'face 'agent-shell-secondary
                                     'font-lock-face 'agent-shell-secondary)
                         " "
                         (cdr row)))
               (append (seq-filter #'cdr
                                   (list (cons "Context" (agent-shell--format-usage-context usage))
                                         (cons "Cost" (when (> (or (map-elt usage :cost-amount) 0) 0)
                                                        (agent-shell--format-cost usage)))))
                       (when-let* ((meter (agent-shell--quota-top-meter (map-elt usage :quota))))
                         (list (cons (map-elt meter :name)
                                     (format "%d%%" (round (map-elt meter :used-percent)))))))
               " ")))

(defun agent-shell--usage-headline (usage)
  "Return USAGE's context and most used plan limit as labeled bars, or nil.

Each part shows only with data.  Labels are in
`agent-shell-section-heading', and values as
`agent-shell--format-usage-percent' faces them: context flagged from
60% used (see `agent-shell--context-usage-face'), and the plan limit
by its status (see `agent-shell--quota-headline').

For example:

  \"Context: 27.4% ██░░░░░░ Weekly limit: 16% █░░░░░░░\""
  (when-let* ((parts (delq nil
                           (list (when-let* ((percent (agent-shell--usage-context-percent usage)))
                                   (concat (propertize "Context:"
                                                       'face 'agent-shell-section-heading
                                                       'font-lock-face 'agent-shell-section-heading)
                                           " "
                                           (agent-shell--format-usage-percent
                                            percent
                                            (format "%.1f%%" percent)
                                            (agent-shell--usage-context-face percent))))
                                 (agent-shell--quota-headline (map-elt usage :quota))))))
    (string-join parts " ")))

(defun agent-shell--usage-needs-body-p (usage)
  "Return non-nil if the usage fragment needs a body to show all of USAGE.

`agent-shell--usage-headline' shows the context and the most used plan
limit.  The table from `agent-shell-usage-multiline-format' only adds
to that when USAGE has a cost, another limit or a reset time.  Custom
`agent-shell-usage-format-function' output always needs a body.

For example, context alone returns nil, and context with a cost or
with a limit that resets returns non-nil."
  (or (not (eq agent-shell-usage-format-function
               #'agent-shell-usage-multiline-format))
      (> (or (map-elt usage :cost-amount) 0) 0)
      (seq-some (lambda (meter)
                  (or (not (eq meter (agent-shell--quota-top-meter (map-elt usage :quota))))
                      (map-elt meter :resets-at)))
                (seq-filter (lambda (meter)
                              (or (map-elt meter :used-percent)
                                  (map-elt meter :limit)
                                  (map-elt meter :description)))
                            (map-elt usage :quota)))))

(defun agent-shell--usage-context-face (percent)
  "Return the face for PERCENT of the context used, or nil while it is low.

For example, 10 returns nil and 70 returns `agent-shell-warning' (see
`agent-shell--context-usage-face')."
  (unless (eq (agent-shell--context-usage-face percent) 'agent-shell-success)
    (agent-shell--context-usage-face percent)))

(defun agent-shell--format-cost (usage)
  "Format USAGE's cost as currency followed by amount.

Dollars are the common case, so USD (or no currency at all) renders
as \"$\".  Any other ISO 4217 code is kept as reported.

Amounts round up to the next cent, so a session that spent a
fraction of a cent never reads as free.

For example, :cost-amount 0.4237 with :cost-currency \"USD\" gives
\"$0.43\", with \"CHF\" gives \"CHF 0.43\", :cost-amount 0.000597
gives \"$0.01\", and no cost gives \"$0.00\"."
  (concat (if (member (map-elt usage :cost-currency) '(nil "USD"))
              "$"
            (concat (map-elt usage :cost-currency) " "))
          ;; Back off by a tolerance before rounding up, since an exact
          ;; cent does not survive the scaling: (* 0.07 100) is
          ;; 7.00000000000000089, which would otherwise reach 8 cents.
          (format "%.2f" (/ (ceiling (- (* (or (map-elt usage :cost-amount) 0) 100)
                                        1e-9))
                            100.0))))

(defun agent-shell--cost-indicator ()
  "Return the session's cumulative cost for the header, or nil.

Shown only when `agent-shell-show-cost-indicator' is non-nil and the
ACP server has reported a cost above zero, so agents that never
report cost leave the header unchanged.

For example, a session at 0.4237 USD gives \"$0.42\"."
  (when-let* ((agent-shell-show-cost-indicator)
              (usage (map-elt (agent-shell--state) :usage))
              ((> (or (map-elt usage :cost-amount) 0) 0)))
    (propertize (agent-shell--format-cost usage)
                'face 'agent-shell-secondary
                'help-echo (agent-shell--format-usage usage))))

(defun agent-shell--context-usage-face (percentage)
  "Return the face for context usage at PERCENTAGE.
Green for normal, yellow for warning, red for critical."
  (cond
   ((>= percentage 85) 'agent-shell-error)
   ((>= percentage 60) 'agent-shell-warning)
   (t 'agent-shell-success)))

(defun agent-shell--context-usage-indicator-bar (usage context-used context-size)
  "Return a bar indicator for context USAGE.
CONTEXT-USED and CONTEXT-SIZE are token counts."
  (let* ((percentage (/ (* 100.0 context-used) context-size))
         (indicator (cond
                     ((>= percentage 100) "█")
                     ((>= percentage 87.5) "▇")
                     ((>= percentage 75) "▆")
                     ((>= percentage 62.5) "▅")
                     ((>= percentage 50) "▄")
                     ((>= percentage 37.5) "▃")
                     ((>= percentage 25) "▂")
                     ((> percentage 0) "▁")
                     (t nil))))
    (when indicator
      (propertize indicator
                  'face (agent-shell--context-usage-face percentage)
                  'help-echo (agent-shell--format-usage usage)))))

(defun agent-shell--context-usage-indicator-detailed (usage context-used context-size)
  "Return a detailed indicator for context USAGE.
CONTEXT-USED and CONTEXT-SIZE are token counts.
Format: \"29k/200k (29%)\"."
  (let ((percentage (/ (* 100.0 context-used) context-size)))
    (propertize (format "%s/%s (%.0f%%%%)"
                        (agent-shell--format-number-compact context-used)
                        (agent-shell--format-number-compact context-size)
                        percentage)
                'face (agent-shell--context-usage-face percentage)
                'help-echo (agent-shell--format-usage usage))))

(defun agent-shell--context-usage-indicator ()
  "Return a string indicating context usage percentage.
Dispatches to bar or detailed indicator based on
`agent-shell-show-context-usage-indicator'.
Only returns an indicator if enabled and usage data is available."
  (when-let* ((agent-shell-show-context-usage-indicator)
              ((agent-shell--usage-has-data-p (map-elt (agent-shell--state) :usage)))
              (usage (map-elt (agent-shell--state) :usage))
              (context-used (map-elt usage :context-used))
              (context-size (map-elt usage :context-size))
              ((> context-size 0)))
    (pcase agent-shell-show-context-usage-indicator
      ('detailed
       (agent-shell--context-usage-indicator-detailed usage context-used context-size))
      (_
       (agent-shell--context-usage-indicator-bar usage context-used context-size)))))

(defun agent-shell--make-quota (acp-quota)
  "Return ACP-QUOTA's meters as a list of alists, one per plan usage row.

ACP-QUOTA is the params of a `quota/status_update' notification (an
unstable ACP method).  A meter in the \"plan\" pool keeps its own
label as :name.  Other pools name their only meter after themselves.
A pool without meters only keeps a row when it has a description (for
example, why it is unavailable).  :resets-at is a Lisp timestamp.

For example:

  ((pools . [((poolId . \"plan\")
              (label . \"Plan usage\")
              (meters . [((meterId . \"seven_day\")
                          (label . \"Weekly limit\")
                          (usedPercent . 82)
                          (status . \"warning\"))]))
             ((poolId . \"extra_usage\")
              (label . \"Extra usage\")
              (description . \"Disabled by your organization\")
              (meters . []))]))

returns

  (((:name . \"Weekly limit\") (:used-percent . 82) (:resets-at)
    (:status . \"warning\") (:used) (:limit) (:unit) (:description))
   ((:name . \"Extra usage\") (:used-percent) (:resets-at) (:status)
    (:used) (:limit) (:unit)
    (:description . \"Disabled by your organization\")))"
  (seq-mapcat
   (lambda (pool)
     (if (seq-empty-p (map-elt pool 'meters))
         (when (map-elt pool 'description)
           (list (list (cons :name (or (map-elt pool 'label) (map-elt pool 'poolId)))
                       (cons :used-percent nil)
                       (cons :resets-at nil)
                       (cons :status nil)
                       (cons :used nil)
                       (cons :limit nil)
                       (cons :unit nil)
                       (cons :description (map-elt pool 'description)))))
       (seq-map
        (lambda (meter)
          (list (cons :name (cond ((equal (map-elt pool 'poolId) "plan")
                                   (or (map-elt meter 'label) (map-elt meter 'meterId)))
                                  ((= (length (map-elt pool 'meters)) 1)
                                   (or (map-elt pool 'label) (map-elt pool 'poolId)))
                                  (t
                                   (format "%s, %s"
                                           (or (map-elt pool 'label) (map-elt pool 'poolId))
                                           (or (map-elt meter 'label) (map-elt meter 'meterId))))))
                (cons :used-percent (map-elt meter 'usedPercent))
                (cons :resets-at (when-let* ((resets-at (map-elt meter 'resetsAt)))
                                   (ignore-errors (date-to-time resets-at))))
                (cons :status (map-elt meter 'status))
                (cons :used (map-elt meter 'used))
                (cons :limit (map-elt meter 'limit))
                (cons :unit (map-elt meter 'unit))
                (cons :description nil)))
        (map-elt pool 'meters))))
   (map-elt acp-quota 'pools)))

(defun agent-shell--quota-status-face (status)
  "Return the face for a quota meter STATUS, or nil when all is well.

For example, \"warning\" returns `agent-shell-warning', \"exceeded\"
returns `agent-shell-error', and \"ok\" or nil return nil."
  (pcase status
    ((or 'nil "ok") nil)
    ("warning" 'agent-shell-warning)
    (_ 'agent-shell-error)))

(defun agent-shell--usage-bar (percent)
  "Return PERCENT as an 8 cell bar.

Rounds to the nearest cell, but only fills the last one at 100, so a
full bar always means the limit was reached.

For example, 82 returns \"███████░\", and so does 99."
  (let ((filled (max 0 (min (round (* percent 0.08))
                            (if (>= percent 100) 8 7)))))
    (concat (make-string filled ?█)
            (make-string (- 8 filled) ?░))))

(defun agent-shell--quota-top-meter (quota)
  "Return QUOTA's most used limit, or nil when none has a percentage.

Spend meters (with a :limit) are left out.

For example, with the 5-hour limit 55% used and the weekly limit 82%,
returns the weekly limit's meter."
  (seq-first
   (seq-sort-by (lambda (meter)
                  (map-elt meter :used-percent))
                #'>
                (seq-filter (lambda (meter)
                              (and (map-elt meter :used-percent)
                                   (not (map-elt meter :limit))))
                            quota))))

(defun agent-shell--quota-headline (quota)
  "Return QUOTA's most used limit as its name, percentage and bar, or nil.

The name is in `agent-shell-section-heading', and the percentage and
bar as `agent-shell--format-usage-percent' faces them, flagged by the
meter's status (see `agent-shell--quota-top-meter' for which meter).

For example, with the weekly limit 82% used and in warning, returns
\"Weekly limit: 82% ███████░\" with \"82% ███████░\" in
`agent-shell-warning'."
  (when-let* ((meter (agent-shell--quota-top-meter quota)))
    (concat (propertize (concat (map-elt meter :name) ":")
                        'face 'agent-shell-section-heading
                        'font-lock-face 'agent-shell-section-heading)
            " "
            (agent-shell--format-usage-percent
             (map-elt meter :used-percent)
             (format "%d%%" (round (map-elt meter :used-percent)))
             (agent-shell--quota-status-face (map-elt meter :status))))))

(defun agent-shell--format-usage-percent (percent text face)
  "Return TEXT, PERCENT formatted, followed by PERCENT's bar.

TEXT is in FACE, or `default'.  The bar is in FACE, or
`agent-shell-secondary', so the number stands out over its bar unless
FACE flags the whole cell.

For example, 16 with \"16%\" and no FACE returns \"16% █░░░░░░░\", with
\"16%\" in `default' and the bar in `agent-shell-secondary'."
  (concat (propertize text
                      'face (or face 'default)
                      'font-lock-face (or face 'default))
          " "
          (propertize (agent-shell--usage-bar percent)
                      'face (or face 'agent-shell-secondary)
                      'font-lock-face (or face 'agent-shell-secondary))))

(defun agent-shell--format-quota-used (meter)
  "Return METER's used percentage and bar, or nil without a percentage.

Flagged with ⚠ in the status face unless the status is ok, with the
status as `help-echo' (see `agent-shell--format-usage-percent').

For example, 82 in warning returns \"⚠ 82% ███████░\" in
`agent-shell-warning', and 2 that is ok returns \"2% ░░░░░░░░\"."
  (when-let* ((percent (map-elt meter :used-percent)))
    (if-let* ((face (agent-shell--quota-status-face (map-elt meter :status))))
        (propertize (agent-shell--format-usage-percent
                     percent (format "⚠ %d%%" (round percent)) face)
                    'help-echo (map-elt meter :status))
      (agent-shell--format-usage-percent
       percent (format "%d%%" (round percent)) nil))))

(defun agent-shell--format-quota-reset (time &optional now)
  "Return TIME, when a quota meter resets, as briefly as it reads clearly.

Today shows the time only, the next few days add the weekday, and
anything later the date.  NOW defaults to the current time.

For example, with NOW on Monday Dec 14:

  Dec 14 15:00 returns \"15:00\"
  Dec 16 20:00 returns \"Wed 20:00\"
  Dec 31 16:00 returns \"Dec 31 16:00\""
  (let ((now (or now (current-time))))
    (format-time-string
     (cond ((equal (format-time-string "%F" time)
                   (format-time-string "%F" now))
            "%H:%M")
           ((time-less-p time (time-add now (* 6 24 60 60)))
            "%a %H:%M")
           (t
            "%b %-d %H:%M"))
     time)))

(defun agent-shell--format-quota-countdown (time &optional now)
  "Return how long until TIME, when a quota meter resets, or since it did.

Minutes are the smallest unit, so within a minute of TIME returns
\"now\".  Ahead of TIME shows up to two units, and past it one.  NOW
defaults to the current time.

For example, with NOW at 12:00:

  12:45 returns \"in 45m\"
  14:15 returns \"in 2h 15m\"
  3 days and 4 hours later returns \"in 3d 4h\"
  09:00 returns \"3h ago\""
  (let* ((seconds (round (float-time (time-subtract time (or now (current-time))))))
         (minutes (/ (abs seconds) 60))
         (hours (/ minutes 60))
         (days (/ hours 24)))
    (cond ((zerop minutes)
           "now")
          ((< seconds 0)
           (cond ((< hours 1) (format "%dm ago" minutes))
                 ((< days 1) (format "%dh ago" hours))
                 (t (format "%dd ago" days))))
          ((< hours 1)
           (format "in %dm" minutes))
          ((< days 1)
           (if (zerop (% minutes 60))
               (format "in %dh" hours)
             (format "in %dh %dm" hours (% minutes 60))))
          ((zerop (% hours 24))
           (format "in %dd" days))
          (t
           (format "in %dd %dh" days (% hours 24))))))

(defun agent-shell--format-quota-spend (meter)
  "Return METER's spend against its limit, or nil without one.

Dollars render as \"$\", any other unit follows the amounts.

For example, 118.73 of 200 USD returns \"$118.73 of $200\", and 30 of
50 EUR returns \"30 of 50 EUR\"."
  (when-let* ((used (map-elt meter :used))
              (limit (map-elt meter :limit)))
    (pcase (map-elt meter :unit)
      ("USD" (format "$%s of $%s" used limit))
      ('nil (format "%s of %s" used limit))
      (unit (format "%s of %s %s" used limit unit)))))

(defun agent-shell--usage-groups (usage &optional now)
  "Return USAGE as groups of rows for `agent-shell--format-usage-table'.

Percentages come first: context, then plan limits.  Money and
unavailable pools follow: cost, then spend and described pools.  Groups
and rows without data are left out, as are meters without a percentage,
spend or description.  NOW is passed to `agent-shell--format-quota-reset'.

For example, with 27.4% of the context used, $8.90 spent and the
weekly limit 16% used, returns:

  ((((:name . \"Context\") (:value . \"27.4% ██░░░░░░\")
     (:detail) (:extra))
    ((:name . \"Weekly limit\") (:value . \"16% █░░░░░░░\")
     (:detail . \"Wed 10:00\") (:extra)))
   (((:name . \"Cost\") (:value) (:detail) (:extra . \"$8.90\"))))"
  (let ((meter-row (lambda (meter)
                     (list (cons :name (map-elt meter :name))
                           (cons :value (agent-shell--format-quota-used meter))
                           (cons :detail (when-let* ((time (map-elt meter :resets-at)))
                                           (propertize (agent-shell--format-quota-reset time now)
                                                       'agent-shell-usage-resets-at time)))
                           (cons :extra (if-let* ((spend (agent-shell--format-quota-spend meter)))
                                            (propertize spend
                                                        'face 'default
                                                        'font-lock-face 'default)
                                          (map-elt meter :description)))))))
    (seq-remove
     #'seq-empty-p
     (list (append
            (when-let* ((percent (agent-shell--usage-context-percent usage)))
              (list (list (cons :name "Context")
                          (cons :value (agent-shell--format-usage-percent
                                        percent
                                        (format "%.1f%%" percent)
                                        (agent-shell--usage-context-face percent)))
                          (cons :detail nil)
                          (cons :extra nil))))
            (seq-map meter-row
                     (seq-filter (lambda (meter)
                                   (and (map-elt meter :used-percent)
                                        (not (map-elt meter :limit))))
                                 (map-elt usage :quota))))
           (append
            (when (> (or (map-elt usage :cost-amount) 0) 0)
              (list (list (cons :name "Cost")
                          (cons :value nil)
                          (cons :detail nil)
                          (cons :extra (propertize (agent-shell--format-cost usage)
                                                   'face 'default
                                                   'font-lock-face 'default)))))
            (seq-map meter-row
                     (seq-filter (lambda (meter)
                                   (or (map-elt meter :limit)
                                       (map-elt meter :description)))
                                 (map-elt usage :quota))))))))

(defun agent-shell--usage-reset-cell (detail width)
  "Return DETAIL padded on the left to WIDTH, as a table cell.

When DETAIL is a reset time, the whole cell carries its
`agent-shell-usage-resets-at', so a countdown can cover the cell.

For example, \"Wed 10:00\" and 12 return \"   Wed 10:00\"."
  (let ((cell (string-pad (or detail "") width nil t)))
    (if-let* ((time (and detail
                         (get-text-property 0 'agent-shell-usage-resets-at detail))))
        (propertize cell 'agent-shell-usage-resets-at time)
      cell)))

(defun agent-shell--format-usage-table (groups)
  "Return GROUPS of rows laid out on one grid, a blank line apart, or \"\".

Rows are alists with :name, :value, :detail and :extra strings (any may
be nil).  Names align left, values and details align right, and :extra
trails the row.  All groups share column widths.  A row with neither
value nor detail shows its :extra right after the name.  Cells without
a face of their own (names and reset times) are in
`agent-shell-secondary', leaving the faces rows set, such as `default'
for amounts and a status face for a limit in warning.

For example:

  Context       27.4% ██░░░░░░
  5-hour limit     2% ░░░░░░░░   Wed 02:20
  Weekly limit  ⚠ 82% ███████░   Wed 10:00

  Cost          $8.90
  Extra usage   Disabled by your organization"
  (let* ((rows (seq-mapcat #'identity groups))
         (name-width (seq-max (cons 0 (seq-map (lambda (row)
                                                 (length (map-elt row :name)))
                                               rows))))
         (value-width (seq-max (cons 0 (seq-map (lambda (row)
                                                  (length (or (map-elt row :value) "")))
                                                rows))))
         ;; Room for `agent-shell--usage-countdown-refresh' to show
         ;; the time left in place of the reset time.
         (detail-width (seq-max (cons 0 (seq-map (lambda (row)
                                                   (if-let* ((detail (map-elt row :detail)))
                                                       (max (length detail)
                                                            (length "in 23h 59m"))
                                                     0))
                                                 rows))))
         (dim (lambda (text)
                (if (text-property-not-all 0 (length text) 'face nil text)
                    text
                  (propertize text
                              'face 'agent-shell-secondary
                              'font-lock-face 'agent-shell-secondary)))))
    (mapconcat
     (lambda (group)
       (mapconcat
        (lambda (row)
          (string-trim-right
           (if (or (map-elt row :value) (map-elt row :detail))
               (concat (funcall dim (string-pad (map-elt row :name) name-width))
                       "  "
                       (funcall dim (string-pad (or (map-elt row :value) "") value-width nil t))
                       "   "
                       (funcall dim (agent-shell--usage-reset-cell (map-elt row :detail) detail-width))
                       (when (map-elt row :extra)
                         (concat "   " (funcall dim (map-elt row :extra)))))
             (concat (funcall dim (string-pad (map-elt row :name) name-width))
                     "  "
                     (funcall dim (or (map-elt row :extra) ""))))))
        group
        "\n"))
     groups
     "\n\n")))

(defvar agent-shell--usage-countdown-timer nil
  "Timer refreshing usage countdowns every minute.

See `agent-shell--usage-countdown-on-timer'.")

(defun agent-shell--usage-countdown-refresh (&optional buffer)
  "Show the time left to each reset in BUFFER's latest usage fragment.

BUFFER defaults to the current buffer.  Overlays cover each reset time
cell (see `agent-shell--usage-reset-cell') with
`agent-shell--format-quota-countdown', leaving the text underneath as
is.  Older fragments keep their reset times.

For example, \"Wed 10:00\" shows as \"in 2h 15m\"."
  (with-current-buffer (or buffer (current-buffer))
    (remove-overlays (point-min) (point-max) 'agent-shell-usage-countdown t)
    (when-let* ((request-count (map-elt agent-shell--state :usage-fragment-request-count)))
      (save-excursion
        (goto-char (point-max))
        (let ((match nil))
          (while (and (setq match (text-property-search-backward 'agent-shell-usage-resets-at))
                      (equal (map-elt (get-text-property (prop-match-beginning match)
                                                         'agent-shell-ui-state)
                                      :qualified-id)
                             (format "%s-%s-usage" request-count request-count)))
            (let ((overlay (make-overlay (prop-match-beginning match)
                                         (prop-match-end match))))
              (overlay-put overlay 'agent-shell-usage-countdown t)
              (overlay-put overlay 'display
                           (string-pad (agent-shell--format-quota-countdown
                                        (prop-match-value match))
                                       (- (prop-match-end match)
                                          (prop-match-beginning match))
                                       nil t)))))))
    (unless (timerp agent-shell--usage-countdown-timer)
      (setq agent-shell--usage-countdown-timer
            (run-with-timer 60 60 #'agent-shell--usage-countdown-on-timer)))))

(defun agent-shell--usage-countdown-on-display (window)
  "Refresh the usage countdowns of the buffer WINDOW starts showing."
  (agent-shell--usage-countdown-refresh (window-buffer window)))

(defun agent-shell--usage-countdown-on-timer ()
  "Refresh usage countdowns in shells on display.

Shells out of sight catch up when shown again (see
`agent-shell--usage-countdown-on-display').  Stops once no shell is
left."
  (if-let* ((shells (seq-filter (lambda (buffer)
                                  (with-current-buffer buffer
                                    (derived-mode-p 'agent-shell-mode)))
                                (buffer-list))))
      (dolist (shell shells)
        (when (get-buffer-window shell 'visible)
          (agent-shell--usage-countdown-refresh shell)))
    (cancel-timer agent-shell--usage-countdown-timer)
    (setq agent-shell--usage-countdown-timer nil)))

(provide 'agent-shell-usage)
;;; agent-shell-usage.el ends here
