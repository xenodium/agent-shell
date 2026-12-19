;;; agent-shell-ui.el --- Interactive shell UI elements -*- lexical-binding: t; -*-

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
;; A library for creating interactive shell UI elements.
;;
;; Note: This package is in very early stages and likely has
;; rough edges.
;;
;; Report issues at https://github.com/xenodium/agent-shell/issues
;;
;; ✨ Please support this work https://github.com/sponsors/xenodium ✨

;;; Code:

(require 'cl-lib)
(require 'agent-shell-work-buffer)
(require 'map)
(require 'cursor-sensor)
(require 'seq)
(require 'subr-x)
(require 'text-property-search)

(defvar agent-shell-ui-post-expand-fragment-at-point-hook nil
  "Hook run after expanding a fragment at point.
When run, the buffer is narrowed to the body region and
`inhibit-read-only' is in effect.")

(defvar agent-shell-ui-debug-enabled nil
  "When non-nil, surface internal UI debugging aids.
For example, fragment qualified-ids appear in the echo area on
hover.  These are implementation details of no use to users, so
they stay hidden by default.")

(defvar agent-shell-ui-fragment-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agent-shell-ui-toggle-fragment)
    (define-key map [mouse-1] #'agent-shell-ui-toggle-fragment)
    (define-key map [remap self-insert-command] #'ignore)
    map)
  "Keymap active on a fragment's fold indicator and labels.

Applied as a `keymap' text property by
`agent-shell-ui-make-foldable-text', so it reaches that chrome and
nothing else.  Scoping the keys to the text is what leaves the rest of
the buffer alone: RET still submits the prompt, typing still inserts,
and the mouse still selects.

Typing on the chrome runs `ignore' rather than erroring, since that
text is read-only.

For example, to fold with TAB as well as RET:

  (with-eval-after-load \\='agent-shell-ui
    (define-key agent-shell-ui-fragment-map
                (kbd \"TAB\") #\\='agent-shell-ui-toggle-fragment))

Rebind with `define-key' rather than `setq': already rendered text
holds on to this keymap object.")

(defun agent-shell-ui--echo-action-hint (verb &optional command keymap)
  "Echo how to run an action described by VERB, without logging it.

The hint echoes again whenever point lands on its chrome, so it stays
out of *Messages*, like `agent-shell--echo', which this file can't use
without requiring `agent-shell'.

Searches KEYMAP for whichever key runs COMMAND, skipping mouse bindings
so the hint names something the user can press.  COMMAND defaults to
`agent-shell-ui-toggle-fragment' and KEYMAP to
`agent-shell-ui-fragment-map', which is the fold chrome; other chrome
bound to its own shared map passes both.

For example, VERB \"toggle\" echoes \"Press RET to toggle\" with the
default bindings, or \"Press TAB to toggle\" once that map binds TAB."
  (when-let* ((keys (seq-remove
                     (lambda (key) (mouse-event-p (aref key 0)))
                     (where-is-internal
                      (or command #'agent-shell-ui-toggle-fragment)
                      (list (or keymap agent-shell-ui-fragment-map))))))
    (let ((message-log-max nil))
      (message "Press %s to %s" (key-description (seq-first keys)) verb))))

(defun agent-shell-ui--fragment-help-echo (qualified-id)
  "Return the `help-echo' value for a fragment tagged QUALIFIED-ID.
Returns QUALIFIED-ID only when `agent-shell-ui-debug-enabled' is set,
otherwise nil so the id stays hidden from users."
  (when agent-shell-ui-debug-enabled
    qualified-id))

(defun agent-shell-ui--fragment-help-echo-properties (qualified-id)
  "Return `help-echo' properties tagging QUALIFIED-ID, or nil to add none.

Applied across a region, a nil `help-echo' does not merely fail to tag
it: `add-text-properties' sets the property to nil, erasing whatever
help the region's own content carried.  A body holds arbitrary rendered
content, which may carry help of its own, so adding no property at all
is what leaves it in place."
  (when-let* ((help (agent-shell-ui--fragment-help-echo qualified-id)))
    (list 'help-echo help)))

(cl-defun agent-shell-ui-make-fragment-model (&key (namespace-id "global") (block-id "1") label-left label-right body group-id group-label (group-expanded t))
  "Create a fragment model alist.
NAMESPACE-ID, BLOCK-ID, LABEL-LEFT, LABEL-RIGHT, and BODY are the keys.

GROUP-ID nests this fragment under a collapsible group header (a sibling
fragment with `block-id' GROUP-ID in the same namespace).  When that
header does not yet exist, GROUP-LABEL materializes it (auto-create) with
GROUP-EXPANDED as its initial fold state.  GROUP-ID nil means a top-level
fragment."
  (list (cons :namespace-id namespace-id)
        (cons :block-id block-id)
        (cons :label-left (agent-shell-ui--string-or-nil label-left))
        (cons :label-right (agent-shell-ui--string-or-nil label-right))
        (cons :body (agent-shell-ui--string-or-nil body))
        (cons :group-id (agent-shell-ui--string-or-nil group-id))
        (cons :group-label (agent-shell-ui--string-or-nil group-label))
        (cons :group-expanded group-expanded)))

(cl-defun agent-shell-ui-make-group-model (&key (namespace-id "global") (block-id "1") label-left label-right (expanded t))
  "Create a group-header model alist.

A group header is a collapsible fragment with no body of its own; its
children are separate fragments referencing it by qualified-id via
`agent-shell-ui-make-fragment-model' GROUP-ID.  NAMESPACE-ID, BLOCK-ID,
LABEL-LEFT, and LABEL-RIGHT render the header line.  EXPANDED sets the
initial fold state.  v1 is two-level: a group may not itself be nested."
  (list (cons :namespace-id namespace-id)
        (cons :block-id block-id)
        (cons :kind 'group)
        (cons :label-left (agent-shell-ui--string-or-nil label-left))
        (cons :label-right (agent-shell-ui--string-or-nil label-right))
        (cons :expanded expanded)))

(defun agent-shell-ui--insert-read-only (text)
  "Insert TEXT as read-only output."
  (add-text-properties 0 (length text)
                       '(read-only t front-sticky (read-only))
                       text)
  (insert text))

(cl-defun agent-shell-ui-update-fragment (model &key append create-new on-post-process navigation expanded no-undo)
  "Update or add a fragment using MODEL.

When APPEND is non-nil, append to body instead of replacing.
When CREATE-NEW is non-nil, create new block.
When ON-POST-PROCESS is non-nil, call this function after updating.
When NAVIGATION is `never', block won't be TAB navigatable.
When NAVIGATION is `auto', block is navigatable if non-empty body.
When NAVIGATION is `always', block is always TAB navigatable.
When EXPANDED is non-nil, body will be expanded by default.
When NO-UNDO is non-nil, disable undo recording for this operation.

For existing blocks, the current expansion state is preserved unless overridden.

Updates to existing blocks are applied per section: a body append
inserts the new chunk at the end of the body region without disturbing
already-rendered content, so `agent-shell-markdown' frozen ranges
stay intact and streaming append is O(new-chunk) rather than
O(accumulated-body).  Label-only updates leave the body untouched."
  (let (;; Marker so it survives the edits made while updating the block.
        ;; Bound out here so the unwind form below can release it.
        (block-end nil))
    (unwind-protect
        (save-mark-and-excursion
          (let* ((inhibit-read-only t)
                 (buffer-undo-list (if no-undo t buffer-undo-list))
                 (namespace-id (map-elt model :namespace-id))
                 (qualified-id (format "%s-%s" namespace-id (map-elt model :block-id)))
                 (new-label-left (map-elt model :label-left))
                 (new-label-right (map-elt model :label-right))
                 (new-body (map-elt model :body))
                 (group-id (map-elt model :group-id))
                 (effective-expanded (if (eq (map-elt model :kind) 'group)
                                         (map-elt model :expanded)
                                       expanded))
                 (block-start nil)
                 (body-range nil)
                 (wrote-hidden nil)
                 (padding-start nil)
                 (padding-end nil)
                 (group-header nil)
                 ;; Locating the block means walking back over every
                 ;; interval in it, and a streamed body accrues intervals
                 ;; per chunk, so the search costs O(chunks so far) on every
                 ;; chunk (issue #757).  The cache answers it outright when
                 ;; it still describes the buffer.
                 (cached (unless create-new
                           (agent-shell-ui--cached-block qualified-id)))
                 (match (unless (or cached create-new)
                          (save-mark-and-excursion
                            (goto-char (point-max))
                            (text-property-search-backward
                             'agent-shell-ui-state nil
                             (lambda (_ state)
                               (equal (map-elt state :qualified-id)
                                      qualified-id))
                             t))))
                 (existing-start (cond (cached (marker-position
                                                (map-elt cached :start)))
                                       (match (prop-match-beginning match)))))
            ;; Resolve the parent group.  A NEW child materializes its
            ;; header (auto-create) and routes into the group's region.  An
            ;; EXISTING child keeps whatever group it already belongs to;
            ;; an update must never create a header or re-route, otherwise a
            ;; caller whose group-id advanced (e.g. a message streamed between
            ;; a tool call and its completion) would spawn an empty group.
            ;; Either way the resolved parent qualified-id and indent are
            ;; recorded on the model so insertion and body regeneration nest.
            (cond
             ((and existing-start (not create-new))
              (when-let* ((state (get-text-property existing-start
                                                    'agent-shell-ui-state))
                          (existing-group (map-elt state :group-id)))
                (setq model (append model
                                    (list (cons :group-qualified-id existing-group)
                                          (cons :group-indent
                                                (or (map-elt state :group-indent) "  ")))))))
             (group-id
              (setq group-header (agent-shell-ui--insert-group-header
                                  :namespace-id namespace-id
                                  :group-id group-id
                                  :group-label (map-elt model :group-label)
                                  :expanded (map-elt model :group-expanded)
                                  :navigation navigation))
              (setq model (append model
                                  (list (cons :group-qualified-id (map-elt group-header :qualified-id))
                                        (cons :group-indent "  "))))))
            (when (or new-label-left new-label-right new-body)
              (cond
               ;; Existing block — apply edits per changed section.
               ((and existing-start (not create-new))
                (let* ((state (get-text-property existing-start
                                                 'agent-shell-ui-state))
                       (collapsed (map-elt state :collapsed)))
                  (setq block-start existing-start)
                  (save-excursion
                    (goto-char block-start)
                    (skip-chars-backward "\n")
                    (setq padding-start (point)))
                  ;; Derive the block extent once, up front, and hold it as
                  ;; a marker.  Finding it means walking every text-property
                  ;; interval in the block, and a streamed body accrues an
                  ;; interval per chunk, so each rescan costs O(chunks so
                  ;; far).  A marker tracks every edit below for free,
                  ;; including a label rewrite that changes length and shifts
                  ;; everything under it, so it stays right where a position
                  ;; captured here would go stale (issue #757).
                  (setq block-end
                        (copy-marker (or (and cached
                                              (marker-position
                                               (map-elt cached :end)))
                                         (map-elt (agent-shell-ui--block-range
                                                   :position block-start)
                                                  :end)
                                         (and match (prop-match-end match)))
                                     t))
                  (when new-label-left
                    (agent-shell-ui--replace-label
                     qualified-id 'label-left new-label-left
                     block-start block-end))
                  (when new-label-right
                    (agent-shell-ui--replace-label
                     qualified-id 'label-right new-label-right
                     block-start block-end))
                  (when new-body
                    (let* ((current-block-end (marker-position block-end))
                           (existing-body-range
                            (agent-shell-ui--body-range block-start
                                                        current-block-end)))
                      (cond
                       ;; Append to existing body — preserves rendered content.
                       ((and append existing-body-range)
                        ;; `--append-body' hides what it writes whenever the
                        ;; body it extends is hidden, so an append into a
                        ;; folded child leaves nothing exposed and the
                        ;; group's fold below can be left alone.
                        (setq wrote-hidden
                              (and (not new-label-left)
                                   (not new-label-right)
                                   (agent-shell-ui--body-invisible-p
                                    (map-elt existing-body-range :start)
                                    (map-elt existing-body-range :end))))
                        (setq body-range
                              (or (agent-shell-ui--append-body
                                   existing-body-range new-body qualified-id collapsed)
                                  ;; Empty chunk wrote nothing, so the body
                                  ;; range is the one we already have.
                                  existing-body-range)))
                       ;; Replace existing body in place.
                       (existing-body-range
                        (setq body-range
                              (agent-shell-ui--replace-body
                               existing-body-range new-body qualified-id collapsed)))
                       ;; Body arriving for the first time on a labels-only
                       ;; block — fall back to delete-and-regenerate so the
                       ;; indicator transitions from placeholder to triangle
                       ;; and the labels↔body separator is inserted.  Labels
                       ;; are recovered from the buffer (no cache).
                       (t
                        (let* ((existing-labels
                                (agent-shell-ui--read-fragment-labels
                                 block-start current-block-end))
                               (final-model
                                (list (cons :namespace-id namespace-id)
                                      (cons :block-id (map-elt model :block-id))
                                      (cons :label-left
                                            (or new-label-left
                                                (map-elt existing-labels :label-left)))
                                      (cons :label-right
                                            (or new-label-right
                                                (map-elt existing-labels :label-right)))
                                      (cons :body new-body)
                                      ;; Preserve the parent group + indent so
                                      ;; the regenerated child stays nested.
                                      (cons :group-qualified-id
                                            (map-elt model :group-qualified-id))
                                      (cons :group-indent
                                            (map-elt model :group-indent)))))
                          (delete-region block-start current-block-end)
                          (goto-char block-start)
                          (agent-shell-ui--insert-fragment
                           final-model qualified-id (not collapsed) navigation))))))
                  (setq padding-end (or (marker-position block-end) (point)))))
               ;; New group child, inserted into the group's region.  The
               ;; group's trailing separator (after the header) already sits
               ;; below, so no trailing newlines are added here.
               ((map-elt model :group-qualified-id)
                (goto-char (agent-shell-ui--group-insertion-point
                            :group-qualified-id (map-elt model :group-qualified-id)))
                (setq padding-start (point))
                (agent-shell-ui--insert-read-only (agent-shell-ui--required-newlines 2))
                (setq block-start (point))
                (agent-shell-ui--insert-fragment model qualified-id effective-expanded navigation)
                ;; The group's trailing separator (the header's `\n\n', inserted
                ;; once) now sits right after this last child; fold it into
                ;; this child's padding so it is not stranded outside every
                ;; block's range.
                (skip-chars-forward "\n")
                (setq padding-end (point)))
               ;; New block.
               (t
                (goto-char (point-max))
                (setq padding-start (point))
                (agent-shell-ui--insert-read-only (agent-shell-ui--required-newlines 2))
                (setq block-start (point))
                (agent-shell-ui--insert-fragment model qualified-id effective-expanded navigation)
                (agent-shell-ui--insert-read-only "\n\n")
                (setq padding-end (point)))))
            ;; A collapsed group's children must stay hidden across updates.
            ;; A child's own edit path (insert, or replace-label/body on an
            ;; update) restores visibility from the child's own state, which
            ;; would reveal it under a folded header; re-apply the group
            ;; collapse so updates don't leak children onto the header line.
            ;;
            ;; Skipped when the update only appended to an already hidden
            ;; body, which hides its own chars.  Re-applying then costs a
            ;; pass over the whole child region, and that region holds the
            ;; streamed body, so a folded group paid O(chunks so far) on
            ;; every chunk (issue #757).
            (when-let* (((not wrote-hidden))
                        (group-qid (map-elt model :group-qualified-id))
                        (header (agent-shell-ui--group-header-range group-qid))
                        (header-state (get-text-property (map-elt header :start)
                                                         'agent-shell-ui-state))
                        ((map-elt header-state :collapsed)))
              (agent-shell-ui--set-group-collapsed
               :group-qualified-id group-qid :collapsed t))
            (when on-post-process
              (funcall on-post-process))
            (when-let* ((block-range (if block-end
                                         ;; Tracked across the edits above, so
                                         ;; no second walk of the block.
                                         (list (cons :start block-start)
                                               (cons :end (marker-position block-end)))
                                       (agent-shell-ui--block-range :position block-start))))
              (agent-shell-ui--cache-block qualified-id block-range)
              ;; Sections the update didn't touch are left out rather than
              ;; searched for: each search walks the block's accumulated
              ;; intervals, so on a streamed body that cost grew per chunk
              ;; (issue #757).  A body written above reports the range it
              ;; wrote; only a regenerated block has to be searched.
              (list (cons :block block-range)
                    (cons :body (or body-range
                                    (when new-body
                                      (agent-shell-ui--body-range
                                       (map-elt block-range :start)
                                       (map-elt block-range :end)))))
                    (cons :label-left (when new-label-left
                                        (agent-shell-ui--nearest-range-matching-property
                                         :property 'agent-shell-ui-section :value 'label-left
                                         :from (map-elt block-range :start)
                                         :to (map-elt block-range :end))))
                    (cons :label-right (when new-label-right
                                         (agent-shell-ui--nearest-range-matching-property
                                          :property 'agent-shell-ui-section :value 'label-right
                                          :from (map-elt block-range :start)
                                          :to (map-elt block-range :end))))
                    (cons :padding (when (and padding-start padding-end)
                                     (list (cons :start padding-start)
                                           (cons :end padding-end))))
                    (cons :group-header (map-elt group-header :range))))))
      (when (markerp block-end)
        (set-marker block-end nil)))))

(defun agent-shell-ui--read-fragment-labels (block-start block-end)
  "Return alist with :label-left and :label-right strings (no properties).
Reads from the buffer between BLOCK-START and BLOCK-END.  Used only by
the body-arriving-on-labels-only fallback in `agent-shell-ui-update-fragment'.
Labels are short, prop-free strings — safe to round-trip through the
buffer."
  (let (fields)
    (when-let* ((range (agent-shell-ui--nearest-range-matching-property
                        :property 'agent-shell-ui-section :value 'label-right
                        :from block-start :to block-end)))
      (push (cons :label-right
                  (buffer-substring-no-properties (map-elt range :start)
                                                  (map-elt range :end)))
            fields))
    (when-let* ((range (agent-shell-ui--nearest-range-matching-property
                        :property 'agent-shell-ui-section :value 'label-left
                        :from block-start :to block-end)))
      (push (cons :label-left
                  (buffer-substring-no-properties (map-elt range :start)
                                                  (map-elt range :end)))
            fields))
    fields))

(defun agent-shell-ui--apply-body-section-properties (start end qualified-id state body-invisible)
  "Apply body-section text properties to chars in [START, END).
QUALIFIED-ID and STATE feed the help-echo and agent-shell-ui-state
properties.  BODY-INVISIBLE non-nil means the existing body region
is currently hidden (collapsed label-ful fragment); new chars must
match.  Explicit `invisible' assignment overrides any value the
new chars might have inherited via rear-stickiness from preceding
trailing-whitespace chars."
  (add-text-properties start end
                       (append (list 'agent-shell-ui-section 'body
                                     'read-only t
                                     'front-sticky '(read-only))
                               (agent-shell-ui--fragment-help-echo-properties qualified-id)))
  (when state
    (put-text-property start end 'agent-shell-ui-state state))
  (put-text-property start end 'invisible (if body-invisible t nil)))

(defun agent-shell-ui--body-invisible-p (body-start body-end)
  "Return non-nil if the existing body region [BODY-START, BODY-END) is hidden.
Inspects the `invisible' property on the first body char.  The
trailing-whitespace handler only sets `invisible' on chars from
the last non-whitespace position onwards, never the first char,
so the first char's `invisible' tracks the body's true collapse
state — including whitespace-only bodies (e.g. a body left as
two newlines after the markdown renderer stripped an empty
fenced block)."
  (and (< body-start body-end)
       (eq (get-text-property body-start 'invisible) t)))

(defun agent-shell-ui--apply-trailing-whitespace-invisible (body-start body-end)
  "Hide trailing whitespace within [BODY-START, BODY-END) via invisible property.
Marks the hidden chars `rear-nonsticky' for `invisible' so chars later
inserted at BODY-END don't silently inherit `invisible t' from the
trailing-whitespace tail."
  (save-excursion
    (goto-char body-end)
    (when (re-search-backward "[^ \t\n]" body-start t)
      (forward-char 1)
      (when (< (point) body-end)
        (add-text-properties (point) body-end
                             '(invisible t rear-nonsticky (invisible)))))))

(defun agent-shell-ui--append-body (body-range chunk qualified-id _collapsed)
  "Append CHUNK to the body region described by BODY-RANGE.

BODY-RANGE is an alist with `:start' and `:end' marking the existing
body section.  Existing body chars stay in place — `agent-shell-markdown'
frozen tags and per-char faces survive across streaming chunks, no
re-rendering needed.  QUALIFIED-ID is the fragment identifier used to
tag the new chars so the body's section property and help-echo line up
with the rest of the block.

_COLLAPSED is intentionally unused: visibility for new chars is derived
from the current visibility of the existing body, not from caller-supplied
state, because label-less fragments don't follow `state :collapsed'
\(their bodies stay visible regardless of how `:collapsed' was stored)."
  (when (and (stringp chunk) (not (string-empty-p chunk)))
    (let* ((body-start (map-elt body-range :start))
           (body-end (map-elt body-range :end))
           (state (get-text-property (max body-start (1- body-end))
                                     'agent-shell-ui-state))
           (body-invisible (agent-shell-ui--body-invisible-p body-start body-end)))
      ;; Trailing-whitespace invisibility on the old tail may no longer
      ;; apply once the chunk lands — clear and re-derive.  Only when
      ;; the body is visible; for a hidden body the existing invisible
      ;; spans the whole body and must stay.
      ;;
      ;; `invisible' can only sit on the trailing-whitespace tail of a
      ;; visible body (`agent-shell-markdown' never sets it mid-body), so
      ;; clearing just the tail is equivalent to clearing the whole body
      ;; without walking every property interval on each chunk (the whole
      ;; body grows, so a full clear is O(body) per chunk).
      (unless body-invisible
        (when (and (< body-start body-end)
                   (eq (get-text-property (1- body-end) 'invisible) t))
          (let ((tail-start (or (previous-single-property-change
                                 body-end 'invisible nil body-start)
                                body-start)))
            (remove-text-properties tail-start body-end '(invisible nil)))))
      (goto-char body-end)
      (let ((insert-start (point)))
        (insert (agent-shell-ui--indent-text
                 chunk (concat (or (map-elt state :group-indent) "") "  ")))
        (let ((insert-end (point)))
          (agent-shell-ui--apply-body-section-properties
           insert-start insert-end qualified-id state body-invisible)
          (agent-shell-ui--apply-trailing-whitespace-invisible
           body-start insert-end)
          ;; The body grew by exactly what we inserted, so the caller can
          ;; take the new range from here instead of searching the block's
          ;; accumulated intervals for it again (issue #757).
          (list (cons :start body-start)
                (cons :end insert-end)))))))

(defun agent-shell-ui--replace-body (body-range new-body qualified-id _collapsed)
  "Replace the body region described by BODY-RANGE with NEW-BODY.

BODY-RANGE is an alist with `:start' and `:end'.  Only the body chars
are touched — the surrounding label, indicator, and padding stay put,
so block-id and section tagging on the rest of the block are preserved.
QUALIFIED-ID is the fragment identifier used to tag the inserted chars.

_COLLAPSED is intentionally unused: visibility on the inserted chars
matches the body's current visibility, not caller-supplied state."
  (let* ((body-start (map-elt body-range :start))
         (body-end (map-elt body-range :end))
         (state (get-text-property (max body-start (1- body-end))
                                   'agent-shell-ui-state))
         (body-invisible (agent-shell-ui--body-invisible-p body-start body-end)))
    (delete-region body-start body-end)
    (goto-char body-start)
    (when (and (stringp new-body) (not (string-empty-p new-body)))
      (let ((trimmed new-body))
        (when (string-prefix-p "\n" trimmed)
          (setq trimmed (string-trim-left trimmed "\n")))
        (when (string-suffix-p "\n\n" trimmed)
          (setq trimmed (concat (string-trim-right trimmed) "\n\n")))
        (let ((insert-start (point)))
          (insert (agent-shell-ui--indent-text
                   (string-remove-prefix "  " trimmed)
                   (concat (or (map-elt state :group-indent) "") "  ")))
          (let ((insert-end (point)))
            (agent-shell-ui--apply-body-section-properties
             insert-start insert-end qualified-id state body-invisible)
            (agent-shell-ui--apply-trailing-whitespace-invisible
             insert-start insert-end)))))
    ;; Point sits at the end of what we wrote (or at BODY-START when the
    ;; new body was empty), so the caller can take the new range from here
    ;; rather than searching the block for it again (issue #757).
    (list (cons :start body-start)
          (cons :end (point)))))

(defun agent-shell-ui--label-rendered-p (text section start end)
  "Return non-nil when the region START to END already renders TEXT.

SECTION is one of `label-left' or `label-right'.  Left labels compare
`font-lock-face' alongside the text, since a status label can recolor
without changing a character (e.g. a style whose box color alone
separates pending from completed).  Right labels compare text only:
markdown is rendered over them in place, so their faces no longer match
the ones TEXT carries.

Faces are compared in place, a run at a time, so the labels streaming
re-sends unchanged cost no allocation.  Each step lands on the nearer
of the two sides' next face change, since the stretch before it is
uniform on both."
  (and (string= (substring-no-properties text)
                (buffer-substring-no-properties start end))
       (or (not (eq section 'label-left))
           (let ((position start))
             (while (and (< position end)
                         (equal (get-text-property position 'font-lock-face)
                                (get-text-property (- position start)
                                                   'font-lock-face text)))
               (setq position
                     (min (or (next-single-property-change
                               position 'font-lock-face nil end)
                              end)
                          (+ start (or (next-single-property-change
                                        (- position start) 'font-lock-face text)
                                       (length text))))))
             (>= position end)))))

(defun agent-shell-ui--replace-label (qualified-id section new-text block-start block-end)
  "Replace the SECTION region of fragment QUALIFIED-ID with NEW-TEXT.

SECTION is one of `label-left' or `label-right'.  Only the named label
region is rewritten — the other label, the indicator, and the body of
the same block stay untouched, so block tagging and fragment identity
are preserved across label updates.

BLOCK-START and BLOCK-END bound QUALIFIED-ID's block, as the caller
already resolved it.  Labels sit at the top of a block, so searching
down from BLOCK-START lands on one within a few intervals.  Locating the
block here instead meant walking back from `point-max' over everything
below it, and an activity group's header, relabeled on every chunk, sits
above its group's whole accumulated body (issue #757).  BLOCK-END is
read at the point of use, so a marker following the edits made here can
be handed in."
  (when (stringp new-text)
    (when-let* ((region
                 (save-excursion
                   (goto-char block-start)
                   (when-let* ((m (text-property-search-forward
                                   'agent-shell-ui-section section t t)))
                     (when (<= (prop-match-end m) block-end)
                       (cons (prop-match-beginning m)
                             (prop-match-end m))))))
                ;; Skip the rewrite when the label already renders
                ;; identically: tool-call updates re-send unchanged
                ;; status/title labels on every chunk, and the rewrite
                ;; (delete + insert + re-propertize) is pure waste.  A
                ;; guard clause returning nil makes the whole `when-let*'
                ;; short-circuit so the rewrite body never runs.
                ((not (agent-shell-ui--label-rendered-p
                       new-text section (car region) (cdr region)))))
      (let* ((region-start (car region))
             (region-end (cdr region))
             (state (get-text-property region-start 'agent-shell-ui-state)))
        (delete-region region-start region-end)
        (goto-char region-start)
        (let ((insert-start (point)))
          (insert (agent-shell-ui-make-foldable-text
                   :text new-text
                   :hint "toggle"))
          (let ((insert-end (point)))
            (add-text-properties insert-start insert-end
                                 (append (list 'agent-shell-ui-section section
                                               'read-only t
                                               'front-sticky '(read-only))
                                         (agent-shell-ui--fragment-help-echo-properties qualified-id)))
            (when state
              (put-text-property insert-start insert-end
                                 'agent-shell-ui-state state))))))))


(cl-defun agent-shell-ui-delete-fragment (&key namespace-id block-id no-undo)
  "Delete fragment with NAMESPACE-ID and BLOCK-ID.

When NO-UNDO is non-nil, disable undo recording for this operation."
  (save-mark-and-excursion
    (let* ((inhibit-read-only t)
           (buffer-undo-list (if no-undo t buffer-undo-list))
           (qualified-id (format "%s-%s" namespace-id block-id))
           (match (save-mark-and-excursion
                    (goto-char (point-max))
                    (text-property-search-backward
                     'agent-shell-ui-state nil
                     (lambda (_ state)
                       (equal (map-elt state :qualified-id) qualified-id))
                     t))))
      (when match
        (let ((block-start (prop-match-beginning match))
              (block-end (prop-match-end match)))
          ;; Remove trailing vertical space that's part of the block, but
          ;; stop at the next fragment's content.  The next fragment's
          ;; leading indicator (e.g. the "  " collapse placeholder) is
          ;; whitespace too, so a plain `skip-chars-forward' would swallow
          ;; it and misalign that fragment.  Its chars carry an
          ;; `agent-shell-ui-state', which the inter-block separators do not.
          (goto-char block-end)
          (while (and (not (eobp))
                      (memq (char-after) '(?\s ?\t ?\n))
                      (not (get-text-property (point) 'agent-shell-ui-state)))
            (forward-char 1))
          (setq block-end (point))
          (delete-region block-start block-end))))))

(cl-defun agent-shell-ui--block-range (&key position)
  "Get block range at POSITION if found.  Nil otherwise.

In the form:

  ((start . 1)
   (end . 3))."
  (when-let* ((qualified-id (map-elt (get-text-property (or position (point)) 'agent-shell-ui-state) :qualified-id)))
    (agent-shell-ui--nearest-range-matching-property
     :property 'agent-shell-ui-state
     :value qualified-id
     :predicate (lambda (qualified-id property)
                  (equal (map-elt property :qualified-id) qualified-id)))))

(defvar-local agent-shell-ui--block-cache nil
  "Markers for the blocks most recently updated in this buffer.

Most recent first, for example:

  (((:qualified-id . \"3-msg\") (:start . #<marker at 412>)
    (:end . #<marker at 980>))
   ((:qualified-id . \"3-tool1\") (:start . #<marker at 96>)
    (:end . #<marker at 410>)))

Buffer local by design: a shell and its viewport render the same
fragments into separate buffers, so each keeps its own markers and there
is nothing to keep in step between them.

Only the last few blocks are kept.  Streaming revisits a handful at a
time, and every live marker costs a little on each insertion, so this
must not grow with the session.")

(defun agent-shell-ui--block-id-at (position qualified-id)
  "Return non-nil when POSITION holds a char of QUALIFIED-ID's block."
  (equal (map-elt (get-text-property position 'agent-shell-ui-state)
                  :qualified-id)
         qualified-id))

(defun agent-shell-ui--cached-block (qualified-id)
  "Return QUALIFIED-ID's cached entry when it still describes the buffer.

Entries carry markers, so the caller reads `:start' and `:end' at the
point of use: a label rewritten in between moves the end, and the marker
has already followed it.

Verified against the buffer on every use rather than invalidated when
the buffer changes.  The viewport erases and rebuilds itself
\(`agent-shell-viewport--render'), which collapses every marker in it to
`point-min', so an entry that no longer describes a block has to fail
here and send the caller back to searching.  Both ends are checked:
after an erase a stale end sits at `point-min' too, where a start-only
check could pass and hand back an inverted range."
  (when-let* ((entry (seq-find (lambda (entry)
                                 (equal (map-elt entry :qualified-id)
                                        qualified-id))
                               agent-shell-ui--block-cache))
              (start (marker-position (map-elt entry :start)))
              (end (marker-position (map-elt entry :end)))
              ((< start end))
              ((<= end (point-max)))
              ((agent-shell-ui--block-id-at start qualified-id))
              ((agent-shell-ui--block-id-at (1- end) qualified-id))
              ;; END must be the block's end, not a position inside it.
              ((or (= end (point-max))
                   (not (agent-shell-ui--block-id-at end qualified-id)))))
    entry))

(defun agent-shell-ui--cache-block (qualified-id range)
  "Remember RANGE as QUALIFIED-ID's block range in this buffer.
Replaces any entry already held for QUALIFIED-ID, and drops the oldest
once more than a handful are cached.  See `agent-shell-ui--block-cache'."
  (setq agent-shell-ui--block-cache
        (seq-remove (lambda (entry)
                      (when (equal (map-elt entry :qualified-id)
                                   qualified-id)
                        (agent-shell-ui--release-cached-block entry)
                        t))
                    agent-shell-ui--block-cache))
  (push (list (cons :qualified-id qualified-id)
              (cons :start (copy-marker (map-elt range :start)))
              ;; Advances as the body is appended to, so the end stays
              ;; right without re-deriving it.
              (cons :end (copy-marker (map-elt range :end) t)))
        agent-shell-ui--block-cache)
  (seq-do #'agent-shell-ui--release-cached-block
          (seq-drop agent-shell-ui--block-cache 8))
  (setq agent-shell-ui--block-cache (seq-take agent-shell-ui--block-cache 8)))

(defun agent-shell-ui--release-cached-block (entry)
  "Point ENTRY's markers nowhere, so they stop tracking buffer edits."
  (set-marker (map-elt entry :start) nil)
  (set-marker (map-elt entry :end) nil))

(defun agent-shell-ui--body-range (block-start block-end)
  "Return the body section range within [BLOCK-START, BLOCK-END), or nil.

A block lays its sections out as indicator, labels, then body, and the
body runs to the block's end:

  [indicator][label-left][ ][label-right][\\n\\n][body ... BLOCK-END)

So the end is BLOCK-END, and only the start has to be found: step over
the sections above it, of which there are a fixed few, and stop at the
first body char.  Searching for the body's own run instead would walk
every interval in it, and a streamed body accrues intervals per chunk,
making that O(chunks so far) on every chunk (issue #757)."
  (let ((pos block-start))
    (while (and (< pos block-end)
                (not (eq (get-text-property pos 'agent-shell-ui-section)
                         'body)))
      (setq pos (next-single-property-change pos 'agent-shell-ui-section
                                             nil block-end)))
    ;; The scan stops early only on a body char, so landing inside the
    ;; block means POS is the body's start.  A block with no body runs
    ;; POS to BLOCK-END instead.
    (when (< pos block-end)
      (list (cons :start pos)
            (cons :end block-end)))))

(cl-defun agent-shell-ui--nearest-range-matching-property (&key property value (predicate t) from to)
  "Return nearest range where PREDICATE is non-nil for PROPERTY and VALUE."
  (save-mark-and-excursion
    (save-restriction
      (when (and from to)
        (narrow-to-region from to)
        ;; Search from the start of the region rather than from wherever
        ;; point was left.  Callers passing FROM/TO are after a section
        ;; within a single block, and a block holds at most one of each,
        ;; so the result is the same either way.  The searches below walk
        ;; from point, and during streaming point sits at the block end
        ;; while the sections sought (labels, body start) sit at the
        ;; block start, so starting at point walked the whole accumulated
        ;; body on every chunk (issue #757).
        (goto-char (point-min)))
      (let ((backward-match (or (text-property-search-backward property value predicate)
                                (progn
                                  (unless (eobp)
                                    (forward-char 1))
                                  (text-property-search-backward property value predicate))))
            (forward-match (text-property-search-forward property value predicate)))
        (when (or backward-match forward-match)
          `((:start . ,(if backward-match
                           (prop-match-beginning backward-match)
                         (prop-match-beginning forward-match)))
            (:end . ,(if forward-match
                         (prop-match-end forward-match)
                       (prop-match-end backward-match)))))))))

(defun agent-shell-ui--cached-group-header (group-qualified-id)
  "Return GROUP-QUALIFIED-ID's cached header range, or nil.
Only a block recorded as a group header qualifies, so a child that
happened to share the id could not be mistaken for one."
  (when-let* ((cached (agent-shell-ui--cached-block group-qualified-id))
              (start (marker-position (map-elt cached :start)))
              ((eq (map-elt (get-text-property start 'agent-shell-ui-state)
                            :kind)
                   'group)))
    (list (cons :start start)
          (cons :end (marker-position (map-elt cached :end))))))

(defun agent-shell-ui--group-header-range (group-qualified-id)
  "Return (:start :end) of the group header GROUP-QUALIFIED-ID, or nil.

Answered from `agent-shell-ui--block-cache' where possible, and the
result of a search is recorded there.  The search starts at `point-min',
so it costs whatever sits above the group, and a collapsed group looks
its header up several times per child update: without the cache a
turn's cost grew with everything already in the buffer (issue #757)."
  (or (agent-shell-ui--cached-group-header group-qualified-id)
      (when-let* ((match (save-mark-and-excursion
                           (goto-char (point-min))
                           (text-property-search-forward
                            'agent-shell-ui-state nil
                            (lambda (_ state)
                              (and (equal (map-elt state :qualified-id)
                                          group-qualified-id)
                                   (eq (map-elt state :kind) 'group)))
                            t)))
                  (range (agent-shell-ui--block-range
                          :position (prop-match-beginning match))))
        (agent-shell-ui--cache-block group-qualified-id range)
        range)))

(cl-defun agent-shell-ui--group-children (&key group-qualified-id)
  "Return ordered child block ranges of group GROUP-QUALIFIED-ID.
Each element is (:qualified-id ID :start S :end E).  Children are the
fragments that follow the header contiguously and carry `:group-id'
equal to GROUP-QUALIFIED-ID; the run stops at the first non-child."
  (when-let* ((header (agent-shell-ui--group-header-range group-qualified-id)))
    (save-mark-and-excursion
      (let ((children '())
            (pos (map-elt header :end)))
        (catch 'done
          (while t
            (goto-char pos)
            (skip-chars-forward " \t\n")
            (when (eobp) (throw 'done nil))
            (let ((state (get-text-property (point) 'agent-shell-ui-state)))
              (unless (and state (equal (map-elt state :group-id) group-qualified-id))
                (throw 'done nil))
              (let ((block (agent-shell-ui--block-range :position (point))))
                ;; POS advances only to the child's end, with nothing requiring
                ;; that end to move forward.  A range ending at or behind POS
                ;; re-examines the same child forever (consing on every pass),
                ;; and a nil BLOCK reaches `goto-char' as nil.  Stop instead,
                ;; and log it: the remaining children go unenumerated, which
                ;; surfaces later as a child left out of a fold or a new child
                ;; inserted above its siblings.
                (unless (> (map-elt block :end 0) pos)
                  (message "agent-shell: stopped enumerating group %s: child %s at %d resolved to %S, not past %d"
                           group-qualified-id (map-elt state :qualified-id) (point) block pos)
                  (throw 'done nil))
                (push (list (cons :qualified-id (map-elt state :qualified-id))
                            (cons :start (map-elt block :start))
                            (cons :end (map-elt block :end)))
                      children)
                (setq pos (map-elt block :end))))))
        (nreverse children)))))

(defun agent-shell-ui--group-children-end (group-qualified-id from)
  "Return the end of the last child in group with GROUP-QUALIFIED-ID.
Nil when the group has no children.

The same position `agent-shell-ui--group-children' reports for its last
element, found by walking the children's `agent-shell-ui-state'
intervals forward from FROM instead of resolving each child's block
range.  FROM is the group header block's end, where the children start
\(a header is labels-only, so its block ends before the separator
preceding the first child).

Callers needing only that one position use this: enumerating costs a
block walk per child, and runs on every insertion and on every update
under a collapsed group (issue #757)."
  (save-mark-and-excursion
    (goto-char from)
    (let ((end from))
      (catch 'done
        (while t
          (skip-chars-forward " \t\n")
          (when (eobp)
            (throw 'done nil))
          (unless (equal (map-elt (get-text-property (point) 'agent-shell-ui-state)
                                  :group-id)
                         group-qualified-id)
            (throw 'done nil))
          ;; Step over this child's state run.  A non-advancing change
          ;; position would spin forever, so stop on one.
          (let ((next (next-single-property-change (point) 'agent-shell-ui-state
                                                   nil (point-max))))
            (unless (> next (point))
              (throw 'done nil))
            (goto-char next)
            (setq end next))))
      (unless (= end from)
        end))))

(cl-defun agent-shell-ui--group-child-region (&key group-qualified-id)
  "Return (:start :end) spanning group GROUP-QUALIFIED-ID's children, or nil.
Spans from just after the header to the end of the last child."
  (when-let* ((header (agent-shell-ui--group-header-range group-qualified-id))
              (end (agent-shell-ui--group-children-end group-qualified-id
                                                      (map-elt header :end))))
    (list (cons :start (map-elt header :end))
          (cons :end end))))

(cl-defun agent-shell-ui--group-insertion-point (&key group-qualified-id)
  "Return the buffer position for a new child of group GROUP-QUALIFIED-ID.
After the current last child, or just after the header when empty."
  (when-let* ((header (agent-shell-ui--group-header-range group-qualified-id)))
    (or (agent-shell-ui--group-children-end group-qualified-id
                                           (map-elt header :end))
        (map-elt header :end))))

(cl-defun agent-shell-ui--insert-group-header (&key namespace-id group-id group-label (expanded t) navigation)
  "Insert a header for NAMESPACE-ID/GROUP-ID unless one already exists.
When created, it lands at `point-max' with GROUP-LABEL as its label,
EXPANDED as its initial fold state, and NAVIGATION for navigability.
Return an alist with `:qualified-id' and, only when this call created
the header, `:range' as (:start . :end) spanning the inserted header
plus its surrounding padding."
  (let ((group-qualified-id (format "%s-%s" namespace-id group-id))
        (range nil))
    (unless (agent-shell-ui--group-header-range group-qualified-id)
      (goto-char (point-max))
      (let ((start (point)))
        (agent-shell-ui--insert-read-only (agent-shell-ui--required-newlines 2))
        (agent-shell-ui--insert-fragment
         (agent-shell-ui-make-group-model
          :namespace-id namespace-id :block-id group-id
          :label-left group-label :expanded expanded)
         group-qualified-id expanded navigation)
        (agent-shell-ui--insert-read-only "\n\n")
        (setq range (list (cons :start start)
                          (cons :end (point))))))
    (list (cons :qualified-id group-qualified-id)
          (cons :range range))))

(defun agent-shell-ui--labels-end (block)
  "Return the end of BLOCK's label-right, else label-left, else nil."
  (or (map-elt (agent-shell-ui--nearest-range-matching-property
                :property 'agent-shell-ui-section :value 'label-right
                :from (map-elt block :start) :to (map-elt block :end))
               :end)
      (map-elt (agent-shell-ui--nearest-range-matching-property
                :property 'agent-shell-ui-section :value 'label-left
                :from (map-elt block :start) :to (map-elt block :end))
               :end)))

(defun agent-shell-ui--set-indicator-collapsed (block collapsed)
  "Set BLOCK's fold indicator glyph to `▶'/`▼' to match COLLAPSED.
Both glyphs are two columns wide, so surrounding positions do not shift."
  (when-let* ((indicator (agent-shell-ui--nearest-range-matching-property
                          :property 'agent-shell-ui-section :value 'indicator
                          :from (map-elt block :start) :to (map-elt block :end)))
              (props (text-properties-at (map-elt indicator :start))))
    (delete-region (map-elt indicator :start) (map-elt indicator :end))
    (goto-char (map-elt indicator :start))
    (insert (if collapsed "▶ " "▼ "))
    (add-text-properties (map-elt indicator :start) (point) props)))

(defun agent-shell-ui--apply-own-collapsed (block-start)
  "Re-apply the fragment at BLOCK-START's own fold state to its content.
Leaf: hide/show its body per `:collapsed'.  Group: recurse into children."
  (when-let* ((state (get-text-property block-start 'agent-shell-ui-state))
              (block (agent-shell-ui--block-range :position block-start)))
    (if (eq (map-elt state :kind) 'group)
        (agent-shell-ui--set-group-collapsed
         :group-qualified-id (map-elt state :qualified-id)
         :collapsed (and (map-elt state :collapsed) t))
      (when-let* ((body (agent-shell-ui--nearest-range-matching-property
                         :property 'agent-shell-ui-section :value 'body
                         :from (map-elt block :start) :to (map-elt block :end)))
                  (invisible-start (agent-shell-ui--labels-end block)))
        (put-text-property invisible-start (map-elt body :end)
                           'invisible (and (map-elt state :collapsed) t))
        ;; Keep trailing newlines hidden on expand, as
        ;; `agent-shell-ui--toggle-leaf-fragment-at-point' does, so the
        ;; next child still gets its own separator.
        (unless (map-elt state :collapsed)
          (agent-shell-ui--apply-trailing-whitespace-invisible
           (map-elt body :start) (map-elt body :end)))))))

(cl-defun agent-shell-ui--rescue-window-start (&key hidden-start hidden-end fallback)
  "Move any window showing the current buffer out of [HIDDEN-START, HIDDEN-END).

For each window whose `window-start' falls in [HIDDEN-START, HIDDEN-END),
reposition `window-start' to the beginning of FALLBACK's line.  This keeps
collapsing a tall group or fragment from leaving `window-start' stranded
inside invisible text with the collapsed header off-screen above.

For example, with a group header on line 1 (pos 1) and children spanning
positions 20..500, calling this when `window-start' is 200 moves
`window-start' to 1."
  (let ((target (save-excursion
                  (goto-char fallback)
                  (line-beginning-position))))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (let ((start (window-start window)))
        (when (and (>= start hidden-start)
                   (< start hidden-end))
          (set-window-start window target))))))

(cl-defun agent-shell-ui--set-group-collapsed (&key group-qualified-id collapsed include-children)
  "Fold or unfold group GROUP-QUALIFIED-ID (recompute-on-toggle).
COLLAPSED hides the whole child region regardless of child states;
expanding reveals it and restores each child's own fold state.

When INCLUDE-CHILDREN is non-nil, first set every child to COLLAPSED,
overriding its own fold state, so expanding opens every child and
collapsing closes them all.

  ;; Group \"ns-grp\" is collapsed, child \"ns-a\" collapsed and
  ;; child \"ns-b\" expanded.
  (agent-shell-ui--set-group-collapsed
   :group-qualified-id \"ns-grp\" :collapsed nil :include-children t)
  ;; The group and both children are now expanded."
  (when include-children
    (save-mark-and-excursion
      ;; Last to first: expanding runs
      ;; `agent-shell-ui-post-expand-fragment-at-point-hook', which may
      ;; resize the body (markdown rendering does) and shift every child
      ;; below it, leaving their enumerated positions stale (issue #945).
      (dolist (child (seq-reverse (agent-shell-ui--group-children
                                   :group-qualified-id group-qualified-id)))
        (unless (eq (and (map-elt (get-text-property (map-elt child :start)
                                                     'agent-shell-ui-state)
                                  :collapsed)
                         t)
                    (and collapsed t))
          (goto-char (map-elt child :start))
          (agent-shell-ui--toggle-leaf-fragment-at-point)))))
  (when-let* ((header (agent-shell-ui--group-header-range group-qualified-id))
              (region (agent-shell-ui--group-child-region
                       :group-qualified-id group-qualified-id))
              (state (get-text-property (map-elt header :start) 'agent-shell-ui-state)))
    (if collapsed
        (progn
          (put-text-property (map-elt region :start) (map-elt region :end)
                             'invisible t)
          (agent-shell-ui--rescue-window-start
           :hidden-start (map-elt region :start)
           :hidden-end (map-elt region :end)
           :fallback (map-elt header :start)))
      (put-text-property (map-elt region :start) (map-elt region :end)
                         'invisible nil)
      (dolist (child (agent-shell-ui--group-children
                      :group-qualified-id group-qualified-id))
        (agent-shell-ui--apply-own-collapsed (map-elt child :start))))
    (agent-shell-ui--set-indicator-collapsed header collapsed)
    (map-put! state :collapsed collapsed)
    (put-text-property (map-elt header :start) (map-elt header :end)
                       'agent-shell-ui-state state)))

(defun agent-shell-ui--insert-fragment (model qualified-id &optional expanded navigation)
  "Insert fragment from MODEL with QUALIFIED-ID text properties.
EXPANDED determines initial state (default nil for collapsed).
NAVIGATION controls navigability:

 `never' (not navigatable)
 `auto' (navigatable if body and indicator present)
 `always' (always navigatable).

A group header (MODEL `:kind' `group') gets a fold triangle and no body of
its own; its children render below it as separate fragments tagged with its
qualified-id via `:group-qualified-id'.  MODEL `:group-indent' visually
indents a child's header line under its group header."
  (let* ((block-start (point))
         (kind (map-elt model :kind))
         (group (eq kind 'group))
         (group-indent (or (map-elt model :group-indent) ""))
         (group-qualified-id (map-elt model :group-qualified-id))
         (body-indent (concat group-indent "  "))
         (label-left (map-elt model :label-left))
         (label-right (map-elt model :label-right))
         (body (unless group (map-elt model :body)))
         (need-space nil)
         (indicator-start)
         (indicator-end)
         (label-left-start)
         (label-left-end)
         (label-right-start)
         (label-right-end)
         (body-start)
         (body-end)
         (collapsable))

    ;; Insert collapse indicator.  A body (or a group header, whose children
    ;; are its collapsible content) gets a fold triangle; a plain labels-only
    ;; fragment reserves two columns so it aligns and doesn't jump when a
    ;; body arrives later.
    (when-let* ((has-labels (or label-left label-right)))
      (if (or body group)
          (progn
            (setq collapsable (and body has-labels))
            (setq indicator-start (point))
            (insert (agent-shell-ui-make-foldable-text
                     :text (if expanded "▼ " "▶ ")
                     :hint "toggle"))
            (setq indicator-end (point))
            (add-text-properties indicator-start indicator-end
                                 `(agent-shell-ui-section indicator
                                                          read-only t
                                                          front-sticky (read-only))))
        (setq collapsable nil)
        (setq indicator-start (point))
        ;; Reserving the space for expand indicators enables
        ;; aligning columns but also avoids text jumping when
        ;; body arrives later on.
        ;;
        ;; For example:
        ;;
        ;; "   [ completed ] [ read ] Read agent-shell/README.org"
        ;;
        ;; vs
        ;;
        ;; "▼  [ completed ] [ read ] Read agent-shell/README.org"
        (insert "  ") ;; "▶ "
        (setq indicator-end (point))))

    (when label-left
      (setq label-left-start (point))
      (insert (agent-shell-ui-make-foldable-text
               :text label-left
               :hint "toggle"))
      (setq label-left-end (point))
      (add-text-properties label-left-start label-left-end
                           (append (list 'agent-shell-ui-section 'label-left
                                         'read-only t
                                         'front-sticky '(read-only))
                                   (agent-shell-ui--fragment-help-echo-properties qualified-id)))
      (setq need-space t))

    (when label-right
      (when need-space
        (insert " "))
      (setq label-right-start (point))
      (insert (agent-shell-ui-make-foldable-text
               :text label-right
               :hint "toggle"))
      (setq label-right-end (point))
      (add-text-properties label-right-start label-right-end
                           (append (list 'agent-shell-ui-section 'label-right
                                         'read-only t
                                         'front-sticky '(read-only))
                                   (agent-shell-ui--fragment-help-echo-properties qualified-id))))

    (when body
      (when (or label-left label-right)
        (insert "\n\n"))
      ;; Drop any leading body newlines as newlines are
      ;; already inserted between labels and body.
      (when (string-prefix-p "\n" body)
        (setq body (string-trim-left body "\n")))
      ;; Never leave more than two trailing newlines.
      (when (string-suffix-p "\n\n" body)
        (setq body (concat (string-trim-right body) "\n\n")))
      (setq body-start (point))
      (let ((clean-body (string-remove-prefix "  " body)))
        (insert (agent-shell-ui--indent-text clean-body body-indent)))
      (setq body-end (point))
      (add-text-properties body-start body-end
                           (append (list 'agent-shell-ui-section 'body
                                         'read-only t
                                         'front-sticky '(read-only))
                                   (agent-shell-ui--fragment-help-echo-properties qualified-id))))
    ;; Indent a group child's header line under its group header.  The
    ;; body already carries its own (deeper) `line-prefix' from above.
    ;; A child with neither label has no header line to indent (the
    ;; indicator is only reserved alongside labels), so there is no end
    ;; position and nothing to do.  A tool call carrying only a
    ;; `toolCallId' renders that way: `agent-shell-make-tool-call-label'
    ;; has no status, kind, title or description to work with and returns
    ;; nil for both labels.
    (when-let* (((not (string-empty-p group-indent)))
                (header-end (or label-right-end label-left-end indicator-end)))
      (add-text-properties block-start header-end
                           `(line-prefix ,group-indent wrap-prefix ,group-indent)))
    ;; Include the newlines before the body in the invisible region
    (when collapsable
      (add-text-properties (or label-right-end label-left-end)
                           body-end
                           `(invisible ,(if expanded nil t))))
    ;; Hide trailing whitespace (don't delete) in body using text properties.
    (when body
      (save-mark-and-excursion
        (goto-char body-end)
        (when (re-search-backward "[^ \t\n]" body-start t)
          (forward-char 1)
          (when (< (point) body-end)
            (add-text-properties (point) body-end
                                 '(invisible t))))))
    (put-text-property
     block-start (or body-end label-right-end label-left-end)
     'agent-shell-ui-state (list
                            (cons :qualified-id qualified-id)
                            (cons :kind kind)
                            (cons :group-id group-qualified-id)
                            (cons :group-indent group-indent)
                            (cons :collapsed (not expanded))
                            (cons :navigatable (cond
                                                ((eq navigation 'never) nil)
                                                ((eq navigation 'always) t)
                                                (group t)
                                                ((eq navigation 'auto)
                                                 (and body indicator-start))
                                                (t
                                                 ;; Default to auto
                                                 (and body indicator-start))))))
    (put-text-property block-start (or body-end label-right-end label-left-end) 'read-only t)
    (put-text-property block-start (or body-end label-right-end label-left-end) 'front-sticky '(read-only))))

(cl-defun agent-shell-ui-update-text (&key namespace-id block-id text append create-new no-undo)
  "Update or insert a plain text entry identified by NAMESPACE-ID and BLOCK-ID.

TEXT is the string to insert or append.
When APPEND is non-nil, append TEXT to existing entry.
When CREATE-NEW is non-nil, always create a new entry.
When NO-UNDO is non-nil, disable undo recording."
  (save-mark-and-excursion
    (let* ((inhibit-read-only t)
           (buffer-undo-list (if no-undo t buffer-undo-list))
           (qualified-id (format "%s-%s" namespace-id block-id))
           (props `(agent-shell-ui-state ((:qualified-id . ,qualified-id))
                                         read-only t
                                         front-sticky (read-only)))
           (match (unless create-new
                    (save-mark-and-excursion
                      (goto-char (point-max))
                      (text-property-search-backward
                       'agent-shell-ui-state nil
                       (lambda (_ state)
                         (equal (map-elt state :qualified-id) qualified-id))
                       t)))))
      (when text
        (cond
         ;; Append to existing entry.
         ((and match (not create-new) append)
          (goto-char (prop-match-end match))
          (insert (apply #'propertize text props))
          (list (cons :block (list (cons :start (prop-match-beginning match))
                                   (cons :end (point))))
                (cons :padding (list (cons :start (prop-match-beginning match))
                                     (cons :end (point))))))
         ;; Replace existing entry.
         ((and match (not create-new))
          (let ((padding-start (save-excursion
                                 (goto-char (prop-match-beginning match))
                                 (skip-chars-backward "\n")
                                 (point))))
            (delete-region (prop-match-beginning match) (prop-match-end match))
            (goto-char (prop-match-beginning match))
            (insert (apply #'propertize text props))
            (list (cons :block (list (cons :start (prop-match-beginning match))
                                     (cons :end (point))))
                  (cons :padding (list (cons :start padding-start)
                                       (cons :end (point)))))))
         ;; New entry.
         (t
          (goto-char (point-max))
          (let ((padding-start (point)))
            (agent-shell-ui--insert-read-only (agent-shell-ui--required-newlines 2))
            (let ((block-start (point)))
              (insert (apply #'propertize text props))
              (list (cons :block (list (cons :start block-start)
                                       (cons :end (point))))
                    (cons :padding (list (cons :start padding-start)
                                         (cons :end (point)))))))))))))

(defun agent-shell-ui--required-newlines (desired)
  "Return string of newlines needed to reach DESIRED before POSITION."
  (let ((context (save-mark-and-excursion
                   (let ((end (point)))
                     (forward-line (- (+ 1 desired)))
                     (buffer-substring (point) end)))))
    (agent-shell-with-work-buffer
      (insert context)
      ;; When counting visible newlines before point,
      ;; we may encounter invisible text, which may
      ;; look like newlines but gives false negatives.
      ;; In those cases, delete any 'invisible text
      ;; and try counting.
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (while (not (bobp))
          (let* ((end (point))
                 (start (previous-single-property-change end 'invisible nil (point-min))))
            (if (get-text-property (1- end) 'invisible)
                (delete-region start end))
            (goto-char start))))
      (goto-char (point-max))
      (let ((pos (point)))
        (skip-chars-backward "\n")
        (make-string (max 0 (- desired (- pos (point)))) ?\n)))))

(defun agent-shell-ui--toggle-fragment-at-point ()
  "Toggle visibility of fragment body at point.
Internal primitive; callers must position point on the fragment's
state-property range first.  User-facing toggling goes through
`agent-shell-ui-toggle-fragment'."
  (save-mark-and-excursion
    (if-let* ((state (get-text-property (point) 'agent-shell-ui-state))
              ((eq (map-elt state :kind) 'group))
              (inhibit-read-only t)
              (buffer-undo-list t))
        (agent-shell-ui--set-group-collapsed
         :group-qualified-id (map-elt state :qualified-id)
         :collapsed (not (map-elt state :collapsed)))
      (agent-shell-ui--toggle-leaf-fragment-at-point))))

(defun agent-shell-ui--toggle-leaf-fragment-at-point ()
  "Toggle visibility of a non-group fragment's body at point."
  (save-mark-and-excursion
    (when-let* ((inhibit-read-only t)
                (buffer-undo-list t)
                (state (get-text-property (point) 'agent-shell-ui-state))
                (block (agent-shell-ui--block-range :position (point)))
                (body (agent-shell-ui--nearest-range-matching-property
                       :property 'agent-shell-ui-section :value 'body
                       :from (map-elt block :start)
                       :to (map-elt block :end)))
                (indicator (agent-shell-ui--nearest-range-matching-property
                            :property 'agent-shell-ui-section :value 'indicator
                            :from (map-elt block :start)
                            :to (map-elt block :end)))
                ;; Find where labels end (either label-right or label-left)
                (invisible-start (or (map-elt (agent-shell-ui--nearest-range-matching-property
                                               :property 'agent-shell-ui-section :value 'label-right
                                               :from (map-elt block :start)
                                               :to (map-elt block :end))
                                              :end)
                                     (map-elt (agent-shell-ui--nearest-range-matching-property
                                               :property 'agent-shell-ui-section :value 'label-left
                                               :from (map-elt block :start)
                                               :to (map-elt block :end))
                                              :end)))
                ;; Must be saved before deleting region.
                (indicator-properties (text-properties-at (map-elt indicator :start))))
      (let ((new-collapsed-state (not (map-elt state :collapsed))))
        ;; Toggle invisible text property including newlines before body
        (put-text-property invisible-start
                           (map-elt body :end)
                           'invisible new-collapsed-state)
        (when new-collapsed-state
          (agent-shell-ui--rescue-window-start
           :hidden-start invisible-start
           :hidden-end (map-elt body :end)
           :fallback (map-elt block :start)))
        ;; Update indicator
        (delete-region (map-elt indicator :start)
                       (map-elt indicator :end))
        (goto-char (map-elt indicator :start))
        (insert (if new-collapsed-state "▶ " "▼ "))
        ;; Update state
        (add-text-properties (map-elt indicator :start)
                             (point) indicator-properties)
        (map-put! state :collapsed new-collapsed-state)
        (put-text-property (map-elt block :start)
                           (map-elt block :end) 'agent-shell-ui-state state)
        (unless new-collapsed-state
          ;; Expanding unhid the body's trailing newlines too.  Left
          ;; visible, a group child added below counts them as its
          ;; separator (see `agent-shell-ui--required-newlines') and
          ;; inserts none, so collapsing again pulls that child onto
          ;; this header line.
          (agent-shell-ui--apply-trailing-whitespace-invisible
           (map-elt body :start) (map-elt body :end))
          (save-restriction
            (narrow-to-region (map-elt body :start) (map-elt body :end))
            (run-hooks 'agent-shell-ui-post-expand-fragment-at-point-hook)))))))

(defun agent-shell-ui-collapse-fragment-by-id (namespace-id block-id)
  "Collapse fragment with NAMESPACE-ID and BLOCK-ID."
  (save-mark-and-excursion
    (let ((qualified-id (format "%s-%s" namespace-id block-id)))
      (goto-char (point-max))
      (when (text-property-search-backward
             'agent-shell-ui-state qualified-id
             (lambda (_ state)
               (equal (map-elt state :qualified-id) qualified-id))
             t)
        (agent-shell-ui--toggle-fragment-at-point)))))

(defun agent-shell-ui--collapse-expanded-fragment (qualified-id)
  "Collapse QUALIFIED-ID's fragment when it is currently expanded.

Unlike `agent-shell-ui-collapse-fragment-by-id', which toggles whatever
state it finds, this is a no-op when the fragment is already collapsed
or no longer rendered.

  ;; Fragment \"ns-1\" is expanded.
  (agent-shell-ui--collapse-expanded-fragment \"ns-1\")
  ;; Its body is hidden and its indicator reads `▶'."
  (save-mark-and-excursion
    (goto-char (point-max))
    (when-let* (((text-property-search-backward
                  'agent-shell-ui-state qualified-id
                  (lambda (_ state)
                    (equal (map-elt state :qualified-id) qualified-id))
                  t))
                ((not (map-elt (get-text-property (point) 'agent-shell-ui-state)
                               :collapsed))))
      (agent-shell-ui--toggle-fragment-at-point))))

(cl-defun agent-shell-ui-set-group-collapsed-by-id (&key namespace-id block-id collapsed no-undo)
  "Fold or unfold the group header NAMESPACE-ID/BLOCK-ID to match COLLAPSED.

Unlike `agent-shell-ui-collapse-fragment-by-id', this sets the fold state
rather than toggling it, so repeat calls with the same COLLAPSED are a
no-op.  Does nothing when NAMESPACE-ID/BLOCK-ID names no rendered group
header, or when it already matches COLLAPSED.  When NO-UNDO is non-nil,
disable undo recording for this operation.

  ;; Group \"ns-grp\" is expanded.
  (agent-shell-ui-set-group-collapsed-by-id
   :namespace-id \"ns\" :block-id \"grp\" :collapsed t)
  ;; Its children are now hidden and its indicator reads `▶'."
  (save-mark-and-excursion
    (let ((inhibit-read-only t)
          (buffer-undo-list (if no-undo t buffer-undo-list))
          (qualified-id (format "%s-%s" namespace-id block-id)))
      (when-let* ((header (agent-shell-ui--group-header-range qualified-id))
                  (state (get-text-property (map-elt header :start)
                                            'agent-shell-ui-state))
                  ((eq (map-elt state :kind) 'group))
                  ((not (eq (and (map-elt state :collapsed) t)
                            (and collapsed t)))))
        (agent-shell-ui--set-group-collapsed
         :group-qualified-id qualified-id :collapsed (and collapsed t))))))

(defvar-local agent-shell-ui--fold-toggle-state nil
  "Current global fold state for the buffer.
One of `expanded', `collapsed', or nil (first call — derive from buffer).
Used by `agent-shell-ui-toggle-all-fragments' to alternate.")

(defun agent-shell-ui--enclosing-fragment-position ()
  "Return position of the nearest enclosing fragment, or nil.

If point is already on a fragment (has `agent-shell-ui-state' property),
return point.  Otherwise scan backward for the nearest fragment whose
block range contains point, then forward as a fallback."
  (if (get-text-property (point) 'agent-shell-ui-state)
      (point)
    (let ((pos (point)))
      (or (save-mark-and-excursion
            (when-let* ((match (text-property-search-backward
                                'agent-shell-ui-state nil
                                (lambda (_ state) (and state t))
                                t))
                        (start (prop-match-beginning match))
                        (block (agent-shell-ui--block-range :position start))
                        ((>= pos (map-elt block :start)))
                        ((<= pos (map-elt block :end))))
              start))
          (save-mark-and-excursion
            (when-let* ((match (text-property-search-forward
                                'agent-shell-ui-state nil
                                (lambda (_ state) (and state t))
                                t)))
              (prop-match-beginning match)))))))

(defun agent-shell-ui-toggle-fragment (&optional recursive)
  "Toggle fragment fold at or near point.

If point is on a fragment, toggle that fragment.  If point is inside a
fragment's block range, toggle the enclosing fragment.  Otherwise jump
to the next fragment forward and toggle it.

With prefix argument RECURSIVE, toggle the fragment's group instead (the
group itself when point is on its header) and set every child to the
group's new state, so expanding opens them all and collapsing closes
them all.  A fragment outside any group toggles as usual.

After toggling, point returns to its starting position, except when the
action collapsed the fragment from inside the body — that position is
now invisible, so point moves to the start of the title line instead.
Silent no-op when no fragment exists at or after point."
  (declare (modes agent-shell-ui-mode))
  (interactive "P")
  (when-let* ((origin (point))
              (target (agent-shell-ui--enclosing-fragment-position)))
    (if-let* ((recursive)
              (state (get-text-property target 'agent-shell-ui-state))
              (group-id (if (eq (map-elt state :kind) 'group)
                            (map-elt state :qualified-id)
                          (map-elt state :group-id)))
              (header (agent-shell-ui--group-header-range group-id)))
        (let ((inhibit-read-only t)
              (buffer-undo-list t))
          (agent-shell-ui--set-group-collapsed
           :group-qualified-id group-id
           :collapsed (not (map-elt (get-text-property (map-elt header :start)
                                                       'agent-shell-ui-state)
                                    :collapsed))
           :include-children t)
          ;; Collapsing may hide the prior position, so land on the
          ;; group's header instead.
          (goto-char (if (get-text-property origin 'invisible)
                         (map-elt header :start)
                       origin)))
      (let ((target-id (map-elt (get-text-property target 'agent-shell-ui-state)
                                :qualified-id))
            (origin-id (map-elt (get-text-property origin 'agent-shell-ui-state)
                                :qualified-id)))
        (goto-char target)
        (agent-shell-ui--toggle-fragment-at-point)
        (when-let* (((and origin-id (equal origin-id target-id)))
                    (block (agent-shell-ui--block-range :position target)))
          (if (get-text-property origin 'invisible)
              ;; The prior position is now invisible — land at the start
              ;; of the title line instead.
              (goto-char (map-elt block :start))
            (goto-char (min origin (map-elt block :end)))))))))

(defun agent-shell-ui--majority-collapsed-p ()
  "Return non-nil when most navigatable fragments in the buffer are collapsed.
Used by `agent-shell-ui-toggle-all-fragments' on its first invocation
when the toggle state hasn't been established yet."
  (save-mark-and-excursion
    (goto-char (point-min))
    ;; Dedup: text-property-search may visit the same qualified-id
    ;; multiple times within a single block's propertied region.
    (let ((collapsed 0)
          (expanded 0)
          (seen-ids nil)
          next)
      (while (setq next (text-property-search-forward
                         'agent-shell-ui-state nil
                         (lambda (_ state)
                           (and state (map-elt state :navigatable)))
                         t))
        (when-let* ((start (prop-match-beginning next))
                    (state (get-text-property start 'agent-shell-ui-state))
                    (qid (map-elt state :qualified-id))
                    ((not (member qid seen-ids))))
          (push qid seen-ids)
          (if (map-elt state :collapsed)
              (setq collapsed (1+ collapsed))
            (setq expanded (1+ expanded))))
        (goto-char (prop-match-end next)))
      (> collapsed expanded))))

(defun agent-shell-ui-toggle-all-fragments ()
  "Toggle global fold state: all-expanded ↔ all-collapsed.

Iterates over every navigatable fragment in the buffer.  When the
current global state is `expanded', all fragments are collapsed and
state flips to `collapsed'.  Next invocation expands them all again.

On first invocation (state nil), examines the buffer to derive the
current majority state, then flips it — so the command \"does what you
see,\" regardless of any manual folds in place.

Fragments whose `:navigatable' flag is nil (e.g. inline message chunks)
are skipped — they have no fold indicator to act on."
  (declare (modes agent-shell-ui-mode))
  (interactive)
  (let* ((target-collapsed
          (pcase agent-shell-ui--fold-toggle-state
            ('expanded t)
            ('collapsed nil)
            (_ (not (agent-shell-ui--majority-collapsed-p)))))
         (origin (point))
         ;; Dedup: text-property-search may visit the same qualified-id
         ;; multiple times within a single block's propertied region.
         (seen-ids nil))
    (save-mark-and-excursion
      (goto-char (point-min))
      (let (next)
        (while (setq next (text-property-search-forward
                           'agent-shell-ui-state nil
                           (lambda (_ state)
                             (and state (map-elt state :navigatable)))
                           t))
          (when-let* ((start (prop-match-beginning next))
                      (state (get-text-property start 'agent-shell-ui-state))
                      (qid (map-elt state :qualified-id))
                      ((not (member qid seen-ids))))
            (push qid seen-ids)
            (when (eq (map-elt state :collapsed) (not target-collapsed))
              (goto-char start)
              (agent-shell-ui--toggle-fragment-at-point)))
          (goto-char (prop-match-end next)))))
    (setq agent-shell-ui--fold-toggle-state
          (if target-collapsed 'collapsed 'expanded))
    (goto-char origin)))

(defun agent-shell-ui--string-or-nil (str)
  "Return STR if it is not nil and not empty, otherwise nil."
  (and str (not (string-empty-p str)) str))

(defun agent-shell-ui--indent-text (text &optional indent-string)
  "Indent TEXT visually without affecting copied text.
INDENT-STRING defaults to two spaces.
Uses `line-prefix' display property so indentation is visual only.

TEXT's caller-set text properties (for example `agent-shell-markdown-frozen'
on a pre-rendered diff) are preserved on every char — the previous
split-and-rejoin reconstructed the inter-line `\\n's as bare strings,
which broke contiguous property ranges and made the markdown
renderer's avoid-range checks miss header / blockquote matches
that span a line break.

Text that lays itself out with its own `line-prefix' or `wrap-prefix'
can mark those chars with a non-nil `agent-shell-ui-nested-prefix', and
their prefixes are then kept with the indent put in front, rather than
replaced by it.  An elicitation form does, for an option's preview drawn
as a code block, and for long lines that wrap under their own text."
  (when text
    (let ((indent (or indent-string "  "))
          (copy (copy-sequence text)))
      (dolist (property '(line-prefix wrap-prefix))
        (let ((position 0))
          (while (< position (length copy))
            (let ((next (min (or (next-single-property-change
                                  position property copy)
                                 (length copy))
                             (or (next-single-property-change
                                  position 'agent-shell-ui-nested-prefix copy)
                                 (length copy))))
                  (own (and (get-text-property
                             position 'agent-shell-ui-nested-prefix copy)
                            (get-text-property position property copy))))
              (put-text-property position next property
                                 (if own (concat indent own) indent)
                                 copy)
              (setq position next)))))
      copy)))

(defun agent-shell-ui--next-visible-navigatable ()
  "From point, return the start of the next visible navigatable block, or nil.
Blocks hidden inside a collapsed group (their start is `invisible') are
skipped; a collapsed leaf fragment, whose header stays visible, is not."
  (let (result)
    (catch 'done
      (while t
        (let ((next (text-property-search-forward
                     'agent-shell-ui-state nil
                     (lambda (_old-val new-val)
                       (and new-val (map-elt new-val :navigatable)))
                     t)))
          (unless next (throw 'done nil))
          (let ((beg (prop-match-beginning next)))
            (unless (invisible-p beg)
              (setq result beg)
              (throw 'done nil))))))
    result))

(defun agent-shell-ui--previous-visible-navigatable ()
  "From point, return the start of the previous visible navigatable block, or nil.
Skips blocks hidden inside a collapsed group (see
`agent-shell-ui--next-visible-navigatable')."
  (let (result)
    (catch 'done
      (while t
        (let ((prev (text-property-search-backward
                     'agent-shell-ui-state nil
                     (lambda (_old-val new-val)
                       (and new-val (map-elt new-val :navigatable)))
                     t)))
          (unless prev (throw 'done nil))
          (let ((beg (prop-match-beginning prev)))
            (unless (invisible-p beg)
              (setq result beg)
              (throw 'done nil))))))
    result))

(defun agent-shell-ui-forward-block ()
  "Jump to the next block."
  (declare (modes agent-shell-ui-mode))
  (interactive)
  (when-let* ((start-point (point))
              (found (save-mark-and-excursion
                       ;; In navigatable block already
                       ;; move past it.
                       (when-let* ((state (get-text-property (point) 'agent-shell-ui-state))
                                   (block (agent-shell-ui--block-range :position (point))))
                         (goto-char (map-elt block :end)))
                       (agent-shell-ui--next-visible-navigatable))))
    (when found
      (deactivate-mark)
      (goto-char found)
      found)))

(defun agent-shell-ui-backward-block ()
  "Jump to the previous block.

When point is strictly inside a navigatable block, jump to that
block's beginning instead of the previous block."
  (declare (modes agent-shell-ui-mode))
  (interactive)
  (when-let* ((start-point (point))
              (found (save-mark-and-excursion
                       (let* ((state (get-text-property (point) 'agent-shell-ui-state))
                              (block (and state (agent-shell-ui--block-range :position (point))))
                              (block-start (and block (map-elt block :start))))
                         (if (and block-start
                                  (map-elt state :navigatable)
                                  (< block-start start-point))
                             block-start
                           (agent-shell-ui--previous-visible-navigatable))))))
    (when found
      (deactivate-mark)
      (goto-char found)
      found)))

(defun agent-shell--add-text-properties (string &rest properties)
  "Add text PROPERTIES to entire STRING and return the propertized string.
PROPERTIES should be a plist of property-value pairs."
  (let ((str (copy-sequence string))
        (len (length string)))
    (while properties
      (let ((prop (car properties))
            (value (cadr properties)))
        (if (memq prop '(face font-lock-face))
            ;; Merge face properties
            (let ((existing (get-text-property 0 prop str)))
              (put-text-property 0 len prop
                                 (if existing
                                     (list value existing)
                                   value)
                                 str))
          ;; Regular property replacement
          (put-text-property 0 len prop value str))
        (setq properties (cddr properties))))
    str))

(cl-defun agent-shell-ui-make-foldable-text (&key text hint)
  "Return TEXT propertized as acting when invoked at point.

Applies `agent-shell-ui-fragment-map', so TEXT folds its fragment when
invoked, along with the hand pointer that marks it as acting.

HINT is a verb describing the action, echoed when the cursor enters
TEXT.  For example, \"toggle\" echoes \"Press RET to toggle\" with the
default bindings."
  (apply #'agent-shell--add-text-properties
         text
         (append (list 'keymap agent-shell-ui-fragment-map)
                 (when hint
                   (list 'cursor-sensor-functions
                         (list (lambda (_window _old-pos sensor-action)
                                 (when (eq sensor-action 'entered)
                                   (agent-shell-ui--echo-action-hint hint))))))
                 (list 'pointer 'hand
                       'rear-nonsticky t))))

(defvar-local agent-shell-ui--isearch-opened-fragments nil
  "Qualified-ids of the fragments the ongoing search expanded.

Most recent first, groups included, for example:

  (\"ns-t2\" \"ns-grp\")

A child is pushed after the group it sits in, so collapsing in order
folds the child back before its group.
`agent-shell-ui--isearch-cleanup' does that when the search ends, so
searching leaves folds as it found them.")

(defun agent-shell-ui--isearch-filter-predicate (beg end)
  "Return non-nil when isearch should accept the match between BEG and END.

Honors `search-invisible', which `agent-shell-ui-mode' previously
overrode:

  nil            skip matches hidden inside collapsed fragments
  `open'         accept them, expanding the fragment on the way
  t              accept them, leaving the fragment collapsed

Lazy highlighting and match counting bind `search-invisible' to t or
`can-be-opened', never `open', so they count hidden matches without
unfolding anything.

Collapsed bodies hide text with the `invisible' text property, which
isearch can only skip, never open \(it opens overlays only), so this
stands in for `isearch-filter-visible'."
  (save-match-data
    (cond
     ((not search-invisible)
      (isearch-filter-visible beg end))
     ((eq search-invisible 'open)
      (agent-shell-ui--isearch-expand-fragment beg end)
      t)
     (t t))))

(defun agent-shell-ui--isearch-track-opened (qualified-id)
  "Record QUALIFIED-ID as expanded by the ongoing search."
  (unless (member qualified-id agent-shell-ui--isearch-opened-fragments)
    (push qualified-id agent-shell-ui--isearch-opened-fragments)))

(defun agent-shell-ui--isearch-expand-group (group-qualified-id)
  "Expand group GROUP-QUALIFIED-ID when it is currently collapsed.

Expanding a child on its own would clear the `invisible' property the
group laid over it, leaving the body on display under a header still
reading `▶', with the child's own label line still hidden.  Nil
GROUP-QUALIFIED-ID (an ungrouped fragment) is a no-op."
  ;; `--set-group-collapsed' leaves point on the header indicator it
  ;; rewrites, which would send the caller's toggle to the group.
  (save-mark-and-excursion
    (when-let* ((group-qualified-id)
                (header (agent-shell-ui--group-header-range group-qualified-id))
                (state (get-text-property (map-elt header :start)
                                          'agent-shell-ui-state))
                ((map-elt state :collapsed))
                (inhibit-read-only t)
                (buffer-undo-list t))
      (agent-shell-ui--isearch-track-opened group-qualified-id)
      (agent-shell-ui--set-group-collapsed
       :group-qualified-id group-qualified-id :collapsed nil))))

(defun agent-shell-ui--isearch-expand-fragment (beg end)
  "Expand the collapsed fragment hiding the isearch match between BEG and END.
Expands the owning group first, so the match arrives in view under its
own label rather than orphaned below a collapsed header.  Does nothing
when the match is fully visible."
  (when (text-property-not-all beg end 'invisible nil)
    (save-excursion
      (goto-char beg)
      (when-let* ((state (get-text-property (point) 'agent-shell-ui-state)))
        (agent-shell-ui--isearch-expand-group (map-elt state :group-id))
        (when-let* ((qualified-id (map-elt state :qualified-id))
                    ((map-elt state :collapsed)))
          (agent-shell-ui--isearch-track-opened qualified-id)
          (agent-shell-ui--toggle-fragment-at-point))))))

(defun agent-shell-ui--isearch-fragments-at-point ()
  "Return qualified-ids of the fragment point sits in and its owning group.

Also looks at the char before point, so a match ending on a fragment's
last char still counts as landing in that fragment.  For example:

  (\"ns-t2\" \"ns-grp\")"
  (when-let* ((state (or (get-text-property (point) 'agent-shell-ui-state)
                         (unless (bobp)
                           (get-text-property (1- (point))
                                              'agent-shell-ui-state)))))
    (seq-remove #'null (list (map-elt state :qualified-id)
                             (map-elt state :group-id)))))

(defun agent-shell-ui--isearch-cleanup ()
  "Collapse the fragments the search expanded, minus where point landed.

Runs from `isearch-mode-end-hook'.  Only fragments isearch itself
expanded are collapsed again, so anything unfolded by hand during the
search stays open.  The fragment point landed on is kept, as is its
group, which would otherwise fold the match back out of sight.  Quitting
with \\[isearch-abort] restores point before this runs, so in that case
every fragment isearch opened folds back."
  (let ((landed-on (agent-shell-ui--isearch-fragments-at-point)))
    (dolist (qualified-id agent-shell-ui--isearch-opened-fragments)
      (unless (member qualified-id landed-on)
        (agent-shell-ui--collapse-expanded-fragment qualified-id))))
  (setq agent-shell-ui--isearch-opened-fragments nil))

(defvar agent-shell-ui-mode-map
  (let ((map (make-sparse-keymap)))
    map)
  "Keymap for `agent-shell-ui-mode'.")

;;;###autoload
(define-minor-mode agent-shell-ui-mode
  "Minor mode for SUI block navigation."
  :lighter " SUI"
  :interactive (agent-shell-mode agent-shell-viewport-view-mode)
  :keymap agent-shell-ui-mode-map
  (if agent-shell-ui-mode
      (progn
        (cursor-sensor-mode 1)
        ;; Collapsed bodies use the `invisible' text property, which
        ;; isearch can't open on its own.  The predicate honors
        ;; `search-invisible' and expands fragments as matches are
        ;; visited, while the end hook folds them back.
        (setq-local isearch-filter-predicate #'agent-shell-ui--isearch-filter-predicate)
        (add-hook 'isearch-mode-end-hook #'agent-shell-ui--isearch-cleanup nil 'local))
    (cursor-sensor-mode -1)
    (kill-local-variable 'isearch-filter-predicate)
    (remove-hook 'isearch-mode-end-hook #'agent-shell-ui--isearch-cleanup 'local)))

(provide 'agent-shell-ui)

;;; agent-shell-ui.el ends here
