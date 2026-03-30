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

(defvar agent-shell--state)
(defvar agent-shell-mode)
(declare-function agent-shell--state "agent-shell")

(defcustom agent-shell-show-usage-at-turn-end nil
  "Whether to display usage information when agent turn ends.

When non-nil, displays a formatted box showing token counts,
context window usage, and cost information after each agent response."
  :type 'boolean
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

(defun agent-shell--usage-alist-set (usage-state key value)
  "Set KEY to VALUE in USAGE-STATE and return the updated alist."
  (setf (alist-get key usage-state nil nil #'eq) value)
  usage-state)

(cl-defun agent-shell--save-usage (&key state acp-usage acp-meta)
  "Update usage STATE from PromptResponse ACP-USAGE field.
Extracts cumulative token counts from the response."
  (let ((usage-state (map-elt state :usage)))
    (when-let ((total (map-elt acp-usage 'totalTokens)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :total-tokens total)))
    (when-let ((input (map-elt acp-usage 'inputTokens)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :input-tokens input)))
    (when-let ((output (map-elt acp-usage 'outputTokens)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :output-tokens output)))
    (when-let ((thought (map-elt acp-usage 'thoughtTokens)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :thought-tokens thought)))
    (when-let ((cached-read (map-elt acp-usage 'cachedReadTokens)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :cached-read-tokens cached-read)))
    (when-let ((cached-write (map-elt acp-usage 'cachedWriteTokens)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :cached-write-tokens cached-write)))
    (when-let ((rate-limits (agent-shell--extract-rate-limits acp-meta)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :rate-limits rate-limits)))
    (map-put! state :usage usage-state)))

(cl-defun agent-shell--update-usage-from-notification (&key state acp-update)
  "Update usage STATE from session/update ACP-UPDATE.
Extracts context window and cost information from usage_update notification."
  (let ((usage-state (map-elt state :usage)))
    (when-let ((used (map-elt acp-update 'used)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :context-used used)))
    (when-let ((size (map-elt acp-update 'size)))
      (setq usage-state (agent-shell--usage-alist-set usage-state :context-size size)))
    (when-let ((cost (map-elt acp-update 'cost)))
      (when-let ((amount (map-elt cost 'amount)))
        (setq usage-state (agent-shell--usage-alist-set usage-state :cost-amount amount)))
      (when-let ((currency (map-elt cost 'currency)))
        (setq usage-state (agent-shell--usage-alist-set usage-state :cost-currency currency))))
    (when-let ((rate-limits (agent-shell--extract-rate-limits (map-elt acp-update '_meta))))
      (setq usage-state (agent-shell--usage-alist-set usage-state :rate-limits rate-limits)))
    (map-put! state :usage usage-state)))

(defun agent-shell--extract-rate-limits (meta)
  "Extract rate limits from META."
  (when-let ((rate-limits (and meta (map-elt meta 'codexAcpRateLimits))))
    (delq nil
          (list
           (agent-shell--rate-limit-entry
            :window (map-elt rate-limits 'primary)
            :fallback-label "5h")
           (agent-shell--rate-limit-entry
            :window (map-elt rate-limits 'secondary)
            :fallback-label "Weekly")))))

(cl-defun agent-shell--rate-limit-entry (&key window fallback-label)
  "Build a display entry from rate limit WINDOW using FALLBACK-LABEL."
  (when window
    (list
     (cons :label
           (agent-shell--rate-limit-label
            (map-elt window 'windowMinutes)
            fallback-label))
     (cons :remaining-percent
           (max 0.0 (- 100.0 (or (map-elt window 'usedPercent) 0.0))))
     (cons :resets-at
           (agent-shell--rate-limit-reset-label (map-elt window 'resetsAt))))))

(defun agent-shell--rate-limit-label (window-minutes fallback-label)
  "Return a display label for WINDOW-MINUTES or FALLBACK-LABEL."
  (cond
   ((null window-minutes) fallback-label)
   ((= window-minutes 10080) "Weekly")
   ((and (> window-minutes 0) (= (% window-minutes 60) 0))
    (format "%dh" (/ window-minutes 60)))
   (t (format "%dm" window-minutes))))

(defun agent-shell--rate-limit-reset-label (resets-at)
  "Format RESETS-AT epoch seconds for display."
  (when resets-at
    (let* ((reset-time (seconds-to-time resets-at))
           (now (current-time))
           (same-day (string=
                      (format-time-string "%Y-%m-%d" reset-time)
                      (format-time-string "%Y-%m-%d" now))))
      (format-time-string (if same-day "%-I:%M %p" "%b %-d") reset-time))))

(defun agent-shell--format-rate-limits (usage &optional multiline)
  "Format rate limit rows from USAGE.
When MULTILINE is non-nil, returns multiple indented lines."
  (when-let ((limits (map-elt usage :rate-limits)))
    (let ((rows
           (mapcar
            (lambda (limit)
              (format "%s %s%% left%s"
                      (map-elt limit :label)
                      (format "%.0f" (or (map-elt limit :remaining-percent) 0.0))
                      (if-let ((resets-at (map-elt limit :resets-at)))
                          (format " · %s" resets-at)
                        "")))
            limits)))
      (if multiline
          (concat
           "\n"
           (propertize "  Limits: "
                       'face 'font-lock-comment-face
                       'font-lock-face 'font-lock-comment-face)
           (car rows)
           (mapconcat
            (lambda (row)
              (concat "\n"
                      (propertize "          "
                                  'face 'font-lock-comment-face
                                  'font-lock-face 'font-lock-comment-face)
                      row))
            (cdr rows)
            ""))
        (concat
         " "
         (propertize "Limits: "
                     'face 'font-lock-comment-face
                     'font-lock-face 'font-lock-comment-face)
         (string-join rows " · "))))))

(defun agent-shell--format-number-compact (num)
  "Format NUM compactly with k/m/b suffixes."
  (cond
   ((>= num 1000000000) (format "%.0fb" (/ num 1000000000.0)))
   ((>= num 1000000) (format "%.0fm" (/ num 1000000.0)))
   ((>= num 1000) (format "%.0fk" (/ num 1000.0)))
   (t (format "%d" num))))

(defun agent-shell--usage-has-data-p (usage)
  "Return non-nil if USAGE contains meaningful data.
Checks if any token counts or context size are non-zero."
  (or (> (or (map-elt usage :total-tokens) 0) 0)
      (> (or (map-elt usage :context-size) 0) 0)))

(defun agent-shell-show-usage ()
  "Display current session usage information in the minibuffer.
This is a stub UI function for testing usage tracking before implementing
a more polished presentation method."
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (error "Not in an agent-shell buffer"))
  (unless (agent-shell--usage-has-data-p (map-elt agent-shell--state :usage))
    (error "Usage not available"))
  (message "\n%s\n" (agent-shell--format-usage (map-elt agent-shell--state :usage) t)))

(defun agent-shell--format-usage (usage &optional multiline)
  "Format USAGE data as a display string.
USAGE should be an alist/plist with keys for token counts, context, and cost.
When MULTILINE is non-nil, format as right-aligned labeled rows."
  (let ((tokens
         (string-join
          (delq nil
                (list
                 (when (> (or (map-elt usage :input-tokens) 0) 0)
                   (format "%s in" (agent-shell--format-number-compact
                                    (map-elt usage :input-tokens))))
                 (when (> (or (map-elt usage :output-tokens) 0) 0)
                   (format "%s out" (agent-shell--format-number-compact
                                     (map-elt usage :output-tokens))))
                 (when (and (map-elt usage :thought-tokens)
                            (> (map-elt usage :thought-tokens) 0))
                   (format "%s thought" (agent-shell--format-number-compact
                                         (map-elt usage :thought-tokens))))
                 (when (and (map-elt usage :cached-read-tokens)
                            (> (map-elt usage :cached-read-tokens) 0))
                   (format "%s cached" (agent-shell--format-number-compact
                                        (map-elt usage :cached-read-tokens))))))
          " · "))
        (context
         (concat
          (if (> (or (map-elt usage :context-used) 0) 0)
              (agent-shell--format-number-compact (or (map-elt usage :context-used) 0))
            "0")
          "/"
          (if (> (or (map-elt usage :context-size) 0) 0)
              (agent-shell--format-number-compact (or (map-elt usage :context-size) 0))
            "?")
          (if (and (map-elt usage :context-size)
                   (> (map-elt usage :context-size) 0))
              (format " (%.1f%%)" (* 100.0 (/ (float (or (map-elt usage :context-used) 0))
                                              (map-elt usage :context-size))))
            "")))
        (total
         (let ((n (or (map-elt usage :total-tokens) 0)))
           (if (> n 0)
               (format " (%s total)" (agent-shell--format-number-compact n))
             "")))
        (cost
         (concat
          (if (map-elt usage :cost-currency)
              (map-elt usage :cost-currency)
            "$")
          (if (and (map-elt usage :cost-amount) (> (map-elt usage :cost-amount) 0))
              (format "%.2f" (map-elt usage :cost-amount))
            "0.00")))
        (rate-limits (agent-shell--format-rate-limits usage multiline)))
    (if multiline
        (concat
         (propertize " Context: "
                     'face 'font-lock-comment-face
                     'font-lock-face 'font-lock-comment-face)
         context "\n"
         (propertize "  Tokens: "
                     'face 'font-lock-comment-face
                     'font-lock-face 'font-lock-comment-face)
         tokens total "\n"
         (propertize "    Cost: "
                     'face 'font-lock-comment-face
                     'font-lock-face 'font-lock-comment-face)
         cost
         rate-limits)
      (concat
       (propertize "Context: "
                   'face 'font-lock-comment-face
                   'font-lock-face 'font-lock-comment-face)
       context " "
       (propertize "Tokens: "
                   'face 'font-lock-comment-face
                   'font-lock-face 'font-lock-comment-face)
       tokens total " "
       (propertize "Cost: "
                   'face 'font-lock-comment-face
                   'font-lock-face 'font-lock-comment-face)
       cost
       rate-limits))))

(defun agent-shell--context-usage-face (percentage)
  "Return the face for context usage at PERCENTAGE.
Green for normal, yellow for warning, red for critical."
  (cond
   ((>= percentage 85) 'error)
   ((>= percentage 60) 'warning)
   (t 'success)))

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

(provide 'agent-shell-usage)
;;; agent-shell-usage.el ends here
