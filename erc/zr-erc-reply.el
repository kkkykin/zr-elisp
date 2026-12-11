;;; zr-erc-reply.el --- IRCv3 replies for ERC -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; Keywords: comm

;;; Commentary:

;; (require 'zr-erc-reply)
;; (add-to-list 'erc-modules 'zr-reply)
;; (erc-update-modules)
;;
;; Or use M-x erc-zr-reply-mode, including on existing connections.
;; Write a reply in ERC's input area, then put point on the original
;; message and use M-x zr-erc-reply or M-RET to send it.  Input is literal
;; text, including a leading slash.  An active region is quoted after the
;; draft; customize `zr-erc-reply-region-quote' to replace a placeholder
;; instead, or disable quoting.  With zr-multiline, M-RET in the input
;; area opens its editor.  C-x C-s returns the draft before choosing a reply.
;; Replies are marked in the right fringe, or with ↪ at the end of the first
;; line if the right fringe is hidden.  Put point on a reply to highlight the
;; original or see a short excerpt when it is offscreen.  Customize
;; `zr-erc-reply-context-when-offscreen' to choose where it appears.
;; Use M-x zr-erc-reply-jump anywhere in a reply to visit the original.
;; `zr-erc-common' binds M-RET to its shared context action.  This module
;; registers the history reply handler while enabled.
;;
;; Implements https://ircv3.net/specs/client-tags/reply using +reply and
;; server-provided msgid tags; also accepts +draft/reply from bridges.
;; Customize `zr-erc-message-tag-send-remap' to change the outgoing tag name.
;; Capability discovery runs after login,
;; independently of ERC's SASL handshake.  With echo-message, outgoing
;; messages are displayed when echoed by the server, so they too have
;; IDs.  Without it, incoming messages can still be replied to.
;; References resolve within the current conversation's retained text.
;; When the original is missing, show its saved excerpt or message ID.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'erc)
(require 'erc-common)
(require 'zr-erc-common)

(defgroup zr-erc-reply nil
  "IRCv3 replies for ERC."
  :group 'erc
  :prefix "zr-erc-reply-")

(defcustom zr-erc-reply-region-quote 'append
  "How to include an active region in the reply body.
Use `append' to add a Markdown blockquote after the input draft, or nil
to leave the draft unchanged.  A nonempty string replaces every literal,
case-sensitive occurrence of that placeholder in the draft with the quote.
Put the placeholder on its own line for Markdown blockquote formatting.
If the placeholder is absent, append the quote instead.
Without an active, nonempty region, the draft is unchanged."
  :type '(choice (const :tag "Append quote" append)
                 (string :tag "Replace placeholder")
                 (const :tag "Off" nil))
  :group 'zr-erc-reply)

(defcustom zr-erc-reply-context-when-offscreen t
  "Where to show the original message when it is outside the window.
Use t for the echo area, `overlay' for the top of the selected window,
or nil to hide offscreen context.  A visible original is highlighted."
  :type '(choice (const :tag "Echo area" t)
                 (const :tag "Window overlay" overlay)
                 (const :tag "Off" nil))
  :group 'zr-erc-reply)

(defvar erc-zr-reply-mode)
(defvar erc-message-parsed nil)
(defvar erc-server-CAP-functions nil)
(defvar zr-erc-reply--cap-hook nil)
(defvar zr-erc-reply--installed nil)
(defvar zr-erc-reply--outgoing nil
  "Dynamically bound (TARGET . MSGID) while sending a reply.")
(defvar zr-erc-reply-preview-functions nil
  "Functions to format the original message's offscreen excerpt.
Called with the saved summary in the conversation buffer.  The first
non-nil return value is used as the excerpt.")
(defvar zr-erc-reply--context-timer nil)
(defvar zr-erc-reply--context-overlay nil)
(defvar zr-erc-reply--preview-overlay nil)
(defvar zr-erc-reply--context-echo nil)
(defvar-local zr-erc-reply--caps nil)
(defvar-local zr-erc-reply--pending nil)
(defvar-local zr-erc-reply--offered nil)

(cl-defmethod erc--parse-message-tags :around
  (string &context (zr-erc-reply--installed (eql t)))
  "Parse STRING in ERC's modern tag format when replies are enabled."
  (if (eq erc-tags-format 'legacy)
      (cl-call-next-method)
    (mapcar (lambda (pair) (cons (intern (car pair)) (cdr pair)))
            (zr-erc-parse-tags string))))

(defun zr-erc-reply--cap-p (name)
  "Return non-nil if NAME is acknowledged on this connection."
  (erc-with-server-buffer (member name zr-erc-reply--caps)))

(defun zr-erc-reply--servers ()
  "Return live ERC server buffers."
  (erc-buffer-list
   (lambda ()
     (and (eq (current-buffer) (erc-server-buffer))
          (erc-server-process-alive)))))

(defun zr-erc-reply--request (cap)
  "Request CAP once in the current server buffer."
  (unless (member cap zr-erc-reply--pending)
    (push cap zr-erc-reply--pending)
    (erc-server-send (concat "CAP REQ :" cap) t)))

(defun zr-erc-reply--negotiate (&rest _)
  "Discover capabilities after registration, without holding up SASL."
  (when erc-zr-reply-mode
    (setq zr-erc-reply--offered nil)
    (erc-server-send "CAP LS 302" t)))

(defun zr-erc-reply--request-offered ()
  "Request advertised reply capabilities in dependency order."
  (dolist (cap '("message-tags" "echo-message"))
    (when (and (member cap zr-erc-reply--offered)
               (not (member cap zr-erc-reply--caps))
               (or (equal cap "message-tags")
                   (member "message-tags" zr-erc-reply--caps)))
      (zr-erc-reply--request cap))))

(defun zr-erc-reply--release ()
  "Release capabilities acquired by this module on this connection."
  (dolist (cap '("echo-message" "message-tags"))
    (when (or (member cap zr-erc-reply--caps)
              (member cap zr-erc-reply--pending))
      (zr-erc-reply--request (concat "-" cap)))))

(defun zr-erc-reply--cap (_process parsed)
  "Observe CAP replies in PARSED without consuming other modules' hooks."
  (let* ((args (erc-response.command-args parsed))
         (subcommand (nth 1 args))
         (caps (split-string (erc-response.contents parsed) " " t)))
    (pcase subcommand
      ((or "LS" "NEW")
       (when erc-zr-reply-mode
         (dolist (cap caps)
           (cl-pushnew (car (split-string cap "=")) zr-erc-reply--offered
                       :test #'equal))
         (unless (equal (nth 2 args) "*")
           (zr-erc-reply--request-offered))))
      ((or "ACK" "NAK" "DEL")
       (dolist (cap caps)
         (let* ((remove (or (equal subcommand "DEL")
                            (string-prefix-p "-" cap)))
                (name (car (split-string (string-remove-prefix "-" cap)
                                         "="))))
           (when (member name '("message-tags" "echo-message"))
             (setq zr-erc-reply--pending
                   (delete cap zr-erc-reply--pending))
             (cond
              ((equal subcommand "NAK") nil)
              (remove
               (setq zr-erc-reply--caps (delete name zr-erc-reply--caps))
               (when (equal subcommand "DEL")
                 (setq zr-erc-reply--offered
                       (delete name zr-erc-reply--offered))))
              (t (cl-pushnew name zr-erc-reply--caps :test #'equal))))))
       (if erc-zr-reply-mode
           (when (and (equal subcommand "ACK") (member "message-tags" caps))
             (zr-erc-reply--request-offered))
         (when (equal subcommand "ACK") (zr-erc-reply--release))
         (zr-erc-reply--maybe-uninstall)))))
  nil)

(defun zr-erc-reply--reset (&rest _)
  "Discard capability state for a closed or newly opened connection."
  (setq zr-erc-reply--caps nil
        zr-erc-reply--pending nil
        zr-erc-reply--offered nil)
  (zr-erc-reply--maybe-uninstall))

(defun zr-erc-reply--suppress-input-echo (input)
  "Leave local display of INPUT to the server when an echo is due."
  (when (and (erc-input-insertp input) (zr-erc-reply--cap-p "echo-message"))
    (setf (erc-input-insertp input) nil)))

(defun zr-erc-reply--suppress-command-echo (_string)
  "Skip local display of slash-command chat when an echo is due."
  (when (and (null erc-message-parsed)
             (or (erc--check-msg-prop
                  'erc--msg '(input-chan-privmsg input-query-privmsg
                              input-chan-notice input-query-notice statusmsg-input
                              ctcp-action-input ctcp-action-statusmsg-input))
                 (erc--check-msg-prop 'erc--ctcp 'ACTION))
             (zr-erc-reply--cap-p "echo-message"))
    (setq erc-insert-this nil)))

(defun zr-erc-reply--tag-message (string)
  "Add the selected reply tag to a matching outgoing STRING."
  (save-match-data
    (if (and (string-match "\\`\\(@[^ ]+ \\)?PRIVMSG \\([^ ]+\\) :" string)
             (equal (erc-downcase (match-string 2 string))
                    (erc-downcase (car zr-erc-reply--outgoing))))
        (progn
          (unless (zr-erc-reply--cap-p "message-tags")
            (user-error "This server has not acknowledged message-tags"))
          (let ((tag (concat (zr-erc-message-tag-name "+reply") "="
                             (zr-erc-tag-escape (cdr zr-erc-reply--outgoing)))))
            (if (string-prefix-p "@" string)
                (concat "@" tag ";" (substring string 1))
              (concat "@" tag " " string))))
      string)))

(cl-defmethod erc--server-send :around
  (string force target &context (zr-erc-reply--outgoing cons))
  "Send STRING with the active reply tag through ERC's queue."
  (cl-call-next-method (zr-erc-reply--tag-message string) force target))

(defun zr-erc-reply--find (id)
  "Find ID in the current conversation, even outside a narrowed region."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (or (text-property-search-forward
                             'zr-erc-reply-msgid id t)
                            (text-property-search-forward
                             'zr-erc-reply-ids id #'member))))
        (prop-match-beginning match)))))

(defun zr-erc-reply--summary (parsed)
  "Return a short, single-line, control-free summary of PARSED.
Retain the original context on the nickname for display rules."
  (truncate-string-to-width
   (replace-regexp-in-string
    "[[:cntrl:]]" " "
    (concat (propertize
             (car (erc-parse-user (erc-response.sender parsed)))
             'zr-erc-reply-speaker-context
             (zr-erc-context
              parsed
              (buffer-substring-no-properties (point-min) (point-max)))) ": "
            (erc-response.contents parsed)))
   72 nil nil "…"))

(defun zr-erc-reply--visit (id)
  "Visit ID in this buffer or explain why it cannot be found."
  (if-let* ((pos (zr-erc-reply--find id)))
      (progn (push-mark) (widen) (goto-char pos))
    (user-error "Original message is no longer in this buffer: %s" id)))

(defun zr-erc-reply--summary-at (position)
  "Return the summary at POSITION in the full conversation."
  (when position
    (save-restriction
      (widen)
      (get-text-property position 'zr-erc-reply-summary))))

(defun zr-erc-reply--mark (parent)
  "Mark the narrowed message as a reply to PARENT."
  (add-text-properties
   (point-min) (point-max)
   (list 'zr-erc-reply-parent parent
         'zr-erc-reply-reference
         (zr-erc-reply--summary-at (zr-erc-reply--find parent))
         'rear-nonsticky t))
  (let* ((end (save-excursion (goto-char (point-min)) (pos-eol)))
         ;; Anchor on the newline so ERC's speaker-width measurement
         ;; never includes the text fallback.
         (indicator (make-overlay end (1+ end) nil t)))
    (overlay-put indicator 'zr-erc-reply-indicator t)
    (overlay-put indicator 'evaporate t)
    (overlay-put indicator 'before-string
                 (propertize " ↪" 'face 'shadow
                             'display '((when (> (cadr (window-fringes (get-buffer-window))) 0)
                                          right-fringe left-triangle shadow))
                             'help-echo "Visit original with M-x zr-erc-reply-jump"))))

(defun zr-erc-reply--remember ()
  "Retain reply metadata after formatting, even when ERC discards PARSED."
  (when (and erc-zr-reply-mode (erc-response-p erc-message-parsed)
             (member (erc-response.command erc-message-parsed)
                     '("PRIVMSG" "NOTICE")))
    (let ((tags (zr-erc-message-tags erc-message-parsed)))
      (add-text-properties
       (point-min) (point-max)
       (list 'zr-erc-reply-msgid (cdr (assoc "msgid" tags))
             'zr-erc-reply-ids (zr-erc-message-ids erc-message-parsed)
             'zr-erc-reply-summary (zr-erc-reply--summary erc-message-parsed)
             'rear-nonsticky t))
      (when-let* ((parent (cdr (assoc "+reply" tags))))
        (zr-erc-reply--mark parent)))))

(defun zr-erc-reply--remember-outgoing ()
  "Mark a locally displayed reply when echo-message is unavailable."
  (when zr-erc-reply--outgoing
    (zr-erc-reply--mark (cdr zr-erc-reply--outgoing))))

(defun zr-erc-reply--preview (position &optional original)
  "Return the original message's excerpt for the reply at POSITION.
Use ORIGINAL, its current buffer position, if available."
  (if-let* ((summary (or (zr-erc-reply--summary-at original)
                        (get-text-property position 'zr-erc-reply-reference))))
      (or (run-hook-with-args-until-success 'zr-erc-reply-preview-functions summary)
          (substring-no-properties summary))
    (concat "Original unavailable: "
            (truncate-string-to-width
             (replace-regexp-in-string
              "[[:cntrl:]]" " " (get-text-property position 'zr-erc-reply-parent))
             40 nil nil "…"))))

(defun zr-erc-reply--clear-preview-overlay ()
  "Remove the window overlay showing an offscreen original."
  (when zr-erc-reply--preview-overlay
    (delete-overlay zr-erc-reply--preview-overlay)
    (setq zr-erc-reply--preview-overlay nil)
    (remove-hook 'pre-command-hook #'zr-erc-reply--clear-preview-overlay)))

(defun zr-erc-reply--show-preview-overlay (window text)
  "Show TEXT at the top of WINDOW until the next command."
  (let* ((start (min (point-max) (max (point-min) (window-start window))))
         (end (save-excursion (goto-char start) (pos-eol)))
         (text (propertize
                (truncate-string-to-width
                 (replace-regexp-in-string "[[:cntrl:]]" " " text)
                 (max 0 (1- (window-body-width window))) nil nil "…")
                'face 'tooltip)))
    ;; Keep the reply visible if point is on the first line of the window.
    (if (or (= start end) (<= start (window-point window) end))
        (progn
          (setq zr-erc-reply--preview-overlay (make-overlay start start))
          (overlay-put zr-erc-reply--preview-overlay 'before-string (concat text "\n")))
      (setq zr-erc-reply--preview-overlay (make-overlay start end))
      (overlay-put zr-erc-reply--preview-overlay 'display text))
    (overlay-put zr-erc-reply--preview-overlay 'window window)
    (overlay-put zr-erc-reply--preview-overlay 'priority 1000)
    (overlay-put zr-erc-reply--preview-overlay 'line-prefix "")
    (overlay-put zr-erc-reply--preview-overlay 'wrap-prefix "")
    (add-hook 'pre-command-hook #'zr-erc-reply--clear-preview-overlay)))

(defun zr-erc-reply--clear-context ()
  "Remove the original-message highlight and any preview still displayed."
  (zr-erc-reply--clear-preview-overlay)
  (when zr-erc-reply--context-overlay
    (delete-overlay zr-erc-reply--context-overlay))
  (when (and zr-erc-reply--context-echo
             (equal (current-message) zr-erc-reply--context-echo))
    (message nil))
  (setq zr-erc-reply--context-echo nil))

(defun zr-erc-reply--show-context ()
  "Show the original of the reply at point in the selected ERC window."
  (zr-erc-reply--clear-context)
  (let ((window (selected-window)))
    (with-current-buffer (window-buffer window)
      (when-let* ((erc-zr-reply-mode)
                  ((derived-mode-p 'erc-mode))
                  ((not (active-minibuffer-window)))
                  (position (window-point window))
                  (parent (get-text-property position 'zr-erc-reply-parent)))
        (let ((original (zr-erc-reply--find parent)))
          (cond
           ((and original (<= (point-min) original)
                 (pos-visible-in-window-p original window t))
            (unless zr-erc-reply--context-overlay
              (setq zr-erc-reply--context-overlay (make-overlay original original))
              (overlay-put zr-erc-reply--context-overlay 'face 'highlight))
            (overlay-put zr-erc-reply--context-overlay 'window window)
            (move-overlay zr-erc-reply--context-overlay original
                          (save-excursion (goto-char original) (pos-eol))
                          (current-buffer)))
           ((eq zr-erc-reply-context-when-offscreen 'overlay)
            (zr-erc-reply--show-preview-overlay
             window (concat "↪ " (zr-erc-reply--preview position original))))
           ((and zr-erc-reply-context-when-offscreen (null (current-message)))
            (let ((message-log-max nil))
              (setq zr-erc-reply--context-echo
                    (minibuffer-message "↪ %s" (zr-erc-reply--preview position original)))))))))))

(defun zr-erc-reply--quote-region (text region)
  "Include REGION as a Markdown blockquote in draft TEXT, when configured."
  (if (and zr-erc-reply-region-quote region)
      (let ((quote (concat "> " (string-replace "\n" "\n> " region))))
        (when (and (stringp zr-erc-reply-region-quote)
                   (string-empty-p zr-erc-reply-region-quote))
          (user-error "Reply quote placeholder must not be empty"))
        (if (and (stringp zr-erc-reply-region-quote)
                 (string-search zr-erc-reply-region-quote text))
            (string-replace zr-erc-reply-region-quote quote text)
          (concat text
                  (unless (or (string-empty-p text) (string-suffix-p "\n" text))
                    "\n")
                  quote)))
    text))

;;;###autoload
(defun zr-erc-reply ()
  "Send ERC's input draft as a reply to the message at point.
Write the reply first, then move point to its original message and invoke
this command.  The body is literal text, including a leading slash.
An active region becomes a Markdown blockquote according to
`zr-erc-reply-region-quote'.  A region alone can form the reply body.
Each line references the same original message.  With zr-multiline, keep
multiline replies in one batch.  Retain the draft if sending fails or quits."
  (interactive)
  (let* ((region (when (and (use-region-p)
                           (< (region-beginning) (region-end)))
                  (buffer-substring-no-properties
                   (region-beginning) (region-end))))
         ;; At the region's end, point is outside the selected text.
         (position (if (and region (= (point) (region-end)))
                       (1- (point))
                     (point))))
    (zr-erc-reply--check position)
    (save-restriction
      (widen)
      (let* ((draft (buffer-substring erc-input-marker (erc-end-of-input-line)))
             (text (zr-erc-reply--quote-region draft region))
             completed
             (zr-erc-reply--outgoing
              (cons (erc-default-target)
                    (get-text-property position 'zr-erc-reply-msgid)))
             ;; A reply body is text, never an ERC slash command.
             (erc-command-regexp "\\`\\b\\B")
             (erc-accidental-paste-threshold-seconds nil)
             (erc-send-completed-hook
              (cons (lambda (_text) (setq completed t)) erc-send-completed-hook)))
        (when (string-blank-p text) (user-error "Reply is empty"))
        (save-excursion
          (goto-char (point-max))
          (unwind-protect
              (progn
                (unless (equal text draft)
                  (let ((inhibit-read-only t))
                    (delete-region erc-input-marker (erc-end-of-input-line))
                    (insert text)))
                (erc-send-current-line))
            ;; A completion hook can fail after the message was sent.
            (unless completed
              (let ((inhibit-read-only t))
                (delete-region erc-input-marker (erc-end-of-input-line))
                (goto-char erc-input-marker)
                (insert draft)))))))))

(defun zr-erc-reply--reply-at-point ()
  "Handle message history as a reply action when the reply module is enabled."
  (when (and erc-zr-reply-mode (derived-mode-p 'erc-mode)
             (markerp erc-insert-marker)
             (eq (marker-buffer erc-insert-marker) (current-buffer))
             (< (point) erc-insert-marker))
    (call-interactively #'zr-erc-reply)
    t))

(defun zr-erc-reply--check (position)
  "Check that POSITION and this connection allow replying."
  (unless (and erc-zr-reply-mode (derived-mode-p 'erc-mode))
    (user-error "Enable erc-zr-reply-mode in ERC first"))
  (unless (and (erc-server-process-alive) (erc-default-target))
    (user-error "Reply requires a connected conversation buffer"))
  (unless (zr-erc-reply--cap-p "message-tags")
    (user-error "This server has not acknowledged message-tags"))
  (unless (and (< position erc-insert-marker)
               (get-text-property position 'zr-erc-reply-msgid))
    (user-error "No server message ID at point")))

;;;###autoload
(defun zr-erc-reply-jump ()
  "Jump from the reply at point to its original message."
  (interactive)
  (if-let* ((id (get-text-property (point) 'zr-erc-reply-parent)))
      (zr-erc-reply--visit id)
    (user-error "No reply at point")))

(defconst zr-erc-reply--hooks
  '((erc-after-connect zr-erc-reply--negotiate 0)
    (erc--server-post-connect-hook zr-erc-reply--reset 0)
    (erc-disconnected-hook zr-erc-reply--reset 0)
    (erc-pre-send-functions zr-erc-reply--suppress-input-echo -90)
    (erc-insert-pre-hook zr-erc-reply--suppress-command-echo -90)
    (erc-insert-post-hook zr-erc-reply--remember 90)
    (erc-send-post-hook zr-erc-reply--remember-outgoing 90)))

(defun zr-erc-reply--install ()
  "Install transport and display integration exactly once."
  (unless zr-erc-reply--installed
    (setq zr-erc-reply--installed t
          zr-erc-reply--cap-hook (or (erc-get-hook "CAP")
                                     'erc-server-CAP-functions))
    (puthash "CAP" zr-erc-reply--cap-hook erc-server-responses)
    (add-hook zr-erc-reply--cap-hook #'zr-erc-reply--cap)
    (pcase-dolist (`(,hook ,function ,depth) zr-erc-reply--hooks)
      (add-hook hook function depth))))

(defun zr-erc-reply--maybe-uninstall ()
  "Remove integration after capability shutdown has completed.
Keep echo suppression until the server acknowledges shutdown, so
in-flight echoes cannot create duplicate messages when disabling."
  (when (and zr-erc-reply--installed (not erc-zr-reply-mode)
             (not (cl-some
                   (lambda (buffer)
                     (with-current-buffer buffer
                       (or zr-erc-reply--caps zr-erc-reply--pending)))
                   (zr-erc-reply--servers))))
    (remove-hook zr-erc-reply--cap-hook #'zr-erc-reply--cap)
    (when (and (eq zr-erc-reply--cap-hook 'erc-server-CAP-functions)
               (null (default-value 'erc-server-CAP-functions))
               (not (cl-some
                     (lambda (buffer)
                       (buffer-local-value 'erc-server-CAP-functions buffer))
                     (zr-erc-reply--servers))))
      (remhash "CAP" erc-server-responses))
    (pcase-dolist (`(,hook ,function ,_depth) zr-erc-reply--hooks)
      (remove-hook hook function))
    (setq zr-erc-reply--installed nil)))

;;;###autoload (autoload 'erc-zr-reply-mode "zr-erc-reply" nil t)
(define-erc-module zr-reply nil
  "Send IRCv3 replies and navigate their original messages."
  ((add-hook 'zr-erc-context-action-functions #'zr-erc-reply--reply-at-point 90)
   (zr-erc-reply--install)
   (unless zr-erc-reply--context-timer
     (setq zr-erc-reply--context-timer
           (run-with-idle-timer 0.125 t #'zr-erc-reply--show-context)))
   (dolist (buffer (zr-erc-reply--servers))
     (with-current-buffer buffer
       (when erc-server-connected (zr-erc-reply--negotiate)))))
  ((remove-hook 'zr-erc-context-action-functions #'zr-erc-reply--reply-at-point)
   (when zr-erc-reply--context-timer
     (cancel-timer zr-erc-reply--context-timer)
     (setq zr-erc-reply--context-timer nil))
   (zr-erc-reply--clear-context)
   (setq zr-erc-reply--context-overlay nil)
   (dolist (buffer (zr-erc-reply--servers))
     (with-current-buffer buffer (zr-erc-reply--release)))
   (zr-erc-reply--maybe-uninstall)))

(provide 'zr-erc-reply)
;;; zr-erc-reply.el ends here
