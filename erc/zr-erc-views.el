;;; zr-erc-views.el --- Message views for ERC and Speedbar -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Enable `erc-zr-views-mode' to collect conversation messages.  Use
;; `zr-erc-views' for a single ordinary buffer, or `zr-erc-views-speedbar'
;; for Speedbar.  Both offer mentions, notifications and rules
;; views.  Notifications, like Ement's default log, include incoming
;; messages in open conversations; this is independent of desktop alerts.
;; Source conversations with zr-display enabled also format these views.
;; Native ERC and zr-link buttons retain their original callback targets.
;; Both displays wrap visually to their own window widths.
;; The ordinary buffer keeps an input draft.  Sending from a message uses
;; its conversation; otherwise confirm the latest visible message's target.
;; M-RET replies through the source conversation's context action.
;; Loading the library does not enable collection or open a window.

;;; Code:

(require 'zr-erc-common)
(require 'erc-match)
(require 'erc-goodies)
(require 'button)
(require 'speedbar)

(defgroup zr-erc-views nil
  "ERC message streams in an ordinary buffer or Speedbar."
  :group 'erc)

(defcustom zr-erc-views-default-view 'rules
  "Initial view for `zr-erc-views' and `zr-erc-views-speedbar'.
An explicit VIEW argument or a prefix argument can select another view."
  :type '(choice (const rules) (const mentions) (const notifications))
  :group 'zr-erc-views)

(defcustom zr-erc-views-message-max-length 300
  "Maximum displayed body length in characters for each message.
Both frontends apply this limit after IRC styling and display formatting.
A shortened body ends with an ellipsis, counted within the limit.  The
metadata header is not counted.  Nil displays the whole body; zero hides
the body.  Retained messages, selectors and original-message navigation
always use the complete message.  Refresh a view after changing this option."
  :type '(choice (natnum :tag "Maximum characters") (const :tag "Unlimited" nil))
  :group 'zr-erc-views)

(defcustom zr-erc-views-limit 500
  "Maximum number of messages retained across all conversations.
All three views share this history.  Collection starts when the module
is enabled; it does not import existing ERC history."
  :type 'natnum :group 'zr-erc-views)

(defcustom zr-erc-views-rules nil
  "Rules selecting messages for the rules view.
Each rule has an optional :selector for `zr-erc-selector-match-p', an
optional :include (default t), and :break.  A message starts excluded;
later matching rules override earlier ones.  Non-nil :break stops after
a matching rule.  Nil rules select nothing.  Selectors can combine
:sender, :target (channel/query), :network, :server, :body, :rendered and
:tags.  Conditions in one selector are ANDed; separate rules allow OR.
Changing rules and refreshing also filters already collected messages."
  :type 'sexp :group 'zr-erc-views)

(defcustom zr-erc-views-mention-functions '(zr-erc-views-mention-p)
  "Predicates selecting incoming messages for the mentions view.
Each receives a `zr-erc-context' plist in the source conversation.
Additional keys are :own, :private and :visible.  Any non-nil result
selects the message.  Own messages and marked history are excluded
before calling predicates.  The default uses ERC's nickname matching
against the original body, independently of highlight settings."
  :type 'hook :group 'zr-erc-views)

(defcustom zr-erc-views-notification-functions '(always)
  "Predicates selecting incoming messages for the notifications view.
Arguments and exclusions are as for `zr-erc-views-mention-functions'.
The default collects all incoming conversation messages, like Ement's
log for open rooms.  For mentions, queries and background messages,
use (zr-erc-views-mention-p zr-erc-views-private-p zr-erc-views-unseen-p).
These predicates do not send desktop notifications or depend on ERC's
notifications module.  Classification happens when a message arrives."
  :type 'hook :group 'zr-erc-views)

(defcustom zr-erc-views-format-functions nil
  "Functions tried to format a view's nickname and message body.
Each receives NICK, the body with IRC styles interpreted, and the original
message context in its live source conversation.  Return (NICK BODY) to
use for display, or nil to try the next function.  The context also contains
:rendered-body and :rendered-body-start, describing ERC's formatted body
and its zero-based offset in :rendered before display replacements.
Enabled `erc-zr-display-mode' installs a buffer-local formatter.
Formatting runs on refresh and does not change message classification,
rule selectors, or the source text."
  :type 'hook :group 'zr-erc-views)

(defvar zr-erc-display-refresh-hook nil)

(defvar erc-zr-views-mode)
(defvar zr-erc-views--messages nil)
(defvar zr-erc-views--timer nil)
(defvar zr-erc-views--previous-display nil)
(defvar-local zr-erc-views--view zr-erc-views-default-view)
(defvar-local zr-erc-views--batches nil)
(defvar-local zr-erc-views--speedbar-settings nil)
(defvar-local zr-erc-views--input-marker nil)
(defvar zr-erc-views-history-map)
(defvar zr-erc-views-link-map)
(defvar zr-erc-views-speedbar-link-map)

(cl-defstruct (zr-erc-views--message (:constructor zr-erc-views--make-message))
  context body time marker process id mention notification)

(defconst zr-erc-views--displays
  '((mentions . "ERC Mentions") (notifications . "ERC Notifications")
    (rules . "ERC Rules")))

(defun zr-erc-views-mention-p (context)
  "Return non-nil if CONTEXT's original body mentions our ERC nickname."
  (save-match-data
    (when (erc-current-nick)
      (erc-match-current-nick-p nil (plist-get context :body)))))

(defun zr-erc-views-private-p (context)
  "Return non-nil if CONTEXT describes a private conversation."
  (plist-get context :private))

(defun zr-erc-views-unseen-p (context)
  "Return non-nil if CONTEXT's conversation was not visible on arrival."
  (not (plist-get context :visible)))

(defun zr-erc-views--conversation-p ()
  "Return non-nil in an ERC channel or query buffer."
  (and (derived-mode-p 'erc-mode) (erc-target)))

(defun zr-erc-views--batch (_process parsed)
  "Observe history batch boundaries in PARSED without consuming them."
  (let* ((args (erc-response.command-args parsed))
         (mark (car args))
         (id (and mark (> (length mark) 1) (substring mark 1))))
    (when id
      (unless zr-erc-views--batches
        (setq zr-erc-views--batches (make-hash-table :test #'equal)))
      (cond
       ((string-prefix-p "+" mark)
        (puthash id
                 (or (member (cadr args) '("chathistory" "znc.in/playback"))
                     (gethash (cdr (assoc "batch" (zr-erc-message-tags parsed)))
                              zr-erc-views--batches))
                 zr-erc-views--batches))
       ((string-prefix-p "-" mark) (remhash id zr-erc-views--batches)))))
  nil)

(defun zr-erc-views--reset (&rest _)
  "Reset history batch state in this connection."
  (setq zr-erc-views--batches nil))

(defun zr-erc-views--setup ()
  "Install or remove batch observation in an ERC server buffer."
  (when (erc--server-buffer-p)
    (if erc-zr-views-mode
        (progn
          (add-hook (erc-get-hook "BATCH") #'zr-erc-views--batch -100 t)
          (add-hook 'erc-disconnected-hook #'zr-erc-views--reset nil t)
          (when erc-server-connected
            (erc-server-send "CAP REQ :batch" t)))
      (remove-hook (erc-get-hook "BATCH") #'zr-erc-views--batch t)
      (remove-hook 'erc-disconnected-hook #'zr-erc-views--reset t)
      (zr-erc-views--reset))))

(defun zr-erc-views--negotiate ()
  "Request batch markers before login, retaining SASL's CAP ownership."
  (zr-erc-views--reset)
  (zr-erc-views--setup)
  (erc-server-send "CAP REQ :batch" t)
  (unless (bound-and-true-p erc-sasl-mode)
    (erc-server-send "CAP END" t)))

(defun zr-erc-views--history-p (context)
  "Return non-nil if CONTEXT belongs to a marked history batch."
  (when-let* ((id (cdr (assoc "batch" (plist-get context :tags))))
              (server (erc-server-buffer))
              ((buffer-live-p server)))
    (with-current-buffer server
      (and zr-erc-views--batches (gethash id zr-erc-views--batches)))))

(defun zr-erc-views--forget (message)
  "Release MESSAGE's source marker and identification property."
  (let ((marker (zr-erc-views--message-marker message)))
    (when (marker-buffer marker)
      (with-current-buffer (marker-buffer marker)
        (save-restriction
          (widen)
          (when (eq (get-text-property marker 'zr-erc-views-id)
                    (zr-erc-views--message-id message))
            (with-silent-modifications
              (remove-text-properties marker (1+ marker) '(zr-erc-views-id nil)))))))
    (set-marker marker nil)))

(defun zr-erc-views--capture-buttons ()
  "Capture ERC callbacks after native and zr-link buttonization."
  (let ((position (point-min)) buttons)
    (while (< position (point-max))
      (let* ((end (min (next-single-property-change position 'erc-callback nil (point-max))
                       (next-single-property-change position 'erc-data nil (point-max))))
             (callback (get-text-property position 'erc-callback))
             (item (get-text-property position 'zr-erc-link-item)))
        (when callback
          (push (list :begin (- position (point-min)) :end (- end (point-min))
                      :callback callback :data (get-text-property position 'erc-data)
                      :item item :label (buffer-substring-no-properties position end)
                      :tagged (plist-get (plist-get item :rule) :url-tag))
                buttons))
        (setq position end)))
    (nreverse buttons)))

(defun zr-erc-views--remember (&optional outgoing)
  "Collect the narrowed inserted conversation message.
OUTGOING means the local send hook is calling us."
  (when (zr-erc-views--conversation-p)
    (save-excursion
      (save-match-data
        (let* ((outgoing (or outgoing
                             (and (null erc-message-parsed)
                                  (erc--check-msg-prop 'erc--ctcp 'ACTION)
                                  (erc--check-msg-prop 'erc--spkr)
                                  (erc-current-nick-p
                                   (erc--check-msg-prop 'erc--spkr)))))
               (parsed (unless outgoing erc-message-parsed))
               (command (and parsed (erc-response.command parsed))))
          (when (or outgoing (member command '("PRIVMSG" "NOTICE")))
            (let* ((buttons (zr-erc-views--capture-buttons))
                   (tag (cl-find-if (lambda (button) (plist-get button :tagged)) buttons))
                   (content-end (if tag (+ (point-min) (1- (plist-get tag :begin)))
                                  (1- (point-max))))
                   (rendered (concat (buffer-substring-no-properties (point-min) content-end)
                                     "\n"))
                   (context (zr-erc-context parsed rendered))
                   (sender (if outgoing (erc-current-nick)
                             (plist-get context :sender)))
                   (own (or outgoing (and sender (erc-current-nick-p sender))))
                   (body-start
                    (progn
                      (goto-char (point-min))
                      (when-let* ((prefix (erc--check-msg-prop 'erc--pfx)))
                        (let ((erc--ctcp-action-speaker-in-prefix-p t))
                          (funcall prefix)))
                      (point)))
                   (body-end content-end)
                   (body-end
                    (if (and (> body-end body-start)
                             (eq (get-text-property (1- body-end) 'field) 'erc-timestamp))
                        (previous-single-property-change body-end 'field nil body-start)
                      body-end))
                   (rendered-body (buffer-substring-no-properties body-start body-end))
                   (body (if outgoing rendered-body (plist-get context :body)))
                   (context (append (list :sender sender :body body :own own
                                          :rendered-body rendered-body
                                          :rendered-body-start (- body-start (point-min))
                                          :buttons buttons
                                          :action (erc--check-msg-prop 'erc--ctcp 'ACTION)
                                          :target (erc-target)
                                          :private (erc-query-buffer-p)
                                          :visible (and (get-buffer-window
                                                         (current-buffer) t) t))
                                    context))
                   (live (not (or own (zr-erc-views--history-p context))))
                   (id (gensym "zr-erc-views-"))
                   (message
                    (zr-erc-views--make-message
                     :context context :body (or body "") :id id
                     :time (or (erc--check-msg-prop 'erc--ts) (current-time))
                     :marker (copy-marker (point-min) t)
                     :process erc-server-process
                     :mention (and live (run-hook-with-args-until-success
                                         'zr-erc-views-mention-functions context))
                     :notification
                     (and live (run-hook-with-args-until-success
                                'zr-erc-views-notification-functions context)))))
              (with-silent-modifications
                (put-text-property (point-min) (1+ (point-min)) 'zr-erc-views-id id))
              (push message zr-erc-views--messages)
              (let ((tail (nthcdr zr-erc-views-limit zr-erc-views--messages)))
                (mapc #'zr-erc-views--forget tail)
                (if (zerop zr-erc-views-limit)
                    (setq zr-erc-views--messages nil)
                  (when tail
                    (setcdr (nthcdr (1- zr-erc-views-limit) zr-erc-views--messages)
                            nil))))
              (unless zr-erc-views--timer
                (setq zr-erc-views--timer
                      (run-at-time 0.1 nil #'zr-erc-views--update))))))))))

(defun zr-erc-views--sent ()
  "Collect a locally displayed outgoing message."
  (zr-erc-views--remember t))

(defun zr-erc-views--rules-p (context)
  "Return non-nil if the current rules include CONTEXT."
  (let (include)
    (catch 'done
      (dolist (rule zr-erc-views-rules)
        (when (zr-erc-selector-match-p (plist-get rule :selector) context)
          (setq include (if (plist-member rule :include)
                            (plist-get rule :include) t))
          (when (plist-get rule :break) (throw 'done nil)))))
    include))

(defun zr-erc-views--selected (view)
  "Return messages for VIEW in chronological order."
  (reverse
   (cl-remove-if-not
    (lambda (message)
      (pcase view
        ('mentions (zr-erc-views--message-mention message))
        ('notifications (zr-erc-views--message-notification message))
        ('rules (zr-erc-views--rules-p (zr-erc-views--message-context message)))))
    zr-erc-views--messages)))

(defun zr-erc-views--body (body)
  "Interpret BODY's IRC styles for a buffer without font locking."
  (save-match-data
    (let* ((erc-beep-p nil)
           (text (erc-controls-interpret (copy-sequence body)))
           (position 0))
      (while (< position (length text))
        (let ((end (next-single-property-change position 'font-lock-face text
                                                (length text))))
          (when-let* ((face (get-text-property position 'font-lock-face text)))
            (put-text-property position end 'face face text))
          (setq position end)))
      text)))

(defun zr-erc-views--link-body (body message)
  "Attach captured callbacks to BODY without changing their action targets."
  (let* ((context (zr-erc-views--message-context message))
         (offset (plist-get context :rendered-body-start))
         (rendered (plist-get context :rendered-body))
         (origin (list :buffer (marker-buffer (zr-erc-views--message-marker message))
                       :marker (zr-erc-views--message-marker message)
                       :process (zr-erc-views--message-process message)
                       :target (plist-get context :target)))
         tags)
    (dolist (button (plist-get context :buttons))
      (let* ((item (plist-get button :item))
             (origin (plist-put (copy-sequence origin) :command
                                (eq (plist-get item :type) 'command)))
             (item (and item (plist-put (copy-sequence item) :origin origin)))
             (link (list :callback (plist-get button :callback)
                         :data (if item (list item) (plist-get button :data))
                         :item item :origin origin)))
        (if (plist-get button :tagged)
            (push (propertize (plist-get button :label) 'zr-erc-views-link link) tags)
          (when (<= offset (plist-get button :begin) (plist-get button :end)
                    (+ offset (length rendered)))
            (when-let* ((range (zr-erc-map-text-range
                               rendered (- (plist-get button :begin) offset)
                               (- (plist-get button :end) offset) body)))
              (put-text-property (car range) (cdr range) 'zr-erc-views-link link body))))))
    (cons body (nreverse tags))))

(defun zr-erc-views--truncate-body (body)
  "Limit BODY's display and deactivate any link cut by the limit."
  (if (and zr-erc-views-message-max-length
           (> (length body) zr-erc-views-message-max-length))
      (if (zerop zr-erc-views-message-max-length) ""
        (let* ((end (1- zr-erc-views-message-max-length))
               (prefix (substring body 0 end))
               (link (and (> end 0) (get-text-property (1- end) 'zr-erc-views-link body))))
          (when (and link (eq link (get-text-property end 'zr-erc-views-link body)))
            (remove-text-properties
             (previous-single-property-change end 'zr-erc-views-link prefix 0)
             end '(zr-erc-views-link nil) prefix))
          (concat prefix "…")))
    body))

(defun zr-erc-views--label (message)
  "Format MESSAGE identically for the two displays."
  (let* ((context (zr-erc-views--message-context message))
         (body (zr-erc-views--message-body message))
         (envelope (and (string-prefix-p "\1ACTION " body) (string-suffix-p "\1" body)))
         (action (or envelope (plist-get context :action)))
         (body (if envelope (substring body 8 -1) body))
         (linked (zr-erc-views--link-body (zr-erc-views--body body) message))
         (body (car linked))
         (nick (plist-get context :sender))
         (source (marker-buffer (zr-erc-views--message-marker message)))
         (formatted (when (buffer-live-p source)
                      (with-current-buffer source
                        (save-match-data
                          (run-hook-with-args-until-success
                           'zr-erc-views-format-functions nick body context)))))
         (nick (if formatted (car formatted) nick))
         (body (if formatted (cadr formatted) body))
         (body (if action (concat "* " body) body))
         (body (if (cdr linked) (concat body " " (string-join (cdr linked) " ")) body))
         (body (zr-erc-views--truncate-body body)))
    (concat
     (propertize
      (format "%s %s %s <%s>"
              (format-time-string "%H:%M" (zr-erc-views--message-time message))
              (or (plist-get context :network) (plist-get context :server) "ERC")
              (plist-get context :target) nick)
      'face 'bold)
     (unless (string-empty-p body) (concat "\n" body)))))

(defun zr-erc-views--visit (message)
  "Visit MESSAGE's original text, rejecting expired or truncated sources."
  (let ((marker (zr-erc-views--message-marker message)))
    (unless (and (marker-buffer marker)
                 (with-current-buffer (marker-buffer marker)
                   (save-restriction
                     (widen)
                     (eq (get-text-property marker 'zr-erc-views-id)
                         (zr-erc-views--message-id message)))))
      (user-error "The original ERC message is no longer available"))
    (when (derived-mode-p 'speedbar-mode) (speedbar-select-attached-frame))
    (pop-to-buffer (marker-buffer marker))
    (widen)
    (goto-char marker)))

(defun zr-erc-views--button (button)
  "Visit the original message associated with BUTTON."
  (zr-erc-views--visit (button-get button 'zr-erc-views-message)))

(define-button-type 'zr-erc-views-message
  'face nil 'mouse-face 'highlight 'follow-link t
  'action #'zr-erc-views--button)

(defun zr-erc-views--speedbar-button (_text message _depth)
  "Visit MESSAGE from a Speedbar button."
  (zr-erc-views--visit message))

(defun zr-erc-views--link-action (button)
  "Activate BUTTON's callback in its original ERC conversation."
  (save-excursion
    (goto-char (button-start button))
    (zr-erc-button-press)))

(defun zr-erc-views--speedbar-link (_text _token _depth)
  "Activate the clicked Speedbar link's original callback."
  (zr-erc-button-press))

(defun zr-erc-views--buttonize-links (speedbar)
  "Make captured link annotations into buttons for the current frontend."
  (let ((position (point-min)))
    (while (< position (point-max))
      (let ((end (next-single-property-change position 'zr-erc-views-link nil (point-max)))
            (link (get-text-property position 'zr-erc-views-link)))
        (when link
          (make-text-button position end 'action #'zr-erc-views--link-action
                            'face 'link 'follow-link t
                            'keymap (if speedbar zr-erc-views-speedbar-link-map zr-erc-views-link-map)
                            'erc-callback (plist-get link :callback)
                            'erc-data (plist-get link :data)
                            'zr-erc-link-item (plist-get link :item)
                            'zr-erc-button-source (plist-get link :origin))
          (when speedbar
            (put-text-property position end 'speedbar-function #'zr-erc-views--speedbar-link)))
        (setq position end)))))

(defun zr-erc-views--message-at-point ()
  "Return the message at point in history, ignoring properties in a draft."
  (when (or (derived-mode-p 'speedbar-mode)
            (and (derived-mode-p 'zr-erc-views-mode)
                 (markerp zr-erc-views--input-marker)
                 (eq (marker-buffer zr-erc-views--input-marker) (current-buffer))
                 (< (point) zr-erc-views--input-marker)))
    (get-text-property (point) 'zr-erc-views-message)))

(defun zr-erc-views-visit ()
  "Visit the original ERC message at point."
  (interactive)
  (if-let* ((message (zr-erc-views--message-at-point)))
      (zr-erc-views--visit message)
    (user-error "No ERC message at point")))

(defun zr-erc-views--destination (message)
  "Describe MESSAGE's original server and conversation."
  (let ((context (zr-erc-views--message-context message)))
    (format "%s %s" (or (plist-get context :server) (plist-get context :network) "ERC")
            (plist-get context :target))))

(defun zr-erc-views--draft-buffer ()
  "Return the ordinary view holding the input draft, or signal an error."
  (let ((buffer (if (derived-mode-p 'zr-erc-views-mode) (current-buffer)
                  (get-buffer "*ERC Views*"))))
    (unless (and (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (and (derived-mode-p 'zr-erc-views-mode)
                        (markerp zr-erc-views--input-marker)
                        (eq (marker-buffer zr-erc-views--input-marker) buffer))))
      (user-error "Use i to open the ERC view input draft first"))
    buffer))

(defun zr-erc-views--draft ()
  "Return the ordinary view's complete input draft."
  (with-current-buffer (zr-erc-views--draft-buffer)
    (buffer-substring-no-properties zr-erc-views--input-marker (point-max))))

(defun zr-erc-views-input ()
  "Move to the input draft, opening the ordinary view from Speedbar."
  (interactive)
  (unless (derived-mode-p 'zr-erc-views-mode)
    (zr-erc-views (or (zr-erc-views--speedbar-view) zr-erc-views-default-view)))
  (goto-char (point-max)))

(defun zr-erc-views--source (message)
  "Return MESSAGE's live unchanged source conversation for sending."
  (let ((source (marker-buffer (zr-erc-views--message-marker message))))
    (unless (and (buffer-live-p source)
                 (with-current-buffer source
                   (and (derived-mode-p 'erc-mode)
                        (erc-server-process-alive)
                        (eq erc-server-process (zr-erc-views--message-process message))
                        (erc-default-target)
                        (equal (erc-default-target)
                               (plist-get (zr-erc-views--message-context message) :target))
                        (markerp erc-input-marker)
                        (eq (marker-buffer erc-input-marker) source))))
      (user-error "The original ERC connection or conversation is no longer available"))
    source))

(defun zr-erc-views--set-source-input (text)
  "Replace this ERC conversation's prompt input with TEXT."
  (let ((inhibit-read-only t))
    (delete-region erc-input-marker (point-max))
    (goto-char erc-input-marker)
    (insert text)))

(declare-function zr-erc-reply "zr-erc-reply" ())

(defun zr-erc-views--deliver (message source draft-buffer text reply)
  "Send TEXT from DRAFT-BUFFER through MESSAGE's SOURCE.
REPLY selects the source's reply command.  Restore its own draft on every
exit, and clear the view draft only after ERC completes a send."
  (let (completed)
    (unwind-protect
        (with-current-buffer source
          (save-excursion
            (save-restriction
              (widen)
              (let ((saved (buffer-substring erc-input-marker (point-max)))
                    (mark-active nil)
                    (erc-accidental-paste-threshold-seconds nil)
                    (erc-send-completed-hook
                     (cons (lambda (_)
                             (when (and erc--current-line-input-split
                                        (erc--input-split-sendp erc--current-line-input-split))
                               (setq completed t)))
                           erc-send-completed-hook)))
                (unwind-protect
                    (progn
                      (zr-erc-views--set-source-input text)
                      (if reply
                          (progn
                            (unless (bound-and-true-p erc-zr-reply-mode)
                              (user-error "Enable erc-zr-reply-mode to reply from views"))
                            (goto-char (zr-erc-views--message-marker message))
                            (unless (eq (get-text-property (point) 'zr-erc-views-id)
                                        (zr-erc-views--message-id message))
                              (user-error "The original ERC message is no longer available"))
                            (zr-erc-reply))
                        (erc-send-current-line)))
                  (when (and (buffer-live-p source)
                             (eq (marker-buffer erc-input-marker) source))
                    (zr-erc-views--set-source-input saved)))))))
      (when (and completed (buffer-live-p draft-buffer))
        (with-current-buffer draft-buffer
          (when (equal text (zr-erc-views--draft))
            (delete-region zr-erc-views--input-marker (point-max))))))
    completed))

(defun zr-erc-views--send (&optional reply)
  "Send the draft to the current message, or confirm the latest target.
REPLY requires a message at point.  Capture the target before confirmation
and validate it afterward, without following intervening message arrivals."
  (let* ((explicit (zr-erc-views--message-at-point))
         (view (if (derived-mode-p 'speedbar-mode) (zr-erc-views--speedbar-view)
                 zr-erc-views--view))
         (message (or explicit (car (last (zr-erc-views--selected view)))))
         (draft-buffer (zr-erc-views--draft-buffer))
         (text (zr-erc-views--draft)))
    (when (string-blank-p text) (user-error "The ERC view draft is empty"))
    (when (and reply (not explicit)) (user-error "No ERC message at point"))
    (unless message (user-error "No visible ERC message supplies a destination"))
    (let ((source (zr-erc-views--source message)))
      (when (or explicit (y-or-n-p (format "Send draft to %s? "
                                          (zr-erc-views--destination message))))
        (unless (eq source (zr-erc-views--source message))
          (user-error "The original ERC conversation changed"))
        (unless (and (buffer-live-p draft-buffer)
                     (with-current-buffer draft-buffer (equal text (zr-erc-views--draft))))
          (user-error "The ERC view draft changed while confirming"))
        (zr-erc-views--deliver message source draft-buffer text reply)))))

;;;###autoload
(defun zr-erc-views-send ()
  "Send the view draft using the conversation of the message at point.
From input or other positions, confirm the latest visible message's
server/channel first.  Cancelled or failed sends retain the draft."
  (interactive)
  (unless (or (derived-mode-p 'zr-erc-views-mode)
              (and (derived-mode-p 'speedbar-mode) (zr-erc-views--speedbar-view)))
    (user-error "This command requires an ERC message view"))
  (zr-erc-views--send))

(defun zr-erc-views--context-action ()
  "Reply to a view message through its source ERC conversation."
  (when (and (or (derived-mode-p 'zr-erc-views-mode)
                 (and (derived-mode-p 'speedbar-mode) (zr-erc-views--speedbar-view)))
             (zr-erc-views--message-at-point))
    (zr-erc-views--send t)
    t))

(defun zr-erc-views--speedbar-view ()
  "Return the selected ERC Speedbar view, or nil."
  (car (rassoc speedbar-initial-expansion-list-name zr-erc-views--displays)))

(defun zr-erc-views--insert (view speedbar messages)
  "Insert MESSAGES for VIEW, using Speedbar buttons when SPEEDBAR is non-nil."
  (insert (format "%s%s\n\nn/p next/previous line\nm mentions  N notifications  r rules  i input\n\n"
                  (cdr (assq view zr-erc-views--displays))
                  (if erc-zr-views-mode "" " (collection disabled)")))
  (unless messages (insert "No messages.\n"))
  (dolist (message messages)
    (let ((start (point)) (label (zr-erc-views--label message)))
      (if speedbar
          (speedbar-insert-button label t 'highlight
                                  #'zr-erc-views--speedbar-button message)
        (insert-text-button label 'type 'zr-erc-views-message
                            'zr-erc-views-message message)
        (insert "\n"))
      (put-text-property start (point) 'zr-erc-views-message message))))

(defun zr-erc-views--anchor (position)
  "Save POSITION relative to its message, or as an absolute fallback."
  (if (and (markerp zr-erc-views--input-marker)
           (eq (marker-buffer zr-erc-views--input-marker) (current-buffer))
           (>= position zr-erc-views--input-marker))
      (list position nil (- position zr-erc-views--input-marker) 'input)
    (let ((message (get-text-property position 'zr-erc-views-message)))
      (list position message
            (when message
              (- position (or (previous-single-property-change
                               (1+ position) 'zr-erc-views-message nil (point-min))
                              (point-min))))
            (= position (point-max))))))

(defun zr-erc-views--restore (anchor)
  "Resolve ANCHOR after refreshing the current buffer."
  (pcase-let ((`(,position ,message ,offset ,at-end) anchor))
    (cond
     ((eq at-end 'input) (min (+ zr-erc-views--input-marker offset) (point-max)))
     (at-end (point-max))
     (t
      (if-let* ((start (and message (text-property-any (point-min) (point-max)
                                                      'zr-erc-views-message message))))
          (min (+ start offset)
               (1- (next-single-property-change start 'zr-erc-views-message
                                               nil (point-max))))
        (min position (point-max)))))))

(defun zr-erc-views--replace-contents (contents speedbar messages)
  "Update text and properties from CONTENTS without invalidating markers.
MESSAGES are the selected records.  In SPEEDBAR, append new messages
with markers following the insertion."
  (let ((selected (make-hash-table :test #'eq)) last-message append-from)
    (dolist (message messages) (puthash message t selected))
    ;; Remove expired records by identity before comparing text.  Otherwise
    ;; identical previews can align to a different message after pruning.
    (let ((position (if speedbar (point-max)
                      (or (and (markerp zr-erc-views--input-marker)
                               (marker-position zr-erc-views--input-marker))
                          (point-max)))))
      (while (> position (point-min))
        (let ((message (get-text-property (1- position) 'zr-erc-views-message))
              (start (previous-single-property-change
                      position 'zr-erc-views-message nil (point-min))))
          (when message
            (if (gethash message selected)
                (unless last-message (setq last-message message))
              (delete-region start position)))
          (setq position start))))
    (when speedbar
      (with-current-buffer contents
        (setq append-from
              (if-let* ((start (and last-message
                                   (text-property-any (point-min) (point-max)
                                                      'zr-erc-views-message last-message))))
                  (next-single-property-change start 'zr-erc-views-message nil (point-max))
                (or (text-property-not-all (point-min) (point-max) 'zr-erc-views-message nil)
                    (point-max))))))
    ;; Erasing also invalidates markers held by an outer save-excursion.
    (replace-region-contents
     (point-min) (point-max)
     (with-current-buffer contents
       (vector contents (point-min) (or append-from (point-max)))))
    (when append-from
      (goto-char (point-max))
      (insert-before-markers
       (with-current-buffer contents (buffer-substring append-from (point-max)))))
    ;; Matching text keeps its old properties; refresh callbacks and faces too.
    (let ((position (point-min)))
      (while (< position (point-max))
        (let ((end (next-property-change position contents (point-max))))
          (set-text-properties position end (text-properties-at position contents))
          (setq position end))))))

(defun zr-erc-views--render (view &optional speedbar)
  "Replace the current buffer with VIEW, preserving the reader's position.
SPEEDBAR selects Speedbar's button protocol.  Readers at the end follow
new messages; readers elsewhere keep their message and window position."
  (let* ((inhibit-read-only t)
         (buffer (current-buffer))
         (messages (zr-erc-views--selected view))
         (max-length zr-erc-views-message-max-length)
         (draft (and (not speedbar) (markerp zr-erc-views--input-marker)
                     (eq (marker-buffer zr-erc-views--input-marker) (current-buffer))
                     (buffer-substring zr-erc-views--input-marker (point-max))))
         (anchor (zr-erc-views--anchor (point)))
         (windows (mapcar (lambda (w) (list w (zr-erc-views--anchor (window-start w))
                                           (zr-erc-views--anchor (window-point w))))
                          (get-buffer-window-list (current-buffer) nil t)))
         input-position)
    (with-temp-buffer
      (setq-local zr-erc-views-message-max-length max-length)
      (zr-erc-views--insert view speedbar messages)
      (unless speedbar
        (add-text-properties (point-min) (point)
                             `(read-only t keymap ,zr-erc-views-history-map
                                         rear-nonsticky t front-sticky (read-only keymap)))
        (let ((latest (car (last messages))))
          (insert (propertize (format "ERC [%s]> "
                                      (if latest (zr-erc-views--destination latest) "no messages"))
                              'read-only t 'rear-nonsticky t 'front-sticky '(read-only))))
        (setq input-position (point))
        (insert (or draft "")))
      (save-restriction
        (unless speedbar (narrow-to-region (point-min) input-position))
        (zr-erc-views--buttonize-links speedbar))
      (let ((contents (current-buffer)))
        (with-current-buffer buffer
          (zr-erc-views--replace-contents contents speedbar messages)
          (unless speedbar
            (when (markerp zr-erc-views--input-marker)
              (set-marker zr-erc-views--input-marker nil))
            (setq zr-erc-views--input-marker (copy-marker input-position))))))
    (goto-char (zr-erc-views--restore anchor))
    (dolist (entry windows)
      (pcase-let ((`(,window ,start ,position) entry))
        (set-window-point window (zr-erc-views--restore position))
        (unless (nth 3 position)
          (set-window-start window (zr-erc-views--restore start) t))))))

(defvar zr-erc-views-history-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap button-map special-mode-map))
    (keymap-set map "n" #'next-line)
    (keymap-set map "p" #'previous-line)
    (keymap-set map "m" #'zr-erc-views-mentions)
    (keymap-set map "N" #'zr-erc-views-notifications)
    (keymap-set map "r" #'zr-erc-views-rules)
    (keymap-set map "i" #'zr-erc-views-input)
    (keymap-set map "g" #'zr-erc-views-refresh)
    (keymap-set map "RET" #'zr-erc-views-visit)
    (keymap-set map "M-RET" #'zr-erc-context-action)
    (keymap-set map "C-c C-c" #'zr-erc-views-send)
    map))

(defvar zr-erc-views-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'zr-erc-views-send)
    (keymap-set map "C-j" #'newline)
    (keymap-set map "C-c C-c" #'zr-erc-views-send)
    (keymap-set map "C-c C-i" #'zr-erc-views-input)
    (keymap-set map "M-RET" #'zr-erc-context-action)
    (keymap-set map "C-c m" #'zr-erc-views-mentions)
    (keymap-set map "C-c N" #'zr-erc-views-notifications)
    (keymap-set map "C-c r" #'zr-erc-views-rules)
    (keymap-set map "C-c g" #'zr-erc-views-refresh)
    (keymap-set map "C-c C-q" #'quit-window)
    map))

(define-derived-mode zr-erc-views-mode fundamental-mode "ERC Views"
  "Display protected message history and an editable ERC input draft.
RET in input or C-c C-c sends; M-RET on a message replies."
  (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t))

(defvar zr-erc-views-speedbar-key-map
  (let ((map (speedbar-make-specialized-keymap)))
    (keymap-set map "n" #'speedbar-next)
    (keymap-set map "p" #'speedbar-prev)
    (set-keymap-parent map (make-composed-keymap zr-erc-views-history-map
                                               (keymap-parent map)))
    map))

(defvar zr-erc-views-link-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap button-map zr-erc-views-history-map))
    (keymap-set map "RET" #'zr-erc-button-press)
    map))

(defvar zr-erc-views-speedbar-link-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap button-map zr-erc-views-speedbar-key-map))
    (keymap-set map "RET" #'zr-erc-button-press)
    map))

(defvar zr-erc-views-speedbar-menu-items
  '(["Mentions" zr-erc-views-mentions t]
    ["Notifications" zr-erc-views-notifications t]
    ["Rules" zr-erc-views-rules t]
    ["Input draft" zr-erc-views-input t]
    ["Send draft" zr-erc-views-send t]
    ["Reply to message" zr-erc-context-action t]
    ["Refresh" zr-erc-views-refresh t]))

(defun zr-erc-views--speedbar-buttons (_directory _depth)
  "Insert the selected ERC stream as a Speedbar expansion list."
  (when-let* ((view (zr-erc-views--speedbar-view)))
    (zr-erc-views--insert view t (zr-erc-views--selected view))
    (zr-erc-views--buttonize-links t)))

(defun zr-erc-views--speedbar-sync ()
  "Keep ERC streams visible even with native mode-specific Speedbar support."
  (when (buffer-live-p speedbar-buffer)
    (with-current-buffer speedbar-buffer
      (if-let* ((view (zr-erc-views--speedbar-view)))
          (progn
            (unless zr-erc-views--speedbar-settings
              (setq zr-erc-views--speedbar-settings
                    (list truncate-lines word-wrap truncate-partial-width-windows)))
            (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t)
            (use-local-map zr-erc-views-speedbar-key-map)
            (zr-erc-views--render view t))
        (when zr-erc-views--speedbar-settings
          (setq-local truncate-lines (car zr-erc-views--speedbar-settings)
                      word-wrap (cadr zr-erc-views--speedbar-settings)
                      truncate-partial-width-windows (nth 2 zr-erc-views--speedbar-settings))
          (setq zr-erc-views--speedbar-settings nil))))))

;;;###autoload
(defun zr-erc-views-refresh ()
  "Refresh both displays after changing rules or view settings."
  (interactive)
  (when-let* ((buffer (get-buffer "*ERC Views*")))
    (with-current-buffer buffer
      (when (derived-mode-p 'zr-erc-views-mode)
        (zr-erc-views--render zr-erc-views--view))))
  (zr-erc-views--speedbar-sync))

(defun zr-erc-views--update ()
  "Coalesce arrival updates for both displays."
  (setq zr-erc-views--timer nil)
  (zr-erc-views-refresh))

(defun zr-erc-views--select (view)
  "Select VIEW in the current frontend, or open the ordinary buffer."
  (if (derived-mode-p 'speedbar-mode)
      (progn
        (unless (zr-erc-views--speedbar-view)
          (setq zr-erc-views--previous-display speedbar-initial-expansion-list-name))
        (speedbar-change-initial-expansion-list (cdr (assq view zr-erc-views--displays)))
        (zr-erc-views--speedbar-sync))
    (zr-erc-views view)))

(defun zr-erc-views-mentions ()
  "Show the mentions view in the current frontend."
  (interactive) (zr-erc-views--select 'mentions))

(defun zr-erc-views-notifications ()
  "Show the notifications view in the current frontend."
  (interactive) (zr-erc-views--select 'notifications))

(defun zr-erc-views-rules ()
  "Show the rules view in the current frontend."
  (interactive) (zr-erc-views--select 'rules))

;;;###autoload
(defun zr-erc-views (&optional view)
  "Show VIEW in the single ordinary buffer *ERC Views*.
VIEW is rules, mentions or notifications, defaulting to
`zr-erc-views-default-view'.  With a prefix argument, prompt for it.
Enable collection if needed."
  (interactive (list (when current-prefix-arg
                       (intern (completing-read "ERC view: "
                                                '("mentions" "notifications" "rules")
                                                nil t nil nil
                                                (symbol-name zr-erc-views-default-view))))))
  (setq view (or view zr-erc-views-default-view))
  (unless (assq view zr-erc-views--displays) (user-error "Unknown ERC view: %s" view))
  (unless erc-zr-views-mode (erc-zr-views-mode 1))
  (let ((buffer (get-buffer-create "*ERC Views*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'zr-erc-views-mode) (zr-erc-views-mode))
      (setq zr-erc-views--view view)
      (zr-erc-views--render view))
    (pop-to-buffer buffer)
    buffer))

;;;###autoload
(defun zr-erc-views-speedbar (&optional view)
  "Show VIEW's message stream in Speedbar, enabling collection if needed.
VIEW defaults to `zr-erc-views-default-view'.  With a prefix argument,
prompt for it.
Use Speedbar's own window/frame preference and preserve other displays."
  (interactive (list (when current-prefix-arg
                       (intern (completing-read "ERC view: "
                                                '("mentions" "notifications" "rules")
                                                nil t nil nil
                                                (symbol-name zr-erc-views-default-view))))))
  (setq view (or view zr-erc-views-default-view))
  (unless (assq view zr-erc-views--displays) (user-error "Unknown ERC view: %s" view))
  (unless erc-zr-views-mode (erc-zr-views-mode 1))
  (unless (zr-erc-views--speedbar-view)
    (setq zr-erc-views--previous-display speedbar-initial-expansion-list-name))
  (speedbar 1)
  (speedbar-change-initial-expansion-list (cdr (assq view zr-erc-views--displays)))
  (zr-erc-views--speedbar-sync)
  (speedbar-get-focus))

;;;###autoload (autoload 'erc-zr-views-mode "zr-erc-views" nil t)
(define-erc-module zr-views nil
  "Collect ERC messages for three ordinary-buffer and Speedbar views.
Disabling removes hooks and releases the shared history and markers."
  ((unless (erc-get-hook "BATCH")
     (puthash "BATCH" 'erc-server-BATCH-functions erc-server-responses))
   (add-hook 'erc-mode-hook #'zr-erc-views--setup)
   (add-hook 'erc--server-post-connect-hook #'zr-erc-views--negotiate)
   (erc-buffer-do #'zr-erc-views--setup)
   (add-hook 'erc-insert-post-hook #'zr-erc-views--remember 100)
   (add-hook 'erc-send-post-hook #'zr-erc-views--sent 90)
   (add-hook 'zr-erc-display-refresh-hook #'zr-erc-views-refresh)
   (add-hook 'zr-erc-context-action-functions #'zr-erc-views--context-action 90)
   (dolist (display zr-erc-views--displays)
     (speedbar-add-expansion-list
      (list (cdr display) 'zr-erc-views-speedbar-menu-items
            'zr-erc-views-speedbar-key-map 'zr-erc-views--speedbar-buttons)))
   (add-hook 'speedbar-timer-hook #'zr-erc-views--speedbar-sync)
   (add-hook 'speedbar-reconfigure-keymaps-hook #'zr-erc-views--speedbar-sync))
  ((remove-hook 'erc-mode-hook #'zr-erc-views--setup)
   (remove-hook 'erc--server-post-connect-hook #'zr-erc-views--negotiate)
   (erc-buffer-do #'zr-erc-views--setup)
   (remove-hook 'erc-insert-post-hook #'zr-erc-views--remember)
   (remove-hook 'erc-send-post-hook #'zr-erc-views--sent)
   (remove-hook 'zr-erc-display-refresh-hook #'zr-erc-views-refresh)
   (remove-hook 'zr-erc-context-action-functions #'zr-erc-views--context-action)
   (when zr-erc-views--timer (cancel-timer zr-erc-views--timer))
   (setq zr-erc-views--timer nil)
   (mapc #'zr-erc-views--forget zr-erc-views--messages)
   (setq zr-erc-views--messages nil)
   (when (zr-erc-views--speedbar-view)
     (speedbar-change-initial-expansion-list
      (if (assoc zr-erc-views--previous-display speedbar-initial-expansion-mode-alist)
          zr-erc-views--previous-display "files")))
   (when (rassoc speedbar-previously-used-expansion-list-name zr-erc-views--displays)
     (setq speedbar-previously-used-expansion-list-name speedbar-initial-expansion-list-name))
   (setq zr-erc-views--previous-display nil)
   (zr-erc-views-refresh)
   (remove-hook 'speedbar-timer-hook #'zr-erc-views--speedbar-sync)
   (remove-hook 'speedbar-reconfigure-keymaps-hook #'zr-erc-views--speedbar-sync)
   (setq speedbar-initial-expansion-mode-alist
         (cl-remove-if (lambda (entry) (rassoc (car entry) zr-erc-views--displays))
                       speedbar-initial-expansion-mode-alist))))

(provide 'zr-erc-views)
;;; zr-erc-views.el ends here
