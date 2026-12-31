;;; zr-erc-views.el --- ERC message views -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Enable `erc-zr-views-mode' to collect conversation messages.  Use
;; `zr-erc-views' to toggle mentions, notifications and rules in a side window,
;; a separate frame or an ordinary buffer window.
;; Notifications, like Ement's default log, include incoming
;; messages in open conversations; this is independent of desktop alerts.
;; Source conversations with zr-display enabled also format these views.
;; Native ERC and zr-link buttons retain their original callback targets.
;; Views wrap visually to their window width without moving focus.
;; Opening a view shows the latest messages; arrivals follow the bottom
;; while browsing older messages preserves the reading position.
;; Use `zr-erc-track-switch-buffer' globally: without a prefix it switches ERC
;; buffers; with a prefix it reads a message in the minibuffer.  RET sends
;; normally and M-RET replies to the message selected on invocation.
;; Loading the library does not enable collection or open a window.

;;; Code:

(require 'zr-erc-common)
(require 'erc-match)
(require 'erc-goodies)
(require 'erc-track)
(require 'button)

(defgroup zr-erc-views nil
  "ERC message streams."
  :group 'erc)

(defcustom zr-erc-views-default-view 'rules
  "Initial view for `zr-erc-views'.
An explicit VIEW argument or a prefix argument can select another view."
  :type '(choice (const rules) (const mentions) (const notifications))
  :group 'zr-erc-views)

(defcustom zr-erc-views-display 'side-window
  "How `zr-erc-views' displays its buffer.
Use `side-window' for a side window, `frame' for a separate reusable
frame, or `buffer' for an ordinary window chosen by `display-buffer'.
All three respect `display-buffer-alist' and preserve the selected window."
  :type '(choice (const :tag "Side window" side-window)
                 (const :tag "Separate frame" frame)
                 (const :tag "Ordinary buffer window" buffer))
  :group 'zr-erc-views)

(defcustom zr-erc-views-side 'right
  "Side of the frame used when `zr-erc-views-display' is `side-window'."
  :type '(choice (const right) (const left) (const top) (const bottom))
  :group 'zr-erc-views)

(defcustom zr-erc-views-width 40
  "Width of a left or right ERC views side window.
An integer counts columns; a float specifies a fraction of the frame width."
  :type '(choice (natnum :tag "Columns") (float :tag "Frame fraction"))
  :group 'zr-erc-views)

(defcustom zr-erc-views-height 0.3
  "Height of a top or bottom ERC views side window.
An integer counts lines; a float specifies a fraction of the frame height."
  :type '(choice (natnum :tag "Lines") (float :tag "Frame fraction"))
  :group 'zr-erc-views)

(defcustom zr-erc-views-frame-parameters '((width . 60) (height . 30))
  "Parameters for a new frame when `zr-erc-views-display' is `frame'.
Changing these parameters affects newly created frames."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'zr-erc-views)

(defcustom zr-erc-views-message-max-length 300
  "Maximum displayed body length in characters for each message.
The limit applies after IRC styling and display formatting.
A shortened body ends with an ellipsis, counted within the limit.  The
metadata header is not counted.  Nil displays the whole body; zero hides
the body.  Retained messages, selectors and original-message navigation
always use the complete message.  Refresh a view after changing this option."
  :type '(choice (natnum :tag "Maximum characters") (const :tag "Unlimited" nil))
  :group 'zr-erc-views)

(defcustom zr-erc-views-scroll-to-selection t
  "Whether to scroll the view to the message captured for minibuffer input.
Nil preserves its reading position, including when the target is offscreen."
  :type 'boolean :group 'zr-erc-views)

(defcustom zr-erc-views-context-when-offscreen t
  "Where to show the captured message when its highlight is offscreen.
Use t for the minibuffer, `overlay' for the top of the window from which
input was started, or nil to hide the summary.  Visible messages need only
their highlight.  This option does not move point or scroll the view."
  :type '(choice (const :tag "Minibuffer" t)
                 (const :tag "Window overlay" overlay)
                 (const :tag "Off" nil))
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
(defvar zr-erc-views--buffer nil)
(defvar-local zr-erc-views--batches nil)
(defvar-local zr-erc-views--view nil)
(defvar zr-erc-views--input-history nil)
(defvar zr-erc-views--reply nil)
(defvar zr-erc-reply--outgoing nil)
(defvar zr-erc-views--input-origin nil)
(defvar zr-erc-views--selection nil)
(defvar-local zr-erc-views--selection-overlay nil)

(cl-defstruct (zr-erc-views--message (:constructor zr-erc-views--make-message))
  context body time marker process id mention notification)

(defconst zr-erc-views--view-names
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
  "Format MESSAGE for a view."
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
    (when-let* ((frame (frame-parameter nil 'zr-erc-views))
                ((frame-live-p frame)))
      (select-frame-set-input-focus frame))
    (pop-to-buffer (marker-buffer marker))
    (widen)
    (goto-char marker)))

(defun zr-erc-views--message-action (button)
  "Visit BUTTON's original message."
  (zr-erc-views--visit (button-get button 'zr-erc-views-message)))

(defun zr-erc-views--link-action (button)
  "Activate BUTTON's callback in its original ERC conversation."
  (save-excursion
    (goto-char (button-start button))
    (zr-erc-button-press)))

(defun zr-erc-views--buttonize-links ()
  "Make captured link annotations into text buttons."
  (let ((position (point-min)))
    (while (< position (point-max))
      (let ((end (next-single-property-change position 'zr-erc-views-link nil (point-max)))
            (link (get-text-property position 'zr-erc-views-link)))
        (when link
          (make-text-button position end 'action #'zr-erc-views--link-action
                            'face 'link 'follow-link t
                            'erc-callback (plist-get link :callback)
                            'erc-data (plist-get link :data)
                            'zr-erc-link-item (plist-get link :item)
                            'zr-erc-button-source (plist-get link :origin)))
        (setq position end)))))

(defun zr-erc-views--message-at-point ()
  "Return the message at point in a view."
  (when (derived-mode-p 'zr-erc-views-mode)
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

(defun zr-erc-views--set-source-input (text)
  "Replace this ERC conversation's prompt input with TEXT."
  (let ((inhibit-read-only t))
    (delete-region erc-input-marker (point-max))
    (goto-char erc-input-marker)
    (insert text)))

(declare-function zr-erc-reply--cap-p "zr-erc-reply" (name))

(defun zr-erc-views--source (origin)
  "Return ORIGIN's unchanged live ERC conversation."
  (let ((source (plist-get origin :buffer)))
    (unless (and (buffer-live-p source)
                 (with-current-buffer source
                   (and (derived-mode-p 'erc-mode) (erc-server-process-alive)
                        (eq erc-server-process (plist-get origin :process))
                        (equal (erc-default-target) (plist-get origin :target))
                        (markerp erc-input-marker)
                        (eq (marker-buffer erc-input-marker) source))))
      (user-error "The original ERC connection or conversation is no longer available"))
    source))

(defun zr-erc-views--check-reply (id)
  "Check that this conversation supports replying to message ID."
  (unless id (user-error "The selected message has no server message ID"))
  (unless (bound-and-true-p erc-zr-reply-mode)
    (user-error "Enable erc-zr-reply-mode to reply"))
  (unless (zr-erc-reply--cap-p "message-tags")
    (user-error "This server has not acknowledged message-tags")))

(defun zr-erc-views--deliver (text &optional reply-id)
  "Send minibuffer TEXT, preserving the ERC draft and its editing point.
REPLY-ID is the original message ID when sending a reply."
  (when reply-id (zr-erc-views--check-reply reply-id))
  (save-restriction
    (widen)
    (let* ((source (current-buffer))
           (position (point-marker))
           (offset (and (>= (point) erc-input-marker) (- (point) erc-input-marker)))
           (saved (buffer-substring erc-input-marker (point-max)))
           (mark-active nil)
           (erc-accidental-paste-threshold-seconds nil)
           (erc-command-regexp (if reply-id "\\`\\b\\B" erc-command-regexp))
           (zr-erc-reply--outgoing (and reply-id (cons (erc-default-target) reply-id)))
           completed
           (erc-send-completed-hook
            (cons (lambda (_)
                    (when (and erc--current-line-input-split
                               (erc--input-split-sendp erc--current-line-input-split))
                      (setq completed t)))
                  erc-send-completed-hook)))
      (unwind-protect
          (progn
            (zr-erc-views--set-source-input text)
            (erc-send-current-line))
        (when (buffer-live-p source)
          (with-current-buffer source
            (when (and (markerp erc-input-marker)
                       (eq (marker-buffer erc-input-marker) source))
              (zr-erc-views--set-source-input saved)
              (goto-char (if offset (min (+ erc-input-marker offset) (point-max))
                           position)))))
        (set-marker position nil))
      (unless completed (user-error "ERC did not send the message"))
      completed)))

(defun zr-erc-views--finish-input (&optional reply)
  "Finish minibuffer input, checking the destination and optional REPLY.
Keep editing and report the error if the captured target cannot be used."
  (interactive)
  (condition-case err
      (progn
        (when (string-blank-p (minibuffer-contents-no-properties))
          (user-error "The ERC message is empty"))
        (with-current-buffer (zr-erc-views--source zr-erc-views--input-origin)
          (when reply
            (zr-erc-views--check-reply (plist-get zr-erc-views--input-origin :reply-id))))
        (setq zr-erc-views--reply reply)
        (exit-minibuffer))
    (user-error (minibuffer-message "%s" (error-message-string err)))))

(defun zr-erc-views--reply-and-exit ()
  "Finish minibuffer input as a reply to the captured message."
  (interactive)
  (zr-erc-views--finish-input t))

(defvar zr-erc-views-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map minibuffer-local-map)
    (keymap-set map "RET" #'zr-erc-views--finish-input)
    (keymap-set map "C-j" #'zr-erc-views--finish-input)
    (keymap-set map "M-RET" #'zr-erc-views--reply-and-exit)
    map))

(defun zr-erc-views--current-messages ()
  "Select messages using the view buffer's local settings."
  (if (buffer-live-p zr-erc-views--buffer)
      (with-current-buffer zr-erc-views--buffer
        (zr-erc-views--selected zr-erc-views--view))
    (zr-erc-views--selected zr-erc-views-default-view)))

(defun zr-erc-views--selection-visible-p ()
  "Return non-nil if any part of the selected message is onscreen."
  (when (buffer-live-p zr-erc-views--buffer)
    (with-current-buffer zr-erc-views--buffer
      (when-let* ((overlay zr-erc-views--selection-overlay)
                  (start (overlay-start overlay))
                  (end (overlay-end overlay)))
        (cl-some
         (lambda (window)
           (and (eq (frame-visible-p (window-frame window)) t)
                (or (pos-visible-in-window-p start window t)
                    (pos-visible-in-window-p (1- end) window t)
                    (<= start (window-start window) (1- end)))))
         (get-buffer-window-list (current-buffer) nil t))))))

(defun zr-erc-views--clear-context (origin &optional finished)
  "Remove ORIGIN's summary overlay and, when FINISHED, its input hook."
  (when-let* ((overlay (plist-get origin :context-overlay)))
    (delete-overlay overlay)
    (setf (plist-get origin :context-overlay) nil))
  (when-let* ((finished)
              (buffer (plist-get origin :minibuffer))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (remove-hook 'post-command-hook #'zr-erc-views--show-context t))))

(defun zr-erc-views--show-context ()
  "Show the captured message only while its highlight is offscreen."
  (when zr-erc-views--input-origin
    (zr-erc-views--clear-context zr-erc-views--input-origin)
    (when (and zr-erc-views--selection zr-erc-views-context-when-offscreen
               (not (zr-erc-views--selection-visible-p)))
      (let* ((window-overlay (eq zr-erc-views-context-when-offscreen 'overlay))
             (minibuffer (plist-get zr-erc-views--input-origin :minibuffer))
             (window (if window-overlay (plist-get zr-erc-views--input-origin :window)
                       (and (buffer-live-p minibuffer) (get-buffer-window minibuffer t)))))
        (when (window-live-p window)
          (with-current-buffer (window-buffer window)
            (let* ((start (if window-overlay
                              (min (point-max) (max (point-min) (window-start window)))
                            (minibuffer-prompt-end)))
                   (end (if window-overlay (save-excursion (goto-char start) (pos-eol)) start))
                   (before (or (not window-overlay) (= start end)
                               (<= start (window-point window) end)))
                   (text (propertize
                          (truncate-string-to-width
                           (replace-regexp-in-string
                            "[[:cntrl:]]+" " "
                            (concat "↪ "
                                    (plist-get (zr-erc-views--message-context zr-erc-views--selection)
                                               :sender)
                                    ": " (zr-erc-views--body
                                          (zr-erc-views--message-body zr-erc-views--selection))))
                           (max 0 (1- (window-body-width window))) nil nil "…")
                          'face (if window-overlay 'tooltip 'shadow)))
                   (overlay (make-overlay start (if before start end))))
              (overlay-put overlay (if before 'before-string 'display)
                           (if window-overlay
                               (if before (concat text "\n") text)
                             (concat "[" text "] ")))
              (overlay-put overlay 'window window)
              (overlay-put overlay 'priority 1000)
              (overlay-put overlay 'line-prefix "")
              (overlay-put overlay 'wrap-prefix "")
              (setf (plist-get zr-erc-views--input-origin :context-overlay) overlay))))))))

(defun zr-erc-views--setup-input-context ()
  "Update offscreen context as the minibuffer input is edited."
  (setf (plist-get zr-erc-views--input-origin :minibuffer) (current-buffer))
  (add-hook 'post-command-hook #'zr-erc-views--show-context nil t)
  (zr-erc-views--show-context))

;;;###autoload
(defun zr-erc-track-switch-buffer (arg)
  "Switch active ERC buffers, or compose a message with prefix ARG.
Without a prefix, call `erc-track-switch-buffer'.  C-u selects the latest
message in the view; a positive numeric prefix selects the Nth latest
message.  Without a view buffer, use `zr-erc-views-default-view'.
Read the message in the minibuffer: RET sends normally, M-RET replies.
Highlight the captured message while editing, without selecting the view.
`zr-erc-views-scroll-to-selection' controls scrolling to the highlight;
`zr-erc-views-context-when-offscreen' controls its offscreen summary.
The destination and reply message are captured before editing; sending
requires no confirmation."
  (interactive "P")
  (if (null arg)
      (erc-track-switch-buffer 1)
    (zr-erc-views-refresh)
    (let* ((index (if (consp arg) 1 (prefix-numeric-value arg)))
           (message (and (> index 0)
                         (nth (1- index) (reverse (zr-erc-views--current-messages))))))
      (unless message (user-error "No message at position %s in the ERC view" index))
      (let* ((context (zr-erc-views--message-context message))
             (origin (list :buffer (marker-buffer (zr-erc-views--message-marker message))
                           :process (zr-erc-views--message-process message)
                           :target (plist-get context :target)
                           :reply-id (cdr (assoc "msgid" (plist-get context :tags)))
                           :window (selected-window) :minibuffer nil :context-overlay nil)))
        (unwind-protect
            (let ((zr-erc-views--input-origin origin)
                  (zr-erc-views--selection message)
                  (zr-erc-views--reply nil))
              (zr-erc-views--source origin)
              (zr-erc-views--highlight-selection)
              (let ((text (minibuffer-with-setup-hook #'zr-erc-views--setup-input-context
                            (read-from-minibuffer
                             (format "Message to %s: " (zr-erc-views--destination message))
                             nil zr-erc-views-minibuffer-map nil 'zr-erc-views--input-history))))
                (when (string-blank-p text) (user-error "The ERC message is empty"))
                (with-current-buffer (zr-erc-views--source origin)
                  (when zr-erc-views--reply
                    (zr-erc-views--check-reply (plist-get origin :reply-id)))
                  (zr-erc-views--deliver text (and zr-erc-views--reply
                                                   (plist-get origin :reply-id))))))
          (zr-erc-views--clear-context origin t)
          (zr-erc-views--highlight-selection))))))

(defun zr-erc-views--insert (view messages)
  "Insert MESSAGES for VIEW, with buttons on their metadata headers."
  (insert (format "%s%s\n\nn/p next/previous line\nm mentions  N notifications  r rules\n\n"
                  (cdr (assq view zr-erc-views--view-names))
                  (if erc-zr-views-mode "" " (collection disabled)")))
  (unless messages (insert "No messages.\n"))
  (dolist (message messages)
    (let* ((start (point)) (label (zr-erc-views--label message))
           (newline (string-search "\n" label)))
      (insert-text-button (substring label 0 newline)
                          'action #'zr-erc-views--message-action
                          'zr-erc-views-message message
                          'face 'bold 'follow-link t
                          'help-echo "Visit the original ERC message")
      (when newline (insert (substring label newline)))
      (insert "\n")
      (put-text-property start (point) 'zr-erc-views-message message))))

(defun zr-erc-views--anchor (position)
  "Save POSITION relative to its message, or as an absolute fallback."
  (let ((message (get-text-property position 'zr-erc-views-message)))
    (list position message
          (when message
            (- position (or (previous-single-property-change
                             (1+ position) 'zr-erc-views-message nil (point-min))
                            (point-min))))
          (= position (point-max)))))

(defun zr-erc-views--restore (anchor)
  "Resolve ANCHOR after refreshing the current buffer."
  (pcase-let ((`(,position ,message ,offset ,at-end) anchor))
    (cond
     (at-end (point-max))
     (t
      (if-let* ((start (and message (text-property-any (point-min) (point-max)
                                                       'zr-erc-views-message message))))
          (min (+ start offset)
               (1- (next-single-property-change start 'zr-erc-views-message
                                                nil (point-max))))
        (min position (point-max)))))))

(defun zr-erc-views--replace-contents (contents messages)
  "Update text and properties from CONTENTS without invalidating markers.
MESSAGES are the selected records.  Append new messages with markers
following the insertion."
  (let ((selected (make-hash-table :test #'eq)) last-message append-from)
    (dolist (message messages) (puthash message t selected))
    ;; Remove expired records by identity before comparing text.  Otherwise
    ;; identical previews can align to a different message after pruning.
    (let ((position (point-max)))
      (while (> position (point-min))
        (let ((message (get-text-property (1- position) 'zr-erc-views-message))
              (start (previous-single-property-change
                      position 'zr-erc-views-message nil (point-min))))
          (when message
            (if (gethash message selected)
                (unless last-message (setq last-message message))
              (delete-region start position)))
          (setq position start))))
    (with-current-buffer contents
      (setq append-from
            (if-let* ((start (and last-message
                                  (text-property-any (point-min) (point-max)
                                                     'zr-erc-views-message last-message))))
                (next-single-property-change start 'zr-erc-views-message nil (point-max))
              (or (text-property-not-all (point-min) (point-max) 'zr-erc-views-message nil)
                  (point-max)))))
    ;; Erasing also invalidates markers held by an outer save-excursion.
    (replace-region-contents
     (point-min) (point-max)
     (with-current-buffer contents
       (vector contents (point-min) append-from)))
    (goto-char (point-max))
    (insert-before-markers
     (with-current-buffer contents (buffer-substring append-from (point-max))))
    ;; Matching text keeps its old properties; refresh callbacks and faces too.
    (let ((position (point-min)))
      (while (< position (point-max))
        (let ((end (next-property-change position contents (point-max))))
          (set-text-properties position end (text-properties-at position contents))
          (setq position end))))))

(defun zr-erc-views--highlight-selection ()
  "Highlight the captured message in the view without changing focus."
  (when (buffer-live-p zr-erc-views--buffer)
    (with-current-buffer zr-erc-views--buffer
      (if-let* ((start (and zr-erc-views--selection
                            (text-property-any (point-min) (point-max)
                                               'zr-erc-views-message zr-erc-views--selection)))
                (end (next-single-property-change start 'zr-erc-views-message nil (point-max))))
          (progn
            (unless zr-erc-views--selection-overlay
              (setq zr-erc-views--selection-overlay (make-overlay start end))
              (overlay-put zr-erc-views--selection-overlay 'face 'highlight)
              (overlay-put zr-erc-views--selection-overlay 'priority 100))
            (move-overlay zr-erc-views--selection-overlay start end)
            (when zr-erc-views-scroll-to-selection
              (dolist (window (get-buffer-window-list (current-buffer) nil t))
                (unless (pos-visible-in-window-p start window)
                  (set-window-start window start)))))
        (when zr-erc-views--selection-overlay
          (delete-overlay zr-erc-views--selection-overlay)
          (setq zr-erc-views--selection-overlay nil)))))
  (zr-erc-views--show-context))

(defun zr-erc-views--scroll-to-end (window)
  "Show the latest messages in WINDOW without changing focus."
  (with-selected-window window
    (goto-char (point-max))
    (recenter -1)))

(defun zr-erc-views--render (view)
  "Replace the current buffer with VIEW, preserving the reader's position.
Readers at the end follow new messages; readers elsewhere keep their
message and window position."
  (setq zr-erc-views--view view)
  (let* ((inhibit-read-only t)
         (buffer (current-buffer))
         (messages (zr-erc-views--selected view))
         (max-length zr-erc-views-message-max-length)
         (anchor (zr-erc-views--anchor (point)))
         (windows (mapcar (lambda (w) (list w (zr-erc-views--anchor (window-start w))
                                            (zr-erc-views--anchor (window-point w))))
                          (get-buffer-window-list (current-buffer) nil t))))
    (with-temp-buffer
      (setq-local zr-erc-views-message-max-length max-length)
      (zr-erc-views--insert view messages)
      (zr-erc-views--buttonize-links)
      (let ((contents (current-buffer)))
        (with-current-buffer buffer
          (zr-erc-views--replace-contents contents messages))))
    (goto-char (zr-erc-views--restore anchor))
    (dolist (entry windows)
      (pcase-let ((`(,window ,start ,position) entry))
        (if (nth 3 position)
            (zr-erc-views--scroll-to-end window)
          (set-window-point window (zr-erc-views--restore position))
          (set-window-start window (zr-erc-views--restore start) t))))
    (zr-erc-views--highlight-selection)
    (set-buffer-modified-p nil)))

(defvar zr-erc-views-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "n" #'next-line)
    (keymap-set map "p" #'previous-line)
    (keymap-set map "m" #'zr-erc-views-mentions)
    (keymap-set map "N" #'zr-erc-views-notifications)
    (keymap-set map "r" #'zr-erc-views-rules)
    (keymap-set map "g" #'zr-erc-views-refresh)
    (keymap-set map "RET" #'zr-erc-views-visit)
    map))

(easy-menu-define zr-erc-views-menu zr-erc-views-mode-map
  "ERC message views."
  '("ERC Views"
    ["Mentions" zr-erc-views-mentions t]
    ["Notifications" zr-erc-views-notifications t]
    ["Rules" zr-erc-views-rules t]
    ["Refresh" zr-erc-views-refresh t]))

(define-derived-mode zr-erc-views-mode special-mode "ERC Views"
  "Read ERC message streams independently of their display window.
RET visits the original message; buttons open links or visit message
headers.  Use m, N and r to switch streams, g to refresh and q to quit."
  (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t
              zr-erc-views--view zr-erc-views-default-view
              revert-buffer-function (lambda (&rest _) (zr-erc-views-refresh))))

;;;###autoload
(defun zr-erc-views-refresh ()
  "Refresh the view after changing rules or buffer-local settings."
  (interactive)
  (let ((buffer (if (derived-mode-p 'zr-erc-views-mode)
                    (current-buffer) zr-erc-views--buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (zr-erc-views--render zr-erc-views--view)))))

(defun zr-erc-views--update ()
  "Coalesce arrival updates for the view buffer."
  (setq zr-erc-views--timer nil)
  (zr-erc-views-refresh))

(defun zr-erc-views-mentions ()
  "Show the mentions view."
  (interactive) (zr-erc-views 'mentions))

(defun zr-erc-views-notifications ()
  "Show the notifications view."
  (interactive) (zr-erc-views 'notifications))

(defun zr-erc-views-rules ()
  "Show the rules view."
  (interactive) (zr-erc-views 'rules))

(defun zr-erc-views--reuse-buffer-window (buffer alist)
  "Reuse an ordinary window showing BUFFER, according to ALIST."
  (when-let* ((window (cl-find-if
                      (lambda (window)
                        (and (not (window-parameter window 'window-side))
                             (not (and (alist-get 'inhibit-same-window alist)
                                       (eq window (selected-window))))))
                      (get-buffer-window-list buffer nil
                                              (alist-get 'reusable-frames alist)))))
    (display-buffer-use-some-window
     buffer (cons (cons 'some-window (lambda (_buffer _alist) window)) alist))))

(defun zr-erc-views--display (buffer)
  "Display BUFFER according to `zr-erc-views-display'."
  (display-buffer
   buffer
   (pcase zr-erc-views-display
     ('side-window
      ;; Retain the protection when `window-toggle-side-windows' restores it.
      (dolist (parameter '(no-other-window no-delete-other-windows))
        (add-to-list 'window-persistent-parameters (cons parameter t)))
      `((display-buffer-in-side-window)
        (side . ,zr-erc-views-side) (slot . 0)
        (window-width . ,zr-erc-views-width)
        (window-height . ,zr-erc-views-height)
        (window-parameters . ((no-other-window . t)
                              (no-delete-other-windows . t)))))
     ('frame
      (let* ((predicate (lambda (frame) (frame-parameter frame 'zr-erc-views)))
             (frame (cl-find-if predicate (frame-list))))
        `((,@(when frame '(display-buffer-reuse-window))
           display-buffer-use-some-frame display-buffer-pop-up-frame)
          (reusable-frames . ,frame)
          (frame-predicate . ,predicate)
          (inhibit-switch-frame . t)
          (pop-up-frame-parameters
           . ,(cons (cons 'zr-erc-views (selected-frame))
                    zr-erc-views-frame-parameters)))))
     ('buffer '((zr-erc-views--reuse-buffer-window display-buffer-pop-up-window)))
     (_ (user-error "Unknown ERC views display: %s" zr-erc-views-display)))))

;;;###autoload
(defun zr-erc-views (&optional view)
  "Toggle the message view's display, enabling collection when opening.
With no VIEW, hide a displayed view or reopen the last selected stream;
the initial stream is `zr-erc-views-default-view'.  An explicit VIEW
always shows that stream.  With a prefix argument, prompt for VIEW.
`zr-erc-views-display' chooses a side window (on the right by default),
a separate frame or an ordinary buffer window.  Side windows survive
\\[delete-other-windows] and are skipped by \\[other-window].
Preserve the selected window.  Opening starts at the latest messages;
arrivals follow the bottom until you move up to read older messages.
Hiding keeps the buffer and message collection.  Return the view buffer."
  (interactive (list (when current-prefix-arg
                       (intern (completing-read "ERC view: "
                                                '("mentions" "notifications" "rules")
                                                nil t nil nil
                                                (symbol-name zr-erc-views-default-view))))))
  (if (and (null view) (buffer-live-p zr-erc-views--buffer)
           (get-buffer-window zr-erc-views--buffer t))
      (let ((window (selected-window)))
        (quit-windows-on zr-erc-views--buffer)
        (when (window-live-p window) (select-window window)))
    (setq view (or view
                   (and (buffer-live-p zr-erc-views--buffer)
                        (buffer-local-value 'zr-erc-views--view zr-erc-views--buffer))
                   zr-erc-views-default-view))
    (unless (assq view zr-erc-views--view-names) (user-error "Unknown ERC view: %s" view))
    (unless erc-zr-views-mode (erc-zr-views-mode 1))
    (setq zr-erc-views--buffer (get-buffer-create "*ERC Views*"))
    (with-current-buffer zr-erc-views--buffer
      (unless (derived-mode-p 'zr-erc-views-mode) (zr-erc-views-mode))
      (zr-erc-views--render view))
    (save-selected-window
      (zr-erc-views--display zr-erc-views--buffer)
      (with-current-buffer zr-erc-views--buffer
        (goto-char (point-max))
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (zr-erc-views--scroll-to-end window)))))
  zr-erc-views--buffer)

;;;###autoload (autoload 'erc-zr-views-mode "zr-erc-views" nil t)
(define-erc-module zr-views nil
  "Collect ERC messages for three views.
Disabling removes hooks and releases the shared history and markers."
  ((unless (erc-get-hook "BATCH")
     (puthash "BATCH" 'erc-server-BATCH-functions erc-server-responses))
   (add-hook 'erc-mode-hook #'zr-erc-views--setup)
   (add-hook 'erc--server-post-connect-hook #'zr-erc-views--negotiate)
   (erc-buffer-do #'zr-erc-views--setup)
   (add-hook 'erc-insert-post-hook #'zr-erc-views--remember 100)
   (add-hook 'erc-send-post-hook #'zr-erc-views--sent 90)
   (add-hook 'zr-erc-display-refresh-hook #'zr-erc-views-refresh)
   (keymap-set erc-track-minor-mode-map "<remap> <erc-track-switch-buffer>"
               #'zr-erc-track-switch-buffer))
  ((remove-hook 'erc-mode-hook #'zr-erc-views--setup)
   (remove-hook 'erc--server-post-connect-hook #'zr-erc-views--negotiate)
   (erc-buffer-do #'zr-erc-views--setup)
   (remove-hook 'erc-insert-post-hook #'zr-erc-views--remember)
   (remove-hook 'erc-send-post-hook #'zr-erc-views--sent)
   (remove-hook 'zr-erc-display-refresh-hook #'zr-erc-views-refresh)
   (keymap-unset erc-track-minor-mode-map "<remap> <erc-track-switch-buffer>")
   (when zr-erc-views--timer (cancel-timer zr-erc-views--timer))
   (setq zr-erc-views--timer nil)
   (mapc #'zr-erc-views--forget zr-erc-views--messages)
   (setq zr-erc-views--messages nil)
   (zr-erc-views-refresh)))

(provide 'zr-erc-views)
;;; zr-erc-views.el ends here
