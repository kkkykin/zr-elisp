;;; zr-erc-views.el --- Message views for ERC and Speedbar -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Enable `erc-zr-views-mode' to collect conversation messages.  Use
;; `zr-erc-views' for a single ordinary buffer, or `zr-erc-views-speedbar'
;; for Speedbar.  Both offer mentions, notifications, rules and channel
;; views.  Notifications, like Ement's default log, include incoming
;; messages in open conversations; this is independent of desktop alerts.
;; Source conversations with zr-display enabled also format these views.
;; Both displays wrap visually to their own window widths.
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
  :type '(choice (const rules) (const mentions) (const notifications) (const channel))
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
All four views share this history.  Collection starts when the module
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
(defvar zr-erc-views--channel nil)
(defvar zr-erc-views--previous-display nil)
(defvar-local zr-erc-views--view zr-erc-views-default-view)
(defvar-local zr-erc-views--batches nil)
(defvar-local zr-erc-views--speedbar-settings nil)

(cl-defstruct (zr-erc-views--message (:constructor zr-erc-views--make-message))
  context body time marker id mention notification)

(defconst zr-erc-views--displays
  '((mentions . "ERC Mentions") (notifications . "ERC Notifications")
    (rules . "ERC Rules") (channel . "ERC Channel")))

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
            (let* ((rendered (buffer-substring-no-properties (point-min) (point-max)))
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
                   (body-end (1- (point-max)))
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
        ('rules (zr-erc-views--rules-p (zr-erc-views--message-context message)))
        ('channel (and (buffer-live-p zr-erc-views--channel)
                       (eq zr-erc-views--channel
                           (marker-buffer (zr-erc-views--message-marker message)))))))
    zr-erc-views--messages)))

(defun zr-erc-views--body (body)
  "Interpret BODY's IRC styles for a buffer without font locking."
  (save-match-data
    (let* ((erc-beep-p nil)
           (text (erc-controls-interpret body))
           (position 0))
      (while (< position (length text))
        (let ((end (next-single-property-change position 'font-lock-face text
                                                (length text))))
          (when-let* ((face (get-text-property position 'font-lock-face text)))
            (put-text-property position end 'face face text))
          (setq position end)))
      text)))

(defun zr-erc-views--label (message)
  "Format MESSAGE identically for the two displays."
  (let* ((context (zr-erc-views--message-context message))
         (body (zr-erc-views--message-body message))
         (body (cond ((and (string-prefix-p "\1ACTION " body)
                           (string-suffix-p "\1" body))
                      (concat "* " (substring body 8 -1)))
                     ((plist-get context :action) (concat "* " body))
                     (t body)))
         (body (zr-erc-views--body body))
         (nick (plist-get context :sender))
         (source (marker-buffer (zr-erc-views--message-marker message)))
         (formatted (when (buffer-live-p source)
                      (with-current-buffer source
                        (save-match-data
                          (run-hook-with-args-until-success
                           'zr-erc-views-format-functions nick body context)))))
         (nick (if formatted (car formatted) nick))
         (body (if formatted (cadr formatted) body))
         (body (if (and zr-erc-views-message-max-length
                        (> (length body) zr-erc-views-message-max-length))
                   (if (zerop zr-erc-views-message-max-length) ""
                     (concat (substring body 0 (1- zr-erc-views-message-max-length)) "…"))
                 body)))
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

(defun zr-erc-views-visit ()
  "Visit the original ERC message at point."
  (interactive)
  (if-let* ((message (get-text-property (point) 'zr-erc-views-message)))
      (zr-erc-views--visit message)
    (user-error "No ERC message at point")))

(defun zr-erc-views--speedbar-view ()
  "Return the selected ERC Speedbar view, or nil."
  (car (rassoc speedbar-initial-expansion-list-name zr-erc-views--displays)))

(defun zr-erc-views--insert (view speedbar)
  "Insert VIEW's messages, using Speedbar buttons when SPEEDBAR is non-nil."
  (insert (format "%s%s%s\n\nn/p next/previous line\nm mentions  N notifications  r rules  c channel\n\n"
                  (cdr (assq view zr-erc-views--displays))
                  (if (and (eq view 'channel) (buffer-live-p zr-erc-views--channel))
                      (concat ": " (buffer-name zr-erc-views--channel)) "")
                  (if erc-zr-views-mode "" " (collection disabled)")))
  (let ((messages (zr-erc-views--selected view)))
    (unless messages (insert "No messages.\n"))
    (dolist (message messages)
      (let ((start (point)) (label (zr-erc-views--label message)))
        (if speedbar
            (speedbar-insert-button label t 'highlight
                                    #'zr-erc-views--speedbar-button message)
          (insert-text-button label 'type 'zr-erc-views-message
                              'zr-erc-views-message message)
          (insert "\n"))
        (put-text-property start (point) 'zr-erc-views-message message)))))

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
    (if at-end (point-max)
      (if-let* ((start (and message (text-property-any (point-min) (point-max)
                                                      'zr-erc-views-message message))))
          (min (+ start offset)
               (1- (next-single-property-change start 'zr-erc-views-message
                                               nil (point-max))))
        (min position (point-max))))))

(defun zr-erc-views--render (view &optional speedbar)
  "Replace the current buffer with VIEW, preserving the reader's position.
SPEEDBAR selects Speedbar's button protocol.  Readers at the end follow
new messages; readers elsewhere keep their message and window position."
  (let* ((inhibit-read-only t)
         (anchor (zr-erc-views--anchor (point)))
         (windows (mapcar (lambda (w) (list w (zr-erc-views--anchor (window-start w))
                                           (zr-erc-views--anchor (window-point w))))
                          (get-buffer-window-list (current-buffer) nil t))))
    (erase-buffer)
    (zr-erc-views--insert view speedbar)
    (goto-char (zr-erc-views--restore anchor))
    (dolist (entry windows)
      (pcase-let ((`(,window ,start ,position) entry))
        (set-window-point window (zr-erc-views--restore position))
        (unless (nth 3 position)
          (set-window-start window (zr-erc-views--restore start) t))))))

(defvar zr-erc-views-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "n" #'next-line)
    (keymap-set map "p" #'previous-line)
    (keymap-set map "m" #'zr-erc-views-mentions)
    (keymap-set map "N" #'zr-erc-views-notifications)
    (keymap-set map "r" #'zr-erc-views-rules)
    (keymap-set map "c" #'zr-erc-views-channel)
    (keymap-set map "g" #'zr-erc-views-refresh)
    (keymap-set map "RET" #'zr-erc-views-visit)
    map))

(define-derived-mode zr-erc-views-mode special-mode "ERC Views"
  "Display an ERC message stream; RET visits the original message."
  (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t))

(defvar zr-erc-views-speedbar-key-map
  (let ((map (speedbar-make-specialized-keymap)))
    (keymap-set map "n" #'speedbar-next)
    (keymap-set map "p" #'speedbar-prev)
    (set-keymap-parent map (make-composed-keymap zr-erc-views-mode-map
                                               (keymap-parent map)))
    map))

(defvar zr-erc-views-speedbar-menu-items
  '(["Mentions" zr-erc-views-mentions t]
    ["Notifications" zr-erc-views-notifications t]
    ["Rules" zr-erc-views-rules t]
    ["Channel..." zr-erc-views-channel t]
    ["Refresh" zr-erc-views-refresh t]))

(defun zr-erc-views--speedbar-buttons (_directory _depth)
  "Insert the selected ERC stream as a Speedbar expansion list."
  (when-let* ((view (zr-erc-views--speedbar-view)))
    (zr-erc-views--insert view t)))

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

(defun zr-erc-views--choose-channel ()
  "Choose a live ERC conversation, using the current one when possible."
  (setq zr-erc-views--channel
        (if (zr-erc-views--conversation-p) (current-buffer)
          (let ((buffers (cl-remove-if-not
                          (lambda (buffer)
                            (with-current-buffer buffer (zr-erc-views--conversation-p)))
                          (buffer-list))))
            (unless buffers (user-error "No ERC channel or query buffers"))
            (get-buffer (completing-read "ERC conversation: "
                                         (mapcar #'buffer-name buffers) nil t))))))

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

(defun zr-erc-views-channel ()
  "Choose and show one ERC channel or query in the current frontend."
  (interactive)
  (zr-erc-views--choose-channel)
  (zr-erc-views--select 'channel))

;;;###autoload
(defun zr-erc-views (&optional view)
  "Show VIEW in the single ordinary buffer *ERC Views*.
VIEW is rules, mentions, notifications or channel, defaulting to
`zr-erc-views-default-view'.  With a prefix argument, prompt for it.
Enable collection if needed."
  (interactive (list (when current-prefix-arg
                       (intern (completing-read "ERC view: "
                                                '("mentions" "notifications" "rules" "channel")
                                                nil t nil nil
                                                (symbol-name zr-erc-views-default-view))))))
  (setq view (or view zr-erc-views-default-view))
  (unless (assq view zr-erc-views--displays) (user-error "Unknown ERC view: %s" view))
  (when (and (eq view 'channel) (not (buffer-live-p zr-erc-views--channel)))
    (zr-erc-views--choose-channel))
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
                                                '("mentions" "notifications" "rules" "channel")
                                                nil t nil nil
                                                (symbol-name zr-erc-views-default-view))))))
  (setq view (or view zr-erc-views-default-view))
  (unless (assq view zr-erc-views--displays) (user-error "Unknown ERC view: %s" view))
  (when (and (eq view 'channel) (not (buffer-live-p zr-erc-views--channel)))
    (zr-erc-views--choose-channel))
  (unless erc-zr-views-mode (erc-zr-views-mode 1))
  (unless (zr-erc-views--speedbar-view)
    (setq zr-erc-views--previous-display speedbar-initial-expansion-list-name))
  (speedbar 1)
  (speedbar-change-initial-expansion-list (cdr (assq view zr-erc-views--displays)))
  (zr-erc-views--speedbar-sync)
  (speedbar-get-focus))

;;;###autoload (autoload 'erc-zr-views-mode "zr-erc-views" nil t)
(define-erc-module zr-views nil
  "Collect ERC messages for four ordinary-buffer and Speedbar views.
Disabling removes hooks and releases the shared history and markers."
  ((unless (erc-get-hook "BATCH")
     (puthash "BATCH" 'erc-server-BATCH-functions erc-server-responses))
   (add-hook 'erc-mode-hook #'zr-erc-views--setup)
   (add-hook 'erc--server-post-connect-hook #'zr-erc-views--negotiate)
   (erc-buffer-do #'zr-erc-views--setup)
   (add-hook 'erc-insert-post-hook #'zr-erc-views--remember 90)
   (add-hook 'erc-send-post-hook #'zr-erc-views--sent 90)
   (add-hook 'zr-erc-display-refresh-hook #'zr-erc-views-refresh)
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
   (when zr-erc-views--timer (cancel-timer zr-erc-views--timer))
   (setq zr-erc-views--timer nil)
   (mapc #'zr-erc-views--forget zr-erc-views--messages)
   (setq zr-erc-views--messages nil zr-erc-views--channel nil)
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
