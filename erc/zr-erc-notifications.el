;;; zr-erc-notifications.el --- ERC relay notifications -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; Enable `erc-zr-notifications-mode' alongside ERC's `match' and
;; `notifications' modules.  Recognize IRCv3 relay senders with Unicode or
;; reserved separators, suppress notifications for history playback and our
;; own echoed messages, and configure settings with message selectors.
;; Enabled display modules can format notification nicknames and bodies.
;; Android notifications use a stable group per network, target and urgency.
;; Loading this file does not enable any module.

;;; Code:

(require 'zr-erc-common)
(require 'erc-desktop-notifications)

(defvar erc-zr-notifications-mode)

(defgroup zr-erc-notifications nil
  "ERC notification settings and relay sender recognition."
  :group 'erc)

(defcustom zr-erc-notifications-rules nil
  "Ordered notification settings; later matching rules override earlier ones.
Each rule has an optional :selector understood by
`zr-erc-selector-match-p', :notify, :urgency (low, normal or critical),
:group, :replaces-id and :break.  Only explicitly present settings override
earlier ones.
Non-nil :break stops after a matching rule.
Selectors can match :target for channel or query names, :network, :server,
:sender, :body, :rendered and :tags.  Sender identities and bodies come from
the original message, before display replacements; :rendered is the
formatted body.
Nil :selector matches every notification.  :notify defaults to t; nil
suppresses matching notifications.  History playback and our own echoes
are always suppressed.
Urgency defaults to normal.  Android's default group includes the network
or server, target and urgency.  An explicit :group overrides that name;
use one fixed urgency for each explicit group because Android retains
the group's importance in system settings.
By default each conversation buffer retains its own backend notification ID
for replacement.  An explicit :replaces-id overrides that ID for the rule;
nil requests a new notification each time.  Explicit replacements do not
change the conversation's default replacement ID.
This option supports buffer-local values."
  :type 'sexp
  :group 'zr-erc-notifications)

(defcustom zr-erc-notifications-format-functions nil
  "Functions tried to format an ERC notification's nickname and body.
Each function receives the nickname, formatted body and original
`zr-erc-context'.  Return a list (NICK BODY) to use for display, or nil to
try the next function.  Notification rules run before these functions.
`erc-zr-display-mode' installs a buffer-local function to apply its rules."
  :type 'hook
  :group 'zr-erc-notifications)

(defvar zr-erc-notifications--settings nil
  "Settings dynamically bound while sending an ERC notification.
Temporary backend wrappers read this binding so nested sends use their
own settings.")

(defvar zr-erc-notifications--nick nil
  "Original and displayed nickname pair for the current notification.
Backend wrappers bind this to nil after formatting, so routing and nested
sends cannot replace a nickname twice.")

(defvar-local zr-erc-notifications--last-id nil
  "Last backend notification ID for this conversation's default replacement.")

(defvar-local zr-erc-notifications--history-batches nil
  "Hash table of active history batch IDs in this server buffer.
Nested batches inherit their parent's history status.")

(defun zr-erc-notifications--batch (_process parsed)
  "Observe history BATCH boundaries in PARSED without consuming them."
  (let* ((args (erc-response.command-args parsed))
         (marker (car args))
         (id (and marker (> (length marker) 1) (substring marker 1))))
    (when id
      (cond
       ((string-prefix-p "+" marker)
        (unless zr-erc-notifications--history-batches
          (setq zr-erc-notifications--history-batches
                (make-hash-table :test #'equal)))
        (if (or (member (cadr args) '("chathistory" "znc.in/playback"))
                (gethash (cdr (assoc "batch" (zr-erc-message-tags parsed)))
                         zr-erc-notifications--history-batches))
            (puthash id t zr-erc-notifications--history-batches)
          (remhash id zr-erc-notifications--history-batches)))
       ((and (string-prefix-p "-" marker)
             zr-erc-notifications--history-batches)
        (remhash id zr-erc-notifications--history-batches)))))
  nil)

(defun zr-erc-notifications--history-p ()
  "Return non-nil if the current message belongs to a history batch."
  (when-let* ((id (cdr (assoc "batch" (zr-erc-message-tags erc--parsed-response))))
              (server (erc-server-buffer))
              ((buffer-live-p server)))
    (with-current-buffer server
      (and zr-erc-notifications--history-batches
           (gethash id zr-erc-notifications--history-batches)))))

(defun zr-erc-notifications--reset (&rest _)
  "Discard history batch state for this connection."
  (setq zr-erc-notifications--history-batches nil))

(defun zr-erc-notifications--setup ()
  "Install or remove history tracking in the current ERC server buffer."
  (when (erc--server-buffer-p)
    (if erc-zr-notifications-mode
        (progn
          ;; Observe boundaries before multiline consumes and reconstructs them.
          (add-hook (erc-get-hook "BATCH") #'zr-erc-notifications--batch -100 t)
          (add-hook 'erc-disconnected-hook #'zr-erc-notifications--reset nil t)
          (when erc-server-connected
            (erc-server-send "CAP REQ :batch" t)))
      (remove-hook (erc-get-hook "BATCH") #'zr-erc-notifications--batch t)
      (remove-hook 'erc-disconnected-hook #'zr-erc-notifications--reset t)
      (zr-erc-notifications--reset))))

(defun zr-erc-notifications--negotiate ()
  "Request history batch markers before the opening login exchange."
  (zr-erc-notifications--reset)
  (zr-erc-notifications--setup)
  (erc-server-send "CAP REQ :batch" t)
  ;; SASL owns CAP END when authentication is in progress.
  (unless (bound-and-true-p erc-sasl-mode)
    (erc-server-send "CAP END" t)))

(defun zr-erc-notifications--parsed-nick (original parsed)
  "Recognize a relay sender in PARSED when ORIGINAL rejects its nickname."
  (or (funcall original parsed)
      (save-match-data
        (when-let* (((erc-response-p parsed))
                    ((member (erc-response.command parsed) '("PRIVMSG" "NOTICE")))
                    (tags (zr-erc-message-tags parsed))
                    ((assoc "relaymsg" tags))
                    (sender (erc-response.sender parsed))
                    ((stringp sender))
                    ((string-match-p
                      "\\`[^!@[:space:][:cntrl:]]+![^@[:space:][:cntrl:]]*@[^[:space:][:cntrl:]]+\\'"
                      sender)))
          ;; ERC's helper returns the entire nick!user@host prefix.
          sender))))

(defun zr-erc-notifications--settings (nick text)
  "Return notification settings for NICK and TEXT in this conversation."
  (let* ((context (zr-erc-context erc--parsed-response text))
         (context (plist-put context :sender (or (plist-get context :sender) nick)))
         (settings (list :notify t :urgency 'normal))
         (network (or (plist-get context :network) (plist-get context :server)))
         (target (or (plist-get context :target) (buffer-name)))
         stopped)
    (cl-loop for rule in zr-erc-notifications-rules
             until stopped
             when (zr-erc-selector-match-p (plist-get rule :selector) context)
             do (dolist (key '(:notify :urgency :group :replaces-id))
                  (when (plist-member rule key)
                    (setq settings (plist-put settings key (plist-get rule key)))))
             and do (setq stopped (plist-get rule :break)))
    (let ((urgency (or (plist-get settings :urgency) 'normal)))
      (setq settings (plist-put settings :urgency urgency))
      (plist-put settings :group
                 (or (plist-get settings :group)
                     (format "ERC %s%s (%s)"
                             (if network (concat network " ") "") target urgency))))))

(defun zr-erc-notifications--skip-p (match)
  "Suppress MATCH for history, our own echoes or disabled notification rules."
  (or (zr-erc-notifications--history-p)
      (when-let* ((nick (erc-match-nick match)))
        (erc-current-nick-p nick))
      (not (plist-get
            (zr-erc-notifications--settings
             (erc-match-nick match) (erc-match-get-message-body match))
            :notify))))

(defun zr-erc-notifications--notify (original &rest args)
  "Call ORIGINAL with formatted ARGS and this conversation's settings."
  (let* ((zr-erc-notifications--settings
          (zr-erc-notifications--settings (car args) (cadr args)))
         (custom-id (plist-member zr-erc-notifications--settings :replaces-id))
         (erc-notifications-last-notification
          (if custom-id
              (plist-get zr-erc-notifications--settings :replaces-id)
            zr-erc-notifications--last-id)))
    (when (and (not (zr-erc-notifications--history-p))
               (plist-get zr-erc-notifications--settings :notify))
      (let* ((context (zr-erc-context erc--parsed-response (cadr args)))
             (context (plist-put context :sender
                                 (or (plist-get context :sender) (car args))))
             (formatted (run-hook-with-args-until-success
                         'zr-erc-notifications-format-functions
                         (car args) (cadr args) context))
             (zr-erc-notifications--nick
              (and formatted (cons (car args) (car formatted))))
             ;; Keep the original nickname for ERC's conversation routing.
             (args (if formatted
                       (cons (car args) (cons (cadr formatted) (cddr args)))
                     args))
             (notifications (symbol-function 'notifications-notify))
             (android (symbol-function 'android-notifications-notify)))
        (cl-letf (((symbol-function 'notifications-notify)
                   (lambda (&rest options)
                     (let ((options (zr-erc-notifications--arguments options))
                           (zr-erc-notifications--nick nil))
                       (apply notifications options))))
                  ((symbol-function 'android-notifications-notify)
                   ;; Keep the native function undefined on non-Android builds.
                   (and android
                        (lambda (&rest options)
                          (let ((options (zr-erc-notifications--arguments options t))
                                (zr-erc-notifications--nick nil))
                            (apply android options))))))
          (prog1 (apply original args)
            ;; OSC returns t without an ID; failed backends can return nil.
            (when (and (not custom-id)
                       (or (integerp erc-notifications-last-notification)
                           (stringp erc-notifications-last-notification)))
              (setq zr-erc-notifications--last-id erc-notifications-last-notification))))))))

(defun zr-erc-notifications--arguments (options &optional android)
  "Apply ERC settings and the displayed nickname to OPTIONS.
Also apply the notification group on ANDROID."
  (let ((options (plist-put (copy-sequence options) :urgency
                            (plist-get zr-erc-notifications--settings :urgency))))
    (when zr-erc-notifications--nick
      (let ((original (erc-compat--xml-escape-string (car zr-erc-notifications--nick) t))
            (displayed (erc-compat--xml-escape-string (cdr zr-erc-notifications--nick) t))
            (title (plist-get options :title)))
        (when (and title (or (equal title original)
                             (string-prefix-p (concat original " in ") title)))
          (setq options (plist-put options :title
                                   (concat displayed (substring title (length original))))))))
    (if android
        (plist-put options :group (plist-get zr-erc-notifications--settings :group))
      options)))

(defconst zr-erc-notifications--advices
  '((erc-get-parsed-vector-nick :around zr-erc-notifications--parsed-nick)
    (erc-notifications-notify :around zr-erc-notifications--notify)))

;;;###autoload (autoload 'erc-zr-notifications-mode "zr-erc-notifications" nil t)
(define-erc-module zr-notifications nil
  "Recognize relay senders, suppress history and echoes, configure notifications.
Use alongside ERC's `match' and `notifications' modules.  Android groups
include the network, conversation and urgency unless overridden by a rule."
  ((unless (erc-get-hook "BATCH")
     (puthash "BATCH" 'erc-server-BATCH-functions erc-server-responses))
   (add-hook 'erc-mode-hook #'zr-erc-notifications--setup)
   (add-hook 'erc--server-post-connect-hook #'zr-erc-notifications--negotiate)
   (erc-buffer-do #'zr-erc-notifications--setup)
   (add-hook 'erc-desktop-notifications-skip-predicates #'zr-erc-notifications--skip-p)
   (pcase-dolist (`(,function ,where ,advice) zr-erc-notifications--advices)
     (advice-add function where advice)))
  ((remove-hook 'erc-mode-hook #'zr-erc-notifications--setup)
   (remove-hook 'erc--server-post-connect-hook #'zr-erc-notifications--negotiate)
   (erc-buffer-do #'zr-erc-notifications--setup)
   (remove-hook 'erc-desktop-notifications-skip-predicates #'zr-erc-notifications--skip-p)
   (pcase-dolist (`(,function ,_where ,advice) zr-erc-notifications--advices)
     (advice-remove function advice))))

(provide 'zr-erc-notifications)
;;; zr-erc-notifications.el ends here
