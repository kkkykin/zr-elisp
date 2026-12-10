;;; zr-erc-multiline.el --- IRCv3 multiline for ERC -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; Keywords: comm

;;; Commentary:
;; (require 'zr-erc-multiline)
;; M-x erc-zr-multiline-mode enables sending in the current ERC buffer.
;; Alternatively, add zr-multiline to erc-modules before connecting.
;; Insert newlines with C-q C-j, then submit the whole message with RET.
;; Reception is connection-wide because IRC capabilities are connection-wide.
;; Implements draft/multiline as used by Ergo, including concat fragments,
;; blank lines, capability limits, and reply tags on the opening BATCH.
;; With fill-wrap, align physical continuation lines with the message body.
;; Unsupported servers retain ERC's ordinary sending behavior.

;;; Code:
(require 'zr-erc-common)

(defgroup zr-erc-multiline nil "IRCv3 multiline messages." :group 'erc)
(defcustom zr-erc-multiline-timeout 30
  "Seconds to retain an unfinished incoming multiline batch."
  :type 'number :group 'zr-erc-multiline)
(defcustom zr-erc-multiline-max-bytes 65536
  "Maximum bytes to retain in an incoming multiline batch."
  :type 'integer :group 'zr-erc-multiline)
(defcustom zr-erc-multiline-max-fragments 256
  "Maximum fragments to retain in an incoming multiline batch."
  :type 'integer :group 'zr-erc-multiline)
(defcustom zr-erc-multiline-max-batches 16
  "Maximum concurrent incoming multiline batches on one connection."
  :type 'integer :group 'zr-erc-multiline)
(defcustom zr-erc-multiline-compose-method #'zr-erc-multiline-compose-org
  "Function that selects the major mode for editing a draft.
Called without arguments in a new compose buffer.  The built-in methods
use `org-mode' or `markdown-ts-mode'.  This option supports buffer-local
values in an ERC conversation.  The editor returns source text to ERC
without exporting or sending it."
  :type '(choice (const :tag "Org" zr-erc-multiline-compose-org)
                 (const :tag "Markdown" zr-erc-multiline-compose-markdown)
                 function)
  :group 'zr-erc-multiline)
(defcustom zr-erc-multiline-compose-display-action
  '(display-buffer-below-selected (window-height . 0.35) (inhibit-same-window . t))
  "Display action used for a draft's compose buffer."
  :type 'sexp :group 'zr-erc-multiline)

(defvar erc-zr-multiline-mode)
(defvar erc-server-CAP-functions nil)
(defvar erc-server-BATCH-functions nil)
(defvar zr-erc-reply--outgoing nil)
(defvar zr-erc-multiline--delivering nil)
(defvar zr-erc-multiline--serial 0)
(defvar-local zr-erc-multiline--buffers nil)
(defvar-local zr-erc-multiline--installed nil)
(defvar-local zr-erc-multiline--caps nil)
(defvar-local zr-erc-multiline--offered nil)
(defvar-local zr-erc-multiline--pending nil)
(defvar-local zr-erc-multiline--discovering nil)
(defvar-local zr-erc-multiline--batches nil)
(defvar-local zr-erc-multiline--saved-hooks nil)
(defvar-local zr-erc-multiline--compose-buffer nil)
(defvar-local zr-erc-multiline--compose-context nil)

(cl-defstruct zr-erc-multiline--compose source process target input point)

(defvar zr-erc-multiline-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-x C-s") #'zr-erc-multiline-compose-finish)
    map)
  "Keymap used alongside the compose buffer's major mode.")

(define-minor-mode zr-erc-multiline-compose-mode
  "Edit an ERC draft in a separate buffer.
\<zr-erc-multiline-compose-mode-map>
\[zr-erc-multiline-compose-finish] writes the draft back to ERC's input area.
\[zr-erc-multiline-compose-cancel] closes the editor without changing that input."
  :lighter " ERC-Draft"
  :group 'zr-erc-multiline)

(declare-function zr-erc-completion-at-point "zr-erc-completion")
(declare-function zr-erc-upload--install "zr-erc-upload")
(declare-function zr-erc-upload--uninstall "zr-erc-upload")
(declare-function pcomplete-erc-nicks "erc-pcomplete" (&optional postfix ignore-self))
(declare-function pcomplete-erc-channels "erc-pcomplete")
(declare-function pcomplete-erc-commands "erc-pcomplete")
(declare-function markdown-ts-mode "markdown-ts-mode")
(declare-function treesit-ready-p "treesit" (language &optional quiet))
(defvar zr-erc-upload--jobs)

(defun zr-erc-multiline-compose-complete ()
  "Complete ordinary nicknames and channels from the draft's conversation."
  (when-let* ((source (zr-erc-input-conversation))
              ((not (eq source (current-buffer)))))
    (let* ((end (point))
           (begin (save-excursion (skip-chars-backward "^ \t\n\r") (point)))
           (begin (if (eq (char-after begin) ?@) (1+ begin) begin))
           (word (buffer-substring-no-properties begin end))
           (candidates (with-current-buffer source
                         (append (pcomplete-erc-nicks)
                                 (pcomplete-erc-channels)
                                 (and (string-prefix-p "/" word)
                                      (pcomplete-erc-commands))
                                 (and (not (erc-channel-p (erc-default-target)))
                                      (list (erc-default-target)))))))
      (when (and (< begin end) candidates)
        (list begin end (completion-table-case-fold candidates) :exclusive 'no)))))

(defun zr-erc-multiline--compose-killed ()
  "Release compose integration and the source buffer's reference to this editor."
  (when-let* ((context zr-erc-multiline--compose-context)
              (source (zr-erc-multiline--compose-source context))
              ((buffer-live-p source)))
    (let ((buffer (current-buffer)))
      (with-current-buffer source
        (when (eq zr-erc-multiline--compose-buffer buffer)
          (setq zr-erc-multiline--compose-buffer nil)))))
  (zr-erc-upload--uninstall))

(defun zr-erc-multiline--compose-init (context)
  "Initialize the current editor for CONTEXT after selecting its major mode."
  (require 'zr-erc-completion)
  (require 'zr-erc-upload)
  (require 'erc-pcomplete)
  (setq-local zr-erc-multiline--compose-context context
              zr-erc-input-source (zr-erc-multiline--compose-source context)
              header-line-format
              (format "Edit %s — C-x C-s: return draft"
                      (zr-erc-multiline--compose-target context)))
  (zr-erc-multiline-compose-mode 1)
  (add-hook 'completion-at-point-functions #'zr-erc-completion-at-point -90 t)
  (add-hook 'completion-at-point-functions #'zr-erc-multiline-compose-complete -80 t)
  (add-hook 'kill-buffer-hook #'zr-erc-multiline--compose-killed nil t)
  (zr-erc-upload--install))

(defun zr-erc-multiline--compose-set-mode (mode)
  "Select major MODE in the current editor while preserving its association."
  (unless zr-erc-multiline--compose-context
    (user-error "Open an ERC draft with M-RET first"))
  (when (bound-and-true-p zr-erc-upload--jobs)
    (user-error "Wait for pending uploads or cancel them before changing method"))
  (let ((context zr-erc-multiline--compose-context))
    (zr-erc-upload--uninstall)
    (unwind-protect (funcall mode)
      (zr-erc-multiline--compose-init context))))

;;;###autoload
(defun zr-erc-multiline-compose-org ()
  "Use `org-mode' to edit the current ERC draft.
Org source is retained when returning the draft to ERC.  Completion
and clipboard uploads remain available after changing the major mode."
  (interactive)
  (require 'org)
  (zr-erc-multiline--compose-set-mode #'org-mode))

;;;###autoload
(defun zr-erc-multiline-compose-markdown ()
  "Use `markdown-ts-mode' to edit the current ERC draft.
Markdown source is retained when returning the draft to ERC.  Completion
and clipboard uploads remain available after changing the major mode."
  (interactive)
  (unless zr-erc-multiline--compose-context
    (user-error "Open an ERC draft with M-RET first"))
  (unless (require 'markdown-ts-mode nil t)
    (user-error "markdown-ts-mode is unavailable in this Emacs"))
  (unless (treesit-ready-p '(markdown markdown-inline) t)
    (user-error "Install Markdown grammars with M-x markdown-ts-mode-install-parsers"))
  (zr-erc-multiline--compose-set-mode #'markdown-ts-mode))

;;;###autoload
(defun zr-erc-multiline-edit ()
  "Edit the current ERC input draft using `zr-erc-multiline-compose-method'.
Reopen the existing editor if this conversation already has one.  Finishing
returns the draft to ERC for review and normal RET submission."
  (interactive)
  (unless (and (derived-mode-p 'erc-mode) erc-zr-multiline-mode
               (erc-default-target) (markerp erc-input-marker)
               (eq (marker-buffer erc-input-marker) (current-buffer)))
    (user-error "Enable erc-zr-multiline-mode in an ERC conversation first"))
  (let ((source (current-buffer))
        (method zr-erc-multiline-compose-method)
        (action zr-erc-multiline-compose-display-action))
    (unless (buffer-live-p zr-erc-multiline--compose-buffer)
      (let* ((input (save-restriction
                      (widen) (buffer-substring erc-input-marker (point-max))))
             (context (make-zr-erc-multiline--compose
                       :source source :process erc-server-process :target (erc-default-target)
                       :input input :point (max 0 (- (point) erc-input-marker))))
             (buffer (generate-new-buffer (format "*ERC draft: %s*" (erc-default-target)))))
        (condition-case err
            (progn
              (with-current-buffer buffer
                ;; Helpers retain this value when their major mode resets locals.
                (zr-erc-multiline--compose-init context)
                (funcall method)
                (zr-erc-multiline--compose-init context)
                (insert input)
                (goto-char (min (point-max) (1+ (zr-erc-multiline--compose-point context))))
                (set-buffer-modified-p nil))
              (setq zr-erc-multiline--compose-buffer buffer))
          (error (kill-buffer buffer) (signal (car err) (cdr err))))))
    (pop-to-buffer zr-erc-multiline--compose-buffer action)))

(defun zr-erc-multiline--compose-at-point ()
  "Handle the input area as a compose action when multiline is enabled."
  (when (and (derived-mode-p 'erc-mode) erc-zr-multiline-mode
             (markerp erc-input-marker)
             (eq (marker-buffer erc-input-marker) (current-buffer))
             (>= (point) erc-input-marker))
    (call-interactively #'zr-erc-multiline-edit)
    t))

(defun zr-erc-multiline--compose-check ()
  "Check the editor's association and return its original conversation."
  (unless (and zr-erc-multiline-compose-mode zr-erc-multiline--compose-context)
    (user-error "This buffer is not editing an ERC draft"))
  (let* ((context zr-erc-multiline--compose-context)
         (source (zr-erc-multiline--compose-source context)))
    (unless (buffer-live-p source) (user-error "Original ERC conversation was closed"))
    (with-current-buffer source
      (unless (and (derived-mode-p 'erc-mode)
                   (eq erc-server-process (zr-erc-multiline--compose-process context))
                   (equal (erc-default-target) (zr-erc-multiline--compose-target context))
                   (markerp erc-input-marker)
                   (eq (marker-buffer erc-input-marker) source))
        (user-error "Original ERC connection or target changed")))
    source))

(defun zr-erc-multiline--compose-close (source)
  "Close the current editor and return to live SOURCE when available."
  (let ((buffer (current-buffer)))
    (quit-windows-on buffer)
    (kill-buffer buffer)
    (when (buffer-live-p source) (pop-to-buffer source))))

;;;###autoload
(defun zr-erc-multiline-compose-finish ()
  "Write the edited draft back to its original ERC input area.
Keep the editor open if the conversation changed or its input was edited
independently.  Pending uploads must finish or be cancelled first."
  (interactive)
  (when (bound-and-true-p zr-erc-upload--jobs)
    (user-error "Wait for pending uploads or cancel them before finishing"))
  (let* ((source (zr-erc-multiline--compose-check))
         (context zr-erc-multiline--compose-context)
         (body (save-restriction (widen) (buffer-string)))
         (offset (save-restriction (widen) (- (point) (point-min)))))
    (with-current-buffer source
      (save-restriction
        (widen)
        (unless (equal (erc-user-input)
                       (substring-no-properties (zr-erc-multiline--compose-input context)))
          (user-error "ERC input changed while this draft was being edited"))
        (let ((inhibit-read-only t))
          (delete-region erc-input-marker (point-max))
          (goto-char (point-max))
          (insert body)
          (goto-char (min (point-max) (+ erc-input-marker offset))))))
    (zr-erc-multiline--compose-close source)))

;;;###autoload
(defun zr-erc-multiline-compose-cancel ()
  "Close the editor and cancel uploads, retaining the original ERC input."
  (interactive)
  (unless zr-erc-multiline--compose-context
    (user-error "This buffer is not editing an ERC draft"))
  (zr-erc-multiline--compose-close
   (zr-erc-multiline--compose-source zr-erc-multiline--compose-context)))

(cl-defstruct zr-erc-multiline--batch start process originals parts bytes timer)

(cl-defmethod erc--parse-message-tags :around
  (string &context (zr-erc-multiline--installed (eql t)))
  "Parse STRING in ERC's modern tag format on multiline connections."
  (if (eq erc-tags-format 'legacy)
      (cl-call-next-method)
    (mapcar (lambda (pair) (cons (intern (car pair)) (cdr pair)))
            (zr-erc-parse-tags string))))

(defun zr-erc-multiline--wanted-p ()
  "Whether any buffer still wants multiline on this connection."
  (setq zr-erc-multiline--buffers
        (cl-delete-if-not
         (lambda (buffer)
           (and (buffer-live-p buffer)
                (buffer-local-value 'erc-zr-multiline-mode buffer)))
         zr-erc-multiline--buffers)))

(defun zr-erc-multiline--request (name)
  "Request capability NAME once in this server buffer."
  (unless (member name zr-erc-multiline--pending)
    (push name zr-erc-multiline--pending)
    (erc-server-send (concat "CAP REQ :" name))))

(defun zr-erc-multiline--request-offered ()
  "Request multiline after its batch dependency has been acknowledged."
  (if (zr-erc-multiline--wanted-p)
      (when (assoc "draft/multiline" zr-erc-multiline--offered)
        (dolist (name '("batch" "draft/multiline"))
          (when (and (assoc name zr-erc-multiline--offered)
                     (not (member name zr-erc-multiline--caps))
                     (or (equal name "batch")
                         (member "batch" zr-erc-multiline--caps)))
            (zr-erc-multiline--request name))))
    ;; Leave the shared batch capability available to other modules.
    (when (member "draft/multiline" zr-erc-multiline--caps)
      (zr-erc-multiline--request "-draft/multiline"))))

(defun zr-erc-multiline--negotiate (&rest _)
  "Discover capabilities after registration, independently of SASL."
  (when (and (zr-erc-multiline--wanted-p) (not zr-erc-multiline--discovering))
    (setq zr-erc-multiline--offered nil zr-erc-multiline--discovering t)
    (erc-server-send "CAP LS 302" t)
    (erc-server-send "CAP LIST" t)))

(defun zr-erc-multiline--cap (_process parsed)
  "Observe capability replies in PARSED without consuming them."
  (let* ((args (erc-response.command-args parsed))
         (command (nth 1 args)))
    (dolist (token (split-string (erc-response.contents parsed) " " t))
      (let* ((sep (string-search "=" token))
             (name (substring token 0 sep))
             (value (and sep (substring token (1+ sep))))
             (remove (string-prefix-p "-" name)))
        (setq name (string-remove-prefix "-" name))
        (pcase command
          ((or "LS" "NEW")
           (setf (alist-get name zr-erc-multiline--offered nil nil #'equal)
                 value))
          ((or "ACK" "NAK" "DEL" "LIST")
           (setq zr-erc-multiline--pending
                 (delete (concat (and remove "-") name)
                         zr-erc-multiline--pending))
           (cond
            ((equal command "NAK") nil)
            ((or remove (equal command "DEL"))
             (setq zr-erc-multiline--caps (delete name zr-erc-multiline--caps))
             (when (equal command "DEL")
               (setq zr-erc-multiline--offered
                     (assoc-delete-all name zr-erc-multiline--offered))))
            (t (cl-pushnew name zr-erc-multiline--caps :test #'equal)))))))
    (when (or (and (member command '("LS" "NEW"))
                   (not (equal (nth 2 args) "*")))
              (equal command "ACK"))
      (when (equal command "LS") (setq zr-erc-multiline--discovering nil))
      (zr-erc-multiline--request-offered)))
  nil)

(defun zr-erc-multiline--active-p ()
  "Whether this buffer can send multiline on its connection."
  (and erc-zr-multiline-mode
       (erc-default-target)
       (erc-server-buffer-live-p)
       (erc-with-server-buffer
         (and (member "batch" zr-erc-multiline--caps)
              (member "draft/multiline" zr-erc-multiline--caps)
              (not (member "-draft/multiline" zr-erc-multiline--pending))))))

(defun zr-erc-multiline--coding (target)
  "Return the outgoing coding system for TARGET, with Unix line endings."
  (let ((coding (erc-coding-system-for-target target)))
    (coding-system-change-eol-conversion
     (if (consp coding) (car coding) coding) 'unix)))

(defun zr-erc-multiline--command-p (text)
  "Whether TEXT starts with an ERC slash command."
  (save-match-data
    (and (string-match erc-command-regexp text) (zerop (match-beginning 0)))))

(defun zr-erc-multiline--prepare (state)
  "Interpret commands only on STATE's first line when multiline is available."
  (when (zr-erc-multiline--active-p)
    (setf (erc--input-split-cmdp state)
          (zr-erc-multiline--command-p (erc--input-split-string state)))))

(defun zr-erc-multiline--fragments (text target)
  "Split TEXT for TARGET into (TEXT . CONCAT) fragments without data loss."
  (let* ((coding (zr-erc-multiline--coding target))
         (user (erc-get-server-user (erc-current-nick)))
         (source (format ":%s!%s@%s " (erc-current-nick)
                         (or (and user (erc-server-user-login user))
                             erc-session-username (make-string 20 ?u))
                         (or (and user (erc-server-user-host user))
                             (make-string 63 ?h))))
         (limit (min (if (> erc-split-line-length 0) erc-split-line-length 440)
                     (- 510 (string-bytes
                             (encode-coding-string
                              (concat source "PRIVMSG " target " :") coding)))))
         fragments)
    (when (<= limit 0) (user-error "IRC target leaves no space for message text"))
    (dolist (line (split-string text erc--input-line-delim-regexp))
      (let ((start 0) (end 0) (bytes 0) concat)
        (while (< end (length line))
          (let ((size (string-bytes
                       (encode-coding-string (substring line end (1+ end)) coding))))
            (when (> size limit) (user-error "Character exceeds IRC line limit"))
            (when (> (+ bytes size) limit)
              (push (cons (substring line start end) concat) fragments)
              (setq start end bytes 0 concat t))
            (cl-incf bytes size)
            (cl-incf end)))
        (push (cons (substring line start) concat) fragments)))
    (nreverse fragments)))

(defun zr-erc-multiline--validate (text target fragments)
  "Check TEXT for TARGET and FRAGMENTS against the advertised limits."
  (when (or (string-empty-p text)
            (cl-every (lambda (part) (string-empty-p (car part))) fragments))
    (user-error "Multiline message is empty"))
  (when (string-match-p "[\0\C-a]" text)
    (user-error "Multiline chat cannot contain NUL or CTCP delimiters"))
  (let* ((value (erc-with-server-buffer
                 (cdr (assoc "draft/multiline" zr-erc-multiline--offered))))
         (limits (mapcar (lambda (entry) (split-string entry "="))
                         (split-string (or value "") "," t)))
         (bytes (string-bytes
                 (encode-coding-string
                  (string-join (split-string text erc--input-line-delim-regexp) "\n")
                  (zr-erc-multiline--coding target))))
         (max-bytes (string-to-number (or (cadr (assoc "max-bytes" limits)) "0")))
         (max-lines (string-to-number (or (cadr (assoc "max-lines" limits)) "0"))))
    (when (<= max-bytes 0)
      (user-error "Server has not advertised a valid multiline max-bytes limit"))
    (when (> bytes max-bytes)
      (user-error "Multiline message has %d bytes; server allows %d" bytes max-bytes))
    ;; Ergo counts wire fragments, including concat fragments and blank lines.
    (when (and (> max-lines 0) (> (length fragments) max-lines))
      (user-error "Multiline message has %d fragments; server allows %d"
                  (length fragments) max-lines))))

(defun zr-erc-multiline--split-lines (state)
  "Review STATE before clearing the prompt, preserving multiline text."
  (if (and (zr-erc-multiline--active-p) (not (erc--input-split-cmdp state)))
      (let* ((text (erc--input-split-string state))
             (target (erc-default-target))
             (fragments (zr-erc-multiline--fragments text target)))
        (zr-erc-multiline--validate text target fragments))
    (erc--split-lines state)))

(defun zr-erc-multiline--discard-trailing (state)
  "Keep STATE's trailing empty lines when multiline is available."
  (unless (and (zr-erc-multiline--active-p) (not (erc--input-split-cmdp state)))
    (erc--discard-trailing-multiline-nulls state)))

(defun zr-erc-multiline--check-blanks (text lines)
  "Apply ERC's blank-line validation to TEXT and LINES when appropriate."
  (unless (and (zr-erc-multiline--active-p)
               (not (zr-erc-multiline--command-p text)))
    (erc--check-prompt-input-for-multiline-blanks text lines)))

(defun zr-erc-multiline--check-command (text lines)
  "Validate TEXT and LINES as a command only when its first line is a command."
  (unless (and (zr-erc-multiline--active-p)
               (not (zr-erc-multiline--command-p text)))
    (erc--check-prompt-input-for-multiline-command text lines)))

(defun zr-erc-multiline--hard-newlines (text)
  "Copy TEXT, marking its newlines so ERC filling preserves them."
  (let ((text (copy-sequence text)) (pos 0))
    (while (setq pos (string-search "\n" text pos))
      (put-text-property pos (1+ pos) 'hard t text)
      (cl-incf pos))
    text))

(defun zr-erc-multiline--send (state)
  "Send ordinary chat in STATE as one batch when multiple fragments are needed."
  (when (and (erc-input-sendp state) (zr-erc-multiline--active-p)
             (not (zr-erc-multiline--command-p (erc-input-string state))))
    (let* ((text (erc-input-string state))
           (target (erc-default-target))
           (fragments (zr-erc-multiline--fragments text target)))
      (when (cdr fragments)
        (zr-erc-multiline--validate text target fragments)
        (unless (erc-server-process-alive) (user-error "IRC connection is closed"))
        (let* ((id (format "zr%d" (cl-incf zr-erc-multiline--serial)))
               (reply (and zr-erc-reply--outgoing
                           (equal (erc-downcase target)
                                  (erc-downcase (car zr-erc-reply--outgoing)))
                           (concat "@" (zr-erc-message-tag-name "+reply") "="
                                   (zr-erc-tag-escape (cdr zr-erc-reply--outgoing)) " "))))
          ;; One queue entry keeps forced PONG/CAP traffic out of an open batch.
          (erc-server-send
           (string-join
            (append (list (concat reply "BATCH +" id " draft/multiline " target))
                    (mapcar (lambda (part)
                              (concat "@batch=" id (and (cdr part) ";draft/multiline-concat")
                                      " PRIVMSG " target " :" (car part)))
                            fragments)
                    (list (concat "BATCH -" id)))
            "\r\n")
           nil target)
          (setf (erc-input-sendp state) nil)
          (when (and (erc-input-insertp state)
                     (not (erc-with-server-buffer
                            (member "echo-message" zr-erc-multiline--caps))))
            (let ((use-hard-newlines t))
              (erc-display-msg
               (zr-erc-multiline--hard-newlines
                (string-join (split-string text erc--input-line-delim-regexp) "\n"))))))))))

(defun zr-erc-multiline--deliver (process parsed)
  "Deliver PARSED through ERC's hooks on PROCESS, preserving hard newlines."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let* ((zr-erc-multiline--delivering t) (use-hard-newlines t)
             (insert-function (or erc--insert-line-function #'insert))
             ;; ERC normally treats a trailing body newline as its terminator.
             (erc--insert-line-function
              (lambda (string)
                (funcall insert-function
                         (if (and (string-suffix-p "\n" string)
                                  (get-text-property (1- (length string)) 'hard string))
                             (concat string "\n") string)))))
        (erc-call-hooks process parsed)))))

(defun zr-erc-multiline--flush (buffer id &optional combined)
  "Flush BUFFER's batch ID, reconstructing it when COMBINED is non-nil."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((batch (and zr-erc-multiline--batches
                             (gethash id zr-erc-multiline--batches))))
        (remhash id zr-erc-multiline--batches)
        (cancel-timer (zr-erc-multiline--batch-timer batch))
        (let ((messages (reverse (zr-erc-multiline--batch-originals batch)))
              (process (zr-erc-multiline--batch-process batch)))
          (if (not combined)
              (dolist (message messages) (zr-erc-multiline--deliver process message))
            (when-let* ((first (car messages)))
              (let* ((start (zr-erc-multiline--batch-start batch))
                     (body (zr-erc-multiline--hard-newlines
                            (apply #'concat (reverse (zr-erc-multiline--batch-parts batch)))))
                     (target (car (erc-response.command-args first)))
                     (raw (erc-response.unparsed start))
                     (prefix (and (string-prefix-p "@" raw)
                                  (substring raw 0 (1+ (string-search " " raw))))))
                (zr-erc-multiline--deliver
                 process
                 (make-zr-erc-response
                  :sender (erc-response.sender first) :command (erc-response.command first)
                  :command-args (list target body) :contents body
                  :tags (erc-response.tags start)
                  :unparsed (concat prefix ":" (erc-response.sender first) " "
                                    (erc-response.command first) " " target " :" body)
                  :ids (delete-dups (mapcan #'zr-erc-message-ids (cons start messages)))))))))))))

(defun zr-erc-multiline--flush-all (&rest _)
  "Display original fragments for every unfinished batch on this server."
  (when zr-erc-multiline--batches
    (dolist (id (hash-table-keys zr-erc-multiline--batches))
      (zr-erc-multiline--flush (current-buffer) id))))

(defun zr-erc-multiline--batch (_process parsed)
  "Collect multiline BATCH boundaries from PARSED."
  (let* ((args (erc-response.command-args parsed))
         (marker (car args))
         (id (and marker (> (length marker) 1) (substring marker 1))))
    (cond
     ((and (string-prefix-p "+" (or marker ""))
           id (equal (nth 1 args) "draft/multiline") (nth 2 args))
      (unless zr-erc-multiline--batches
        (setq zr-erc-multiline--batches (make-hash-table :test #'equal)))
      (zr-erc-multiline--flush (current-buffer) id)
      (when (< (hash-table-count zr-erc-multiline--batches) zr-erc-multiline-max-batches)
        (puthash id (make-zr-erc-multiline--batch
                    :start parsed :process erc-server-process :bytes 0
                    :timer (run-at-time zr-erc-multiline-timeout nil
                                        #'zr-erc-multiline--flush (current-buffer) id))
                 zr-erc-multiline--batches))
      t)
     ((and (string-prefix-p "-" (or marker ""))
           zr-erc-multiline--batches (gethash id zr-erc-multiline--batches))
      (zr-erc-multiline--flush (current-buffer) id t)
      t))))

(defun zr-erc-multiline--receive (_process parsed)
  "Collect PARSED's fragments without intercepting reconstructed messages."
  (unless zr-erc-multiline--delivering
    (when-let* ((tags (zr-erc-message-tags parsed))
                (id (cdr (assoc "batch" tags)))
                (batch (and zr-erc-multiline--batches
                            (gethash id zr-erc-multiline--batches))))
      (let* ((first (car (zr-erc-multiline--batch-originals batch)))
             (text (erc-response.contents parsed))
             (concatp (assoc "draft/multiline-concat" tags)))
        (if (or (not (equal (car (erc-response.command-args parsed))
                            (nth 2 (erc-response.command-args
                                    (zr-erc-multiline--batch-start batch)))))
                (and first
                     (or (not (equal (erc-response.sender first) (erc-response.sender parsed)))
                         (not (equal (erc-response.command first) (erc-response.command parsed)))))
                (and concatp (or (null first) (string-empty-p text))))
            (progn (zr-erc-multiline--flush (current-buffer) id) nil)
          (push parsed (zr-erc-multiline--batch-originals batch))
          (push (concat (and first (not concatp) "\n") text)
                (zr-erc-multiline--batch-parts batch))
          (cl-incf (zr-erc-multiline--batch-bytes batch)
                   (+ (string-bytes text) (if (and first (not concatp)) 1 0)))
          (when (or (> (zr-erc-multiline--batch-bytes batch) zr-erc-multiline-max-bytes)
                    (> (length (zr-erc-multiline--batch-originals batch))
                       zr-erc-multiline-max-fragments))
            (zr-erc-multiline--flush (current-buffer) id))
          t)))))

(defun zr-erc-multiline--reset (&rest _)
  "Reset capability and batch state after disconnect."
  (zr-erc-multiline--flush-all)
  (setq zr-erc-multiline--caps nil zr-erc-multiline--offered nil
        zr-erc-multiline--pending nil zr-erc-multiline--discovering nil))

(defun zr-erc-multiline--restore (&rest _)
  "Register enabled buffers after initial login or connection reconstruction."
  (let ((server (current-buffer)))
    (dolist (buffer (erc-buffer-list
                    (lambda ()
                      (and erc-zr-multiline-mode (eq (erc-server-buffer) server)))))
      (with-current-buffer buffer (zr-erc-multiline--register)))))

(defun zr-erc-multiline--register ()
  "Register the current buffer with its initialized server connection."
  (when (and erc-zr-multiline-mode (erc-server-buffer-live-p))
    (let ((buffer (current-buffer)))
      (erc-with-server-buffer
        (cl-pushnew buffer zr-erc-multiline--buffers)
        (unless zr-erc-multiline--installed
          (setq zr-erc-multiline--installed t)
          (dolist (command '("CAP" "BATCH"))
            (unless (erc-get-hook command)
              (puthash command (intern (concat "erc-server-" command "-functions"))
                       erc-server-responses)))
          (add-hook (erc-get-hook "CAP") #'zr-erc-multiline--cap -95 t)
          (add-hook (erc-get-hook "BATCH") #'zr-erc-multiline--batch -95 t)
          (add-hook 'erc-server-PRIVMSG-functions #'zr-erc-multiline--receive -95 t)
          (add-hook 'erc-server-NOTICE-functions #'zr-erc-multiline--receive -95 t)
          (add-hook 'erc-after-connect #'zr-erc-multiline--negotiate 0 t)
          (add-hook 'erc-disconnected-hook #'zr-erc-multiline--reset 0 t)
          (add-hook 'kill-buffer-hook #'zr-erc-multiline--flush-all 0 t))
        (when (and erc-server-connected (not zr-erc-multiline--offered))
          (zr-erc-multiline--negotiate))
        (zr-erc-multiline--request-offered)))))

(defun zr-erc-multiline--unregister ()
  "Release multiline when the last enabled buffer leaves this connection."
  (let ((buffer (current-buffer)))
    (when (erc-server-buffer-live-p)
      (erc-with-server-buffer
        (setq zr-erc-multiline--buffers (delq buffer zr-erc-multiline--buffers))
        (when (erc-server-process-alive) (zr-erc-multiline--request-offered))))
    (unless (erc-buffer-list (lambda () (and erc-zr-multiline-mode
                                            (not (eq (current-buffer) buffer)))))
      (remove-hook 'erc-after-connect #'zr-erc-multiline--restore))))

(defun zr-erc-multiline--enable ()
  "Install local input hooks and register after ERC initializes the session."
  (unless zr-erc-multiline--saved-hooks
    (add-hook 'zr-erc-context-action-functions #'zr-erc-multiline--compose-at-point 90 t)
    (add-hook 'erc-after-connect #'zr-erc-multiline--restore -90)
    (dolist (entry '((erc--input-review-functions
                     (erc--split-lines . zr-erc-multiline--split-lines)
                     (erc--discard-trailing-multiline-nulls . zr-erc-multiline--discard-trailing))
                    (erc--check-prompt-input-functions
                     (erc--check-prompt-input-for-multiline-blanks . zr-erc-multiline--check-blanks)
                     (erc--check-prompt-input-for-multiline-command . zr-erc-multiline--check-command))))
      (let ((hook (car entry)))
        (push (list hook (local-variable-p hook) (symbol-value hook)
                    (mapcar (lambda (pair) (cons (cdr pair) (car pair))) (cdr entry)))
              zr-erc-multiline--saved-hooks)
        (set (make-local-variable hook)
             (mapcar (lambda (function) (or (cdr (assq function (cdr entry))) function))
                     (symbol-value hook)))))
    (add-hook 'erc--input-review-functions #'zr-erc-multiline--prepare -90 t)
    (add-hook 'erc-pre-send-functions #'zr-erc-multiline--send 90 t)
    (add-hook 'erc-insert-post-hook #'zr-erc--align-wrap-lines 90 t)
    (add-hook 'erc-send-post-hook #'zr-erc--align-wrap-lines 90 t)
    (add-hook 'kill-buffer-hook #'zr-erc-multiline--unregister 90 t))
  ;; Local modules are enabled before erc-open assigns erc-server-process.
  (if erc--updating-modules-p
      (add-hook 'erc--setup-buffer-hook #'zr-erc-multiline--register 90 t)
    (zr-erc-multiline--register)))

(defun zr-erc-multiline--disable ()
  "Restore local input hooks and release the buffer's capability interest."
  (remove-hook 'zr-erc-context-action-functions #'zr-erc-multiline--compose-at-point t)
  (remove-hook 'erc--setup-buffer-hook #'zr-erc-multiline--register t)
  (remove-hook 'erc--input-review-functions #'zr-erc-multiline--prepare t)
  (remove-hook 'erc-pre-send-functions #'zr-erc-multiline--send t)
  (remove-hook 'erc-insert-post-hook #'zr-erc--align-wrap-lines t)
  (remove-hook 'erc-send-post-hook #'zr-erc--align-wrap-lines t)
  (remove-hook 'kill-buffer-hook #'zr-erc-multiline--unregister t)
  (pcase-dolist (`(,hook ,localp ,value ,replacements) zr-erc-multiline--saved-hooks)
    (let ((restored (mapcar (lambda (function)
                             (or (cdr (assq function replacements)) function))
                           (symbol-value hook))))
      (if (and (not localp) (equal restored value))
          (kill-local-variable hook)
        (set hook restored))))
  (setq zr-erc-multiline--saved-hooks nil)
  (zr-erc-multiline--unregister))

;;;###autoload (autoload 'erc-zr-multiline-mode "zr-erc-multiline" nil t)
(define-erc-module zr-multiline nil
  "Send IRCv3 multiline in this buffer and reconstruct it on this connection.
Use C-q C-j to insert newlines, then RET to submit.  Enabling on an existing
connection negotiates capabilities without reconnecting.  Unsupported servers
use ordinary ERC input.  Slash commands retain their normal interpretation."
  ((zr-erc-multiline--enable))
  ((zr-erc-multiline--disable))
  t)

(provide 'zr-erc-multiline)
;;; zr-erc-multiline.el ends here
