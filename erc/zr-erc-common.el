;;; zr-erc-common.el --- Metadata and context actions for ERC -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;;; Commentary:
;; Shared metadata, context actions and rule helpers.  Selectors match
;; regular expressions against :sender, :body, :rendered, :target, :server,
;; :network, or :tags ((TAG . REGEXP) ...).  A nil tag regexp means presence.
;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'erc)
(require 'erc-common)

(defvar erc-message-parsed nil)

(declare-function erc-button-press-button "erc-button" (&rest ignore))
(declare-function speedbar-select-attached-frame "speedbar" ())

(defun zr-erc-call-in-button-source (origin function &rest arguments)
  "Call FUNCTION with ARGUMENTS in a preview button's ORIGIN.
ORIGIN describes :buffer, :marker, :process, :target and :command.
Command buttons require their original connection and conversation;
other buttons can still work in a disconnected source buffer."
  (let ((buffer (plist-get origin :buffer)))
    (unless (buffer-live-p buffer)
      (user-error "The original ERC button buffer is no longer available"))
    (with-current-buffer buffer
      (when (and (plist-get origin :command)
                 (not (and (erc-server-process-alive)
                           (eq erc-server-process (plist-get origin :process))
                           (equal (erc-default-target) (plist-get origin :target)))))
        (user-error "The original ERC button connection or conversation changed"))
      (save-excursion
        (save-restriction
          (widen)
          (when-let* ((marker (plist-get origin :marker))
                      ((eq (marker-buffer marker) buffer)))
            (goto-char marker))
          (apply function arguments))))))

(defun zr-erc-button-press ()
  "Activate the ERC button at point, respecting its saved source context."
  (interactive)
  (if-let* ((origin (get-text-property (point) 'zr-erc-button-source)))
      (let ((callback (get-text-property (point) 'erc-callback))
            (data (get-text-property (point) 'erc-data)))
        (when (and (derived-mode-p 'speedbar-mode) (bound-and-true-p speedbar-frame))
          (speedbar-select-attached-frame))
        (apply #'zr-erc-call-in-button-source origin callback data))
    (erc-button-press-button)))

(defun zr-erc-map-text-range (source begin end target)
  "Map SOURCE's BEGIN..END to TARGET when their complete texts correspond.
Allow filling to change whitespace runs, including trailing whitespace.
Reject ambiguous boundaries within whitespace and never search for a
matching fragment independently of the whole text."
  (save-match-data
    (cond
     ((equal source target) (cons begin end))
     ((not (cl-some (lambda (position)
                     (and (< 0 position (length source))
                          (string-match-p "\\`[ \t\n]+\\'"
                                          (substring source (1- position) (1+ position)))))
                   (list begin end)))
      (let* ((quote-text
              (lambda (text)
                (let ((position 0) parts)
                  (while (string-match "[ \t\n]+" text position)
                    (push (regexp-quote (substring text position (match-beginning 0))) parts)
                    (push "[ \t\n]+" parts)
                    (setq position (match-end 0)))
                  (apply #'concat (nreverse
                                   (cons (regexp-quote (substring text position)) parts))))))
             (tail (progn (string-match "[ \t\n]*\\'" source) (match-beginning 0)))
             (case-fold-search nil)
             (regexp (concat "\\`" (funcall quote-text (substring source 0 begin))
                             "\\(" (funcall quote-text (substring source begin end)) "\\)"
                             (funcall quote-text (substring source end (max end tail)))
                             (if (<= end tail) "[ \t\n]*" "") "\\'")))
        (when (string-match regexp target)
          (cons (match-beginning 1) (match-end 1))))))))

(defcustom zr-erc-context-action-functions nil
  "Context-sensitive ERC actions to try at point.
Each function is called without arguments in the current buffer and
must return nil outside the modes and locations it handles.
Return non-nil after handling the location to skip subsequent functions.
`current-prefix-arg' remains available.  Enabled modules register their
own handlers: multiline handles input drafts, reply handles message history,
and views route replies from their aggregate message history.
Handlers added at the default depth run before the module handlers.
This option supports buffer-local values."
  :type 'hook :group 'erc)

;;;###autoload
(defun zr-erc-context-action ()
  "Run an enabled ERC context action at point.
Try `zr-erc-context-action-functions', stopping on non-nil.  Signal a user
error if no handler recognizes this location.  The default binding in
`erc-mode-map' is M-RET; users may bind this command to another key."
  (interactive)
  (or (run-hook-with-args-until-success 'zr-erc-context-action-functions)
      (user-error "No enabled ERC action handles this location")))

(keymap-set erc-mode-map "M-RET" #'zr-erc-context-action)

(defvar-local zr-erc-input-source nil
  "ERC conversation associated with an auxiliary input buffer.
Nil in ordinary ERC buffers.  Auxiliary buffers edit their own text while
using the conversation's connection, settings and message history.")

(defun zr-erc-input-conversation ()
  "Return this input buffer's live ERC conversation, or nil."
  (let ((buffer (if (derived-mode-p 'erc-mode) (current-buffer)
                  zr-erc-input-source)))
    (when (and (buffer-live-p buffer)
               (with-current-buffer buffer (derived-mode-p 'erc-mode)))
      buffer)))

(defcustom zr-erc-message-tag-send-remap nil
  "Alist mapping canonical message tag names to names used on the wire.
Used for reply tags generated by `zr-erc-reply' and `zr-erc-multiline'.
For example, ((\"+reply\" . \"+draft/reply\")) sends draft reply tags.
Nil uses the canonical names.  Include the leading + for client tags.
Reception is configured separately by
`zr-erc-message-tag-receive-remap'.
This does not rewrite arbitrary ERC traffic."
  :type '(alist :key-type string :value-type string)
  :group 'erc)

(defcustom zr-erc-message-tag-receive-remap
  '(("+draft/reply" . "+reply")
    ("+draft/display-name" . "+display-name")
    ("draft/relaymsg" . "relaymsg"))
  "Alist mapping received tag names to canonical names for zr-erc modules.
Remapping happens after tag decoding, before rule contexts are constructed.
Mappings are applied once, without chaining.  A canonical tag present
in the message takes precedence over an alias.  When several aliases
map to the same name, the first entry in this alist wins.
Nil disables remapping; canonical tags are still recognized."
  :type '(alist :key-type string :value-type string)
  :group 'erc)

(defun zr-erc-message-remap-received-tags (tags)
  "Normalize received TAGS using `zr-erc-message-tag-receive-remap'."
  (let ((result (cl-remove-if
                 (lambda (tag)
                   (assoc (car tag) zr-erc-message-tag-receive-remap))
                 tags)))
    (dolist (mapping zr-erc-message-tag-receive-remap result)
      (when-let* ((tag (assoc (car mapping) tags)))
        (unless (assoc (cdr mapping) result)
          (push (cons (cdr mapping)
                      (cdr (or (assoc (cdr mapping) tags) tag)))
                result))))))

(defun zr-erc-message-tag-name (name)
  "Return the configured wire name for canonical tag NAME.
Reject invalid tag names before constructing a protocol message."
  (let ((mapped (or (cdr (assoc name zr-erc-message-tag-send-remap)) name)))
    (unless (and (stringp mapped)
                 (string-match-p
                  "\\`+?\\(?:[A-Za-z0-9.-]+/\\)?[A-Za-z0-9-]+\\'" mapped))
      (user-error "Invalid IRC message tag name: %S" mapped))
    mapped))

(cl-defstruct (zr-erc-response (:include erc-response))
  "A reconstructed message retaining all original fragment IDs."
  ids)

(defun zr-erc-tag-unescape (value)
  "Decode an IRCv3 tag VALUE."
  (replace-regexp-in-string
   "\\\\\\(.\\|$\\)"
   (lambda (s)
     (pcase s
       ("\\:" ";") ("\\s" " ") ("\\r" "\r") ("\\n" "\n")
       (_ (substring s 1))))
   value t t))

(defun zr-erc-tag-escape (value)
  "Encode VALUE for an IRCv3 tag."
  (replace-regexp-in-string
   "[; \\\\\r\n]"
   (lambda (s)
     (pcase s
       (";" "\\:") (" " "\\s") ("\r" "\\r") ("\n" "\\n")
       (_ "\\\\")))
   value t t))

(defun zr-erc-parse-tags (string)
  "Parse raw tag STRING into an alist, keeping the last duplicate."
  (let (tags)
    (dolist (item (split-string string ";" t) tags)
      (let* ((sep (string-search "=" item))
             (key (if sep (substring item 0 sep) item))
             (value (and sep (zr-erc-tag-unescape (substring item (1+ sep))))))
        (setf (alist-get key tags nil nil #'equal)
              (unless (equal value "") value))))))

(defun zr-erc-message-tags (parsed)
  "Extract tags from PARSED independently of `erc-tags-format'."
  (when-let* ((raw (and parsed (erc-response.unparsed parsed)))
              ((string-prefix-p "@" raw)))
    (zr-erc-message-remap-received-tags
     (zr-erc-parse-tags (substring raw 1 (string-search " " raw))))))

(defun zr-erc-message-ids (parsed)
  "Return all server message IDs associated with PARSED."
  (if (zr-erc-response-p parsed)
      (zr-erc-response-ids parsed)
    (when-let* ((id (cdr (assoc "msgid" (zr-erc-message-tags parsed)))))
      (list id))))

(defun zr-erc-context (&optional parsed rendered)
  "Return a rule context for PARSED and optionally RENDERED message text."
  (list :sender (and parsed (car (erc-parse-user (erc-response.sender parsed))))
        :body (and parsed (erc-response.contents parsed))
        :rendered rendered :tags (zr-erc-message-tags parsed)
        :target (or (erc-default-target)
                    (and parsed (car (erc-response.command-args parsed))))
        :server erc-session-server
        :network (let ((network (erc-network)))
                   (and network (format "%s" network)))))

(defun zr-erc-rule-sources (rule)
  "Return RULE's ordered sources, defaulting to rendered.
A source is a symbol or (:tag TAG); a list can contain multiple sources."
  (let ((source (or (plist-get rule :source) 'rendered)))
    (if (or (symbolp source) (eq (car source) :tag))
        (list source)
      source)))

(defun zr-erc-source-value (source context)
  "Return SOURCE's value in CONTEXT without combining different sources."
  (pcase source
    ((or 'sender 'body 'rendered 'input)
     (plist-get context (intern (concat ":" (symbol-name source)))))
    (`(:tag ,(and tag (pred stringp)))
     (cdr (assoc tag (plist-get context :tags))))
    (_ (error "Invalid ERC rule source: %S" source))))

(defun zr-erc-selector-match-p (selector context)
  "Return non-nil if every condition in SELECTOR matches CONTEXT.
String fields use Emacs regexps.  :tags is an alist of tag names and
regexps; nil requires only that the tag be present.  Nil SELECTOR matches
everything.  Matching does not disturb the caller's match data."
  (save-match-data
    (let ((case-fold-search nil) (match t))
      (while (and match selector)
        (let ((key (pop selector)) (pattern (pop selector)))
          (setq match
                (if (eq key :tags)
                    (cl-every
                     (lambda (entry)
                       (let ((tag (assoc (car entry) (plist-get context :tags))))
                         (and tag (or (null (cdr entry))
                                      (and (cdr tag)
                                           (string-match-p (cdr entry) (cdr tag)))))))
                     pattern)
                  (when-let* ((value (plist-get context key)))
                    (string-match-p pattern value))))))
      match)))

(defun zr-erc--align-wrap-lines ()
  "Align physical continuation lines in the narrowed `fill-wrap' message.
Keep ERC's text prefixes uniform so its native refiller still recognizes
the complete message.  Skip the speaker's first line and use the wrap
prefix for the remaining lines without changing their text or indentation."
  (remove-overlays (point-min) (point-max) 'zr-erc-wrap-lines t)
  (when-let* (((bound-and-true-p erc-fill-wrap-mode))
              (speaker (text-property-not-all (point-min) (point-max) 'erc--speaker nil))
              (prefix (get-text-property speaker 'wrap-prefix)))
    (save-excursion
      (goto-char speaker)
      (forward-line)
      (when (< (point) (1- (point-max)))
        (let ((overlay (make-overlay (point) (1- (point-max)) nil t nil)))
          (overlay-put overlay 'zr-erc-wrap-lines t)
          (overlay-put overlay 'evaporate t)
          (overlay-put overlay 'line-prefix prefix))))))

(provide 'zr-erc-common)
;;; zr-erc-common.el ends here
