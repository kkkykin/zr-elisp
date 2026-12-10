;;; zr-erc-completion.el --- Complete relayed names from ERC history -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;;; Commentary:
;; Enable `erc-zr-completion-mode'.  At @name, TAB completes names extracted
;; from retained messages, including relaymsg senders absent from NAMES.
;; All options are buffer-local-capable; ordinary ERC completion is unchanged.
;;; Code:
(require 'zr-erc-common)

(defgroup zr-erc-completion nil "Complete relayed names." :group 'erc)
(defcustom zr-erc-completion-rules nil
  "Ordered extraction rules; collect candidates from all matching rules.
Candidates keep rule, source and capture-group order, with duplicates removed.
When a rule yields valid candidates, :break non-nil stops further rules
for that message, even if its candidates duplicate earlier ones.
The default :break nil continues matching; rules yielding no valid
candidates never stop matching.
Each rule supports :selector (a `zr-erc-selector-match-p' selector),
:source (sender, body, rendered, or (:tag TAG), default rendered), :regexp,
and :groups (capture numbers, default \=(0)).  :source also accepts an ordered
list such as (sender body (:tag \"+display-name\")).  Each source is matched
independently; :break applies after all sources in the current rule.
Without :regexp, the entire source is group 0.
For example a tag-only rule is (:source (:tag \"+display-name\")).  Multiple
groups let one relaymsg sender contribute both a display name and a numeric
ID.  Optional :insert and :label strings expand regexp backreferences with
case preserved.  :groups still selects the names used for matching; :insert
is the text inserted after a candidate is confirmed (default the candidate
itself), and :label is nickname metadata for opt-in display rules.
Matching uses the captured names, with case ignored.
Nil rules disable relay completion."
  :type 'sexp :group 'zr-erc-completion)
(defcustom zr-erc-completion-input-regexp
  "\\(?:\\`\\|[[:space:]]\\)@\\([^[:space:]@]*\\)\\'"
  "Regexp matching the input before point when this module should complete.
Only `zr-erc-completion-input-group' is replaced, so @ stays in the input."
  :type 'regexp :group 'zr-erc-completion)
(defcustom zr-erc-completion-input-group 1
  "Capture group identifying the portion of input to complete."
  :type 'integer :group 'zr-erc-completion)
(defcustom zr-erc-completion-history-limit 100000
  "Maximum number of history characters to examine per completion."
  :type 'integer :group 'zr-erc-completion)

(defun zr-erc-completion--extract-source (rule value)
  "Extract RULE's candidate names and templates from one source VALUE."
  (let ((regexp (plist-get rule :regexp)))
    (when (if regexp (string-match regexp value)
            (set-match-data (list 0 (length value))) t)
      (let ((insert (when-let* ((template (plist-get rule :insert)))
                      (match-substitute-replacement template t nil value)))
            (label (when-let* ((template (plist-get rule :label)))
                     (match-substitute-replacement template t nil value))))
        (when (or (null insert)
                  (and (not (string-blank-p insert))
                       (not (string-match-p "[[:cntrl:]]" insert))))
          (setq label (and label (not (string-blank-p label))
                           (not (string-match-p "[[:cntrl:]]" label)) label))
          (delq nil
                (mapcar (lambda (group)
                          (when-let* ((name (match-string-no-properties group value))
                                      ((not (string-blank-p name)))
                                      ((not (string-match-p "[[:cntrl:]]" name))))
                            (if (or insert label)
                                (propertize name 'zr-erc-completion-insert insert
                                            'zr-erc-completion-label label)
                              name)))
                        (or (plist-get rule :groups) '(0)))))))))

(defun zr-erc-completion--extract (context)
  "Collect unique candidate names from CONTEXT, respecting each rule's :break."
  (save-match-data
    (let ((case-fold-search nil))
      (delete-dups
       (cl-loop
        for rule in zr-erc-completion-rules
        for names =
        (when (zr-erc-selector-match-p (plist-get rule :selector) context)
          (cl-loop for source in (zr-erc-rule-sources rule)
                   for value = (zr-erc-source-value source context)
                   when value nconc (zr-erc-completion--extract-source rule value)))
        nconc names into candidates
        when (and names (plist-get rule :break)) return candidates
        finally return candidates)))))

(defun zr-erc-completion--remember ()
  "Retain metadata needed for tag/sender-based completion before ERC drops it."
  (when (and (erc-response-p erc-message-parsed)
             (member (erc-response.command erc-message-parsed) '("PRIVMSG" "NOTICE")))
    (put-text-property
     (point-min) (1+ (point-min)) 'zr-erc-completion-context
     (zr-erc-context erc-message-parsed
                     (buffer-substring-no-properties (point-min) (point-max))))))

(defun zr-erc-completion--candidates ()
  "Collect candidates from this conversation's retained history, newest first."
  (when zr-erc-completion-rules
    (save-excursion
      (save-restriction
        (widen)
        (let* ((end (if (markerp erc-insert-marker) (marker-position erc-insert-marker)
                      (point-min)))
               (begin (max (point-min) (- end zr-erc-completion-history-limit)))
               candidates)
          (goto-char end)
          (while (> (point) begin)
            (forward-line -1)
            (let ((context (or (get-text-property (point) 'zr-erc-completion-context)
                               (zr-erc-context
                                nil (buffer-substring-no-properties
                                     (point) (min end (line-end-position)))))))
              (setq candidates (nconc candidates (zr-erc-completion--extract context)))))
          (delete-dups candidates))))))

(defun zr-erc-completion--finish (candidates begin name status)
  "Insert the confirmed NAME from CANDIDATES at BEGIN when STATUS is finished."
  (when (eq status 'finished)
    (when-let* ((candidate (or (assoc-string name candidates)
                              (assoc-string name candidates t))))
      (let ((text (get-text-property 0 'zr-erc-completion-insert candidate))
            (label (get-text-property 0 'zr-erc-completion-label candidate)))
        (when (and (or text label)
                   (equal (buffer-substring-no-properties begin (point)) name))
          (setq text (substring-no-properties (or text candidate)))
          (delete-region begin (point))
          (insert (if label
                      (propertize text 'zr-erc-mention (list :text text :label label)
                                  'rear-nonsticky '(zr-erc-mention))
                    text)))))))

(defun zr-erc-completion-at-point ()
  "Complete a configured trigger from history, or defer to ordinary ERC completion."
  (when-let* ((source (zr-erc-input-conversation))
              ((buffer-local-value 'zr-erc-completion-rules source))
              (input-start (if (eq source (current-buffer))
                               (and (markerp erc-input-marker)
                                    (marker-position erc-input-marker))
                             (point-min)))
              ((>= (point) input-start)))
    (let ((input (buffer-substring-no-properties input-start (point)))
          (regexp (buffer-local-value 'zr-erc-completion-input-regexp source))
          (group (buffer-local-value 'zr-erc-completion-input-group source))
          (case-fold-search nil))
      (when (string-match regexp input)
        (when-let* ((start (match-beginning group)) (end (match-end group)))
          (let ((begin (copy-marker (+ input-start start)))
                (candidates (with-current-buffer source
                              (zr-erc-completion--candidates))))
            (list (marker-position begin) (+ input-start end)
                  (completion-table-case-fold candidates) :exclusive t
                  :exit-function
                  (apply-partially #'zr-erc-completion--finish candidates begin))))))))

;;;###autoload (autoload 'erc-zr-completion-mode "zr-erc-completion" nil t)
(define-erc-module zr-completion nil
  "Complete relayed names and IDs after a configurable trigger."
  ((add-hook 'erc-complete-functions #'zr-erc-completion-at-point -90)
   (add-hook 'erc-insert-post-hook #'zr-erc-completion--remember 80))
  ((remove-hook 'erc-complete-functions #'zr-erc-completion-at-point)
   (remove-hook 'erc-insert-post-hook #'zr-erc-completion--remember)))

(provide 'zr-erc-completion)
;;; zr-erc-completion.el ends here
