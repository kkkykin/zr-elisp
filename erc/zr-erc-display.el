;;; zr-erc-display.el --- Local message display rules for ERC -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;;; Commentary:
;; Enable `erc-zr-display-mode' to rename speakers or replace captured text.
;; Overlays leave messages and identities intact.
;; Enabled `zr-notifications' and `zr-views' use the same display rules.
;; Use `erc-fill-wrap-mode' with `erc-fill-wrap-merge' nil for visual wrapping.
;;; Code:
(require 'zr-erc-common)
(require 'erc-fill)

(defgroup zr-erc-display nil "Local ERC message display." :group 'erc)
(defcustom zr-erc-display-rules nil
  "Ordered display rules for speaker names and message text.
Rules are evaluated in order.  When a rule yields a replacement,
evaluation stops if that rule specifies :break non-nil; otherwise
subsequent rules continue to be evaluated.  Each rule processes its sources
in order and their non-overlapping matches from left to right before :break
takes effect.
The first effective sender replacement sets the displayed nickname.
Text replacements follow rule, source and match order, skipping overlapping
ranges.  All rules match the original source, before display changes.
Each rule supports :selector (a `zr-erc-selector-match-p' selector),
:source (sender, body, rendered, input, or (:tag TAG), default rendered),
:break (default nil), and an optional :regexp.  :source also accepts an ordered
list such as (body input (:tag \"+name\")).  Each source is matched independently.
:replace-sender and :replace-text are optional strings or functions.
Strings use `replace-match' backreferences, with case preserved.  Functions
receive the original context plus :source, :value and a :groups vector
(group 0 is the full match), and return a literal string or nil.
Functions are called for each match.  Nil leaves that part unchanged; an
empty string hides it.  :replace-text replaces the entire regexp match using
its original source offsets.
Text changes require a verified correspondence with the displayed body or
message; they never locate a match by searching for the captured fragment.
Tag and sender sources support nickname replacement only.  Without :regexp,
the entire source is group 0.  Empty matches cannot replace text.
Nonempty sender replacements containing controls or only whitespace are
rejected.  Sender and text replacements work independently.
Use rendered rules for history whose original metadata ERC has already removed.
Tag sources use values after `zr-erc-message-tag-receive-remap'.
Input is processed only by rules explicitly including input in :source.
This source supports :replace-text.  Input callbacks also receive :label
when the entire match is a completed token carrying valid zr-erc-mention
metadata, a plist with :text (the original token) and :label (its nickname).
Input overlays refresh on edits only when input rules are configured;
point movement never changes the display.  Disabling the mode removes
overlays in both history and input, preserving the original text and labels.
When `zr-notifications' is enabled, these rules also format notification
nicknames and bodies in this conversation.  Enabled `zr-views' uses these
rules in both its ordinary buffer and Speedbar, retaining original selectors.
Nil disables display changes.  This option supports buffer-local values."
  :type 'sexp :group 'zr-erc-display)

(defvar zr-erc-notifications-format-functions nil)
(defvar zr-erc-reply-preview-functions nil)
(defvar zr-erc-views-format-functions nil)
(defvar zr-erc-display-refresh-hook nil
  "Hook run in an ERC conversation after refreshing its display rules.
Auxiliary views can update their displayed messages from this hook.")

(defun zr-erc-display--replacement (replacement context value)
  "Evaluate REPLACEMENT using CONTEXT and match data for VALUE."
  (save-match-data
    (let ((result (cond ((null replacement) nil)
                        ((stringp replacement)
                          (match-substitute-replacement replacement t nil value))
                        ((functionp replacement)
                         (funcall replacement (copy-tree context t)))
                        (t (error "Invalid display replacement: %S" replacement)))))
      (unless (or (null result) (stringp result))
        (error "Display replacement must return a string or nil: %S" result))
      (and result (substring-no-properties result)))))

(defun zr-erc-display--match (context)
  "Return replacement descriptors for matching rules in `zr-erc-display-rules'.
Evaluate rules in order.  When a rule yields a sender or text replacement,
stop evaluating further rules if the rule has :break non-nil; otherwise
continue matching.  Process all sources and their non-overlapping matches
of each rule before stopping.  The first effective sender replacement
sets :sender.
All effective text replacements are collected in rule and match order."
  (save-match-data
    (let ((case-fold-search nil)
          sender sender-info texts stopped)
      (cl-loop
       for rule in zr-erc-display-rules
       until stopped
       when (zr-erc-selector-match-p (plist-get rule :selector) context)
       do
       (let (effective)
         (dolist (source (zr-erc-rule-sources rule))
           (when-let* ((value (zr-erc-source-value source context)))
             (let ((regexp (plist-get rule :regexp))
                   (pos 0))
               (while (and (<= pos (length value))
                           (if regexp (string-match regexp value pos)
                             (set-match-data (list 0 (length value))) t))
                 (let* ((groups (vconcat
                                 (cl-loop for group below
                                          (max (/ (length (match-data)) 2)
                                               (if regexp (1+ (regexp-opt-depth regexp)) 1))
                                          collect (match-string-no-properties group value))))
                        (begin (match-beginning 0))
                        (end (match-end 0))
                        (mention (and (eq source 'input) (< begin end)
                                      (get-text-property begin 'zr-erc-mention value)))
                        (label (and mention
                                    (equal (plist-get mention :text)
                                           (substring-no-properties value begin end))
                                    (plist-get mention :label)))
                        (data (append (list :source source :value (substring-no-properties value)
                                            :groups groups :label label)
                                      context))
                        (name (unless (eq source 'input)
                                (zr-erc-display--replacement
                                 (plist-get rule :replace-sender) data value)))
                        (text (zr-erc-display--replacement
                               (plist-get rule :replace-text) data value)))
                   ;; Advance past empty matches; without a regexp, match only once.
                   (setq pos (if (and regexp (< begin end)) end (1+ end)))
                   (setq name (and name
                                   (or (string-empty-p name) (not (string-blank-p name)))
                                   (not (string-match-p "[[:cntrl:]]" name)) name))
                   (when (= begin end) (setq text nil))
                   (when name
                     (unless sender
                       (setq sender name
                             sender-info (list :source source :value value
                                               :begin begin :end end)))
                     (setq effective t))
                   (when text
                     (push (list :text text :source source :value value
                                 :begin begin :end end)
                           texts)
                     (setq effective t)))))))
         (when (and effective (plist-get rule :break))
           (setq stopped t))))
      (when (or sender texts)
        (let* ((all-texts (nreverse texts))
               (first-text (car all-texts))
               (base-info (or first-text sender-info)))
          (append (list :sender sender
                        :text (and first-text (plist-get first-text :text))
                        :source (plist-get base-info :source)
                        :value (plist-get base-info :value)
                        :begin (plist-get base-info :begin)
                        :end (plist-get base-info :end))
                  (when (cdr all-texts)
                    (list :texts all-texts))))))))

(defun zr-erc-display--clear ()
  "Remove this module's overlays in the accessible region."
  (remove-overlays (point-min) (point-max) 'zr-erc-display t))

(defun zr-erc-display--refill-wrap ()
  "Remeasure existing `erc-fill-wrap' prefixes after overlay changes.
Use the live message metadata during insertion, and retained metadata for
history.  Reuse ERC's display-width measurement without inserting line
breaks or revisiting consecutive-speaker detection."
  (when erc-fill-wrap-mode
    (save-excursion
      (with-silent-modifications
        (let ((pos (point-min))
              (erc-fill--wrap-continued-predicate #'ignore))
          (while (< pos (point-max))
            (let* ((prefix (get-text-property pos 'line-prefix))
                   (end (next-single-property-change pos 'line-prefix nil (point-max))))
              ;; ERC excludes the final newline from each message's prefixes.
              (when (and prefix (eq (char-after end) ?\n))
                (let ((erc--msg-props
                       (if (get-text-property pos 'erc--msg)
                           (map-into (text-properties-at pos) 'hash-table)
                         erc--msg-props)))
                  (save-restriction
                    (narrow-to-region pos (1+ end))
                    ;; Prefixes must be absent while ERC measures the text.
                    (remove-text-properties (point-min) (point-max)
                                            '(line-prefix nil wrap-prefix nil))
                    (erc-fill-wrap)
                    (zr-erc--align-wrap-lines))))
              (setq pos end))))))))

(defun zr-erc-display--overlay (start end text &optional sender)
  "Display TEXT over START to END, optionally identifying SENDER."
  (let ((overlay (make-overlay start end nil t nil)))
    (overlay-put overlay 'zr-erc-display t)
    (overlay-put overlay 'evaporate t)
    (overlay-put overlay 'display text)
    (when sender
      (overlay-put overlay 'help-echo (format "IRC nickname: %s" sender)))))

(defun zr-erc-display--content-end (text)
  "Return the end of TEXT before ERC's trailing newline, if present."
  (- (length text) (if (string-suffix-p "\n" text) 1 0)))

(defun zr-erc-display--body-range (result context)
  "Translate RESULT's source offsets to raw body offsets using CONTEXT.
Text matches can be translated only when the complete raw body is a suffix
of the original rendered message.  Other source types have no body range."
  (let ((body (plist-get context :body))
        (value (plist-get result :value))
        (begin (plist-get result :begin))
        (end (plist-get result :end)))
    (pcase (plist-get result :source)
      ('body (list value begin end))
      ('rendered
       (when body
         (let* ((content-end (zr-erc-display--content-end value))
                (offset (- content-end (length body))))
           (when (and (<= 0 offset begin end content-end)
                      (string= body (substring value offset content-end)))
             (list body (- begin offset) (- end offset)))))))))

(defun zr-erc-display--mapped-body (range transform)
  "Map (BODY BEGIN END) in RANGE through TRANSFORM without split controls."
  (pcase-let* ((`(,body ,begin ,end) range)
               (whole (funcall transform body))
               (prefix (funcall transform (substring body 0 begin)))
               (matched (funcall transform (substring body begin end)))
               (suffix (funcall transform (substring body end))))
    (when (and (not (string-empty-p matched))
               (string= whole (concat prefix matched suffix)))
      (list whole (length prefix) (+ (length prefix) (length matched))))))

(defun zr-erc-display--filled-regexp (text)
  "Quote TEXT, allowing ERC filling to change whitespace runs."
  (mapconcat (lambda (part)
               (if (string-match-p "\\`[ \t\n]+\\'" part)
                   "[ \t\n]+"
                 (regexp-quote part)))
             (let ((start 0) parts)
               (while (string-match "[ \t\n]+" text start)
                 (push (substring text start (match-beginning 0)) parts)
                 (push (match-string 0 text) parts)
                 (setq start (match-end 0)))
               (nreverse (cons (substring text start) parts)))
             ""))

(defun zr-erc-display--locate-filled (body begin end shown minimum)
  "Map BODY's BEGIN..END into SHOWN after MINIMUM, allowing filling.
Verify the complete body as a suffix.  Boundaries inside whitespace runs
are ambiguous after filling and are left unchanged."
  (save-match-data
    (unless (cl-some (lambda (pos)
                       (and (< 0 pos (length body))
                            (string-match-p "\\`[ \t\n]+\\'"
                                            (substring body (1- pos) (1+ pos)))))
                     (list begin end))
      (let* ((case-fold-search nil)
             (regexp (concat
                      (zr-erc-display--filled-regexp (substring body 0 begin))
                      "\\(" (zr-erc-display--filled-regexp (substring body begin end)) "\\)"
                      (zr-erc-display--filled-regexp (substring body end))
                      "\\'"))
             (content (substring shown 0 (zr-erc-display--content-end shown))))
        (when (string-match regexp content minimum)
          (cons (match-beginning 1) (match-end 1)))))))

(defun zr-erc-display--reference-text (text)
  "Apply the control-character conversion used in reply excerpts to TEXT."
  (replace-regexp-in-string "[[:cntrl:]]" " " text))

(defun zr-erc-display--body-display-text (start end)
  "Return message text in START..END without ERC's trailing timestamp.
Use the timestamp field, including its padding, rather than its appearance.
Keep the final newline so raw body offsets retain their usual meaning."
  (let* ((text (buffer-substring-no-properties start end))
         (content-end (+ start (zr-erc-display--content-end text))))
    (if (and (> content-end start)
             (eq (get-text-property (1- content-end) 'field) 'erc-timestamp))
        (concat (buffer-substring-no-properties
                 start (previous-single-property-change content-end 'field nil start))
                (buffer-substring-no-properties content-end end))
      text)))

(defun zr-erc-display--locate (result context start end sender-end reference)
  "Locate RESULT within START..END using its original offsets.
SENDER-END bounds body changes.  REFERENCE means the range is a reply body.
Require a whole-message correspondence, or a verified prefix for excerpts;
never search for a repeated match fragment."
  (let ((shown (if (and (not reference) (eq (plist-get result :source) 'body))
                   (zr-erc-display--body-display-text start end)
                 (buffer-substring-no-properties start end))))
    (if (and (not reference) (memq (plist-get result :source) '(rendered input)))
        (when (and (string= shown (plist-get result :value))
                   (<= sender-end (+ start (plist-get result :begin))))
          (cons (+ start (plist-get result :begin))
                (+ start (plist-get result :end))))
      (when-let* ((range (zr-erc-display--body-range result context)))
        (cl-loop
         for transform in (if reference '(zr-erc-display--reference-text)
                            '(identity erc-controls-strip))
         for mapped = (zr-erc-display--mapped-body range transform)
         when mapped thereis
         (pcase-let ((`(,body ,begin ,finish) mapped))
           (if reference
               (let ((visible (if (and (string-suffix-p "…" shown)
                                       (not (string= shown body)))
                                  (substring shown 0 -1) shown)))
                 (when (and (string-prefix-p visible body) (<= finish (length visible)))
                   (cons (+ start begin) (+ start finish))))
             (let* ((content-end (zr-erc-display--content-end shown))
                    (offset (- content-end (length body))))
               (if (and (<= (- sender-end start) offset)
                        (string= body (substring shown offset content-end)))
                   (cons (+ start offset begin) (+ start offset finish))
                 (when-let* ((filled (zr-erc-display--locate-filled
                                      body begin finish shown (- sender-end start))))
                   (cons (+ start (car filled)) (+ start (cdr filled)))))))))))))

(defun zr-erc-display--text-ranges (result context start end sender-end &optional reference)
  "Locate RESULT's non-overlapping text changes in START..END using CONTEXT.
SENDER-END bounds body changes; REFERENCE identifies a reply excerpt.
Return (START END TEXT) entries in rule, source and match order."
  (let (ranges)
    (dolist (item (or (plist-get result :texts)
                     (and (plist-get result :text) (list result))))
      (when-let* ((range (zr-erc-display--locate
                         item context start end sender-end reference)))
        (unless (cl-some (lambda (r) (and (< (car range) (cadr r))
                                        (< (car r) (cdr range))))
                         ranges)
          (push (list (car range) (cdr range) (plist-get item :text)) ranges))))
    (nreverse ranges)))

(defun zr-erc-display--apply (speaker-start speaker-end context start end)
  "Apply CONTEXT to the speaker and its START..END message."
  (when-let* ((result (zr-erc-display--match context)))
    (when-let* ((name (plist-get result :sender)))
      (zr-erc-display--overlay speaker-start speaker-end name (plist-get context :sender)))
    (dolist (range (zr-erc-display--text-ranges result context start end speaker-end))
      (apply #'zr-erc-display--overlay range))))

(defun zr-erc-display--replace-text (text result context &optional reference)
  "Apply RESULT to TEXT in CONTEXT, treating REFERENCE as an excerpt."
  (with-temp-buffer
    (insert text)
    ;; Apply from right to left to preserve original source offsets.
    (dolist (range (sort (zr-erc-display--text-ranges
                         result context (point-min) (point-max) (point-min) reference)
                        :key #'car :lessp #'>))
      (pcase-let ((`(,start ,end ,replacement) range))
        (let ((link (get-text-property start 'zr-erc-views-link)))
          (when (and link (not (text-property-not-all start end 'zr-erc-views-link link)))
            (setq replacement (propertize replacement 'zr-erc-views-link link))))
        (goto-char start)
        (delete-region start end)
        (insert replacement)))
    (buffer-string)))

(defun zr-erc-display--notification (nick text context)
  "Format notification NICK and TEXT using display rules for CONTEXT."
  (when-let* ((result (zr-erc-display--match context)))
    (list (or (plist-get result :sender) nick)
          (zr-erc-display--replace-text text result context))))

(defun zr-erc-display--views (nick text context)
  "Format view NICK and TEXT using the original message CONTEXT.
Project rendered-source body matches back onto the unfilled view body.
Use the same whole-body verification and overlap handling as chat display."
  (when-let* ((result (zr-erc-display--match context)))
    (let ((body (plist-get context :rendered-body))
          (offset (plist-get context :rendered-body-start))
          items)
      (save-match-data
        ;; ERC filling can remove a body's trailing whitespace entirely.
        ;; Restore that run only for correspondence with the unfilled view.
        (let ((mapped-body
               (and body (concat body
                                 (unless (string-match-p "[ \t\n]\\'" body)
                                   (substring text (string-match "[ \t\n]*\\'" text)))))))
          (dolist (item (or (plist-get result :texts)
                           (and (plist-get result :text) (list result))))
            (if (eq (plist-get item :source) 'rendered)
                (when (and body offset
                           (<= offset (plist-get item :begin) (plist-get item :end)
                               (+ offset (length body))))
                  (push (list :source 'body :value mapped-body :text (plist-get item :text)
                              :begin (- (plist-get item :begin) offset)
                              :end (- (plist-get item :end) offset))
                        items))
              (push item items)))))
      (list (or (plist-get result :sender) nick)
            ;; Add ERC's separator newline for the existing body mapper,
            ;; then remove only that separator, retaining explicit newlines.
            (substring (zr-erc-display--replace-text
                        (concat text "\n") (list :texts (nreverse items)) context)
                       0 -1)))))

(defun zr-erc-display--reply-preview (summary)
  "Format reply SUMMARY using the original message's display rules."
  (when-let* ((context (get-text-property 0 'zr-erc-reply-speaker-context summary))
              (result (zr-erc-display--match context)))
    (let* ((end (next-single-property-change
                 0 'zr-erc-reply-speaker-context summary (length summary)))
           (body (min (length summary) (+ end 2))))
      (concat (or (plist-get result :sender) (substring-no-properties summary 0 end))
              (substring-no-properties summary end body)
              (zr-erc-display--replace-text
               (substring-no-properties summary body) result context t)))))

(defun zr-erc-display--render ()
  "Render speakers and bodies within retained message boundaries."
  (save-excursion
    (with-silent-modifications
      (zr-erc-display--clear)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let* ((speaker (get-text-property pos 'erc--speaker))
                 (end (next-single-property-change pos 'erc--speaker nil (point-max))))
            (when speaker
              (goto-char pos)
              (let* ((stored (get-text-property pos 'zr-erc-display-context))
                     (summary (get-text-property pos 'zr-erc-reply-summary))
                     (property (cond (stored 'zr-erc-display-context)
                                     (summary 'zr-erc-reply-summary)))
                     (start (if property
                                (previous-single-property-change (1+ pos) property nil (point-min))
                              (line-beginning-position)))
                     (limit (if property
                                (next-single-property-change pos property nil (point-max))
                              (min (point-max) (1+ (line-end-position)))))
                     (data (or stored
                               (and summary (> (length summary) 0)
                                    (get-text-property 0 'zr-erc-reply-speaker-context summary))
                               (zr-erc-context
                                (get-text-property pos 'erc-parsed)
                                (buffer-substring-no-properties start limit)))))
                (setq data (plist-put (copy-sequence data) :sender speaker))
                (zr-erc-display--apply pos end data start limit)))
            (setq pos end))))
      (zr-erc-display--refill-wrap))))

(defun zr-erc-display--insert ()
  "Render the narrowed incoming message after ERC formatting."
  (when (and (erc-response-p erc-message-parsed)
             (member (erc-response.command erc-message-parsed) '("PRIVMSG" "NOTICE")))
    (with-silent-modifications
      (put-text-property
       (point-min) (point-max) 'zr-erc-display-context
       (zr-erc-context erc-message-parsed
                       (buffer-substring-no-properties (point-min) (point-max)))))
    (zr-erc-display--render)))

(defun zr-erc-display--input-rules-p ()
  "Return non-nil when display is enabled with explicit input rules."
  (and (bound-and-true-p erc-zr-display-mode)
       (cl-some (lambda (rule) (memq 'input (zr-erc-rule-sources rule)))
                zr-erc-display-rules)))

(defun zr-erc-display--render-input ()
  "Refresh input overlays using only explicit input rules."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (when-let* ((start (and (markerp erc-input-marker)
                               (marker-position erc-input-marker))))
          (narrow-to-region start (point-max))
          (zr-erc-display--clear)
          (when (zr-erc-display--input-rules-p)
            (zr-erc-display--apply
             start start
             (append (list :input (buffer-substring (point-min) (point-max)))
                     (zr-erc-context))
             start (point-max))))))))

(defun zr-erc-display--input-changed (_begin end _old-length)
  "Refresh opted-in input overlays after a change ending at END."
  (when (and (bound-and-true-p erc-zr-display-mode)
             (markerp erc-input-marker) (marker-position erc-input-marker)
             (>= end erc-input-marker))
    (zr-erc-display--render-input)))

;;;###autoload
(defun zr-erc-display-refresh ()
  "Refresh retained history and opted-in input after changing display rules."
  (interactive)
  (save-excursion
    (save-restriction
      (widen)
      (unless (bound-and-true-p erc-zr-display-mode)
        (zr-erc-display--clear))
      (save-restriction
        (when (and (markerp erc-insert-marker) (marker-position erc-insert-marker))
          (narrow-to-region (point-min) erc-insert-marker))
        (if (bound-and-true-p erc-zr-display-mode)
            (zr-erc-display--render)
          (zr-erc-display--refill-wrap)))
      (if (zr-erc-display--input-rules-p)
          (add-hook 'after-change-functions #'zr-erc-display--input-changed nil t)
        (remove-hook 'after-change-functions #'zr-erc-display--input-changed t))
      (zr-erc-display--render-input)))
  (run-hooks 'zr-erc-display-refresh-hook))

;;;###autoload (autoload 'erc-zr-display-mode "zr-erc-display" nil t)
(define-erc-module zr-display nil
  "Apply name and text replacements in this buffer using overlays.
Enabling refreshes retained history and explicitly configured input rules;
disabling restores the original display.
Also format this conversation's notifications, reply previews and zr-views.
No reconnect or channel rejoin is needed.  When `erc-fill-wrap-mode' is
active, also update its indentation to match the displayed text."
  ((add-hook 'zr-erc-notifications-format-functions #'zr-erc-display--notification nil t)
   (add-hook 'zr-erc-reply-preview-functions #'zr-erc-display--reply-preview nil t)
   (add-hook 'zr-erc-views-format-functions #'zr-erc-display--views nil t)
   (add-hook 'erc-insert-post-hook #'zr-erc-display--insert 85 t)
   (add-hook 'erc-send-post-hook #'zr-erc-display--refill-wrap 85 t)
   (zr-erc-display-refresh))
  ((remove-hook 'zr-erc-notifications-format-functions #'zr-erc-display--notification t)
   (remove-hook 'zr-erc-reply-preview-functions #'zr-erc-display--reply-preview t)
   (remove-hook 'zr-erc-views-format-functions #'zr-erc-display--views t)
   (remove-hook 'erc-insert-post-hook #'zr-erc-display--insert t)
   (remove-hook 'erc-send-post-hook #'zr-erc-display--refill-wrap t)
   (zr-erc-display-refresh))
  t)

(provide 'zr-erc-display)
;;; zr-erc-display.el ends here
