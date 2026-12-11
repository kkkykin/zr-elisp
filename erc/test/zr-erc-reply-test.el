;;; zr-erc-reply-test.el --- Tests for ERC replies -*- lexical-binding: t; -*-

;;; Commentary:
;; Unit tests run without a server.  Set ZR_ERC_REPLY_TEST_PORT to run the
;; live test against an isolated local Ergo with two real ERC clients:
;; ZR_ERC_REPLY_TEST_PORT=6667 make test TEST_FILE=erc/test/zr-erc-reply-test.el

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'erc-fill)
(require 'zr-erc-stitch)
(require 'zr-erc-completion)
(require 'zr-erc-link)
(eval-and-compile
  (load (expand-file-name "../zr-erc-reply.el"
                          (file-name-directory
                           (or load-file-name
                               (bound-and-true-p byte-compile-current-file)
                               buffer-file-name)))
        nil 'nomessage))

(ert-deftest zr-erc-reply-tag-codec ()
  (should (equal (zr-erc-tag-escape "a;b c\\d\r\n")
                 "a\\:b\\sc\\\\d\\r\\n"))
  (should (equal (zr-erc-tag-unescape "a\\:b\\sc\\\\d\\r\\n\\z\\")
                 "a;b c\\d\r\nz"))
  (should (equal (zr-erc-parse-tags "msgid=first;empty=;flag;msgid=a=b\\:c")
                 '(("flag") ("empty") ("msgid" . "a=b;c"))))
  (let ((zr-erc-reply--installed t))
    (let ((erc-tags-format nil))
      (should (equal (erc-parse-tags "+reply=a\\sb;msgid=c")
                     '((msgid . "c") (+reply . "a b")))))
    (let ((erc-tags-format 'legacy))
      (should (equal (erc-parse-tags "msgid=abc") '(("msgid" "abc")))))))

(defun zr-erc-reply-test--cap (command capabilities &optional continued)
  "Deliver a CAP COMMAND listing CAPABILITIES, optionally CONTINUED."
  (zr-erc-reply--cap
   nil (make-erc-response :command "CAP"
                          :command-args (append (list "nick" command)
                                                (and continued '("*"))
                                                (list capabilities))
                          :contents capabilities)))

(ert-deftest zr-erc-reply-capability-negotiation ()
  (with-temp-buffer
    (let ((erc-zr-reply-mode t) sent)
      (cl-letf (((symbol-function 'erc-server-send)
                 (lambda (line &rest _) (push line sent))))
        (zr-erc-reply--negotiate)
        (should (equal sent '("CAP LS 302")))
        (zr-erc-reply-test--cap "LS" "echo-message sasl=PLAIN" t)
        (should (= (length sent) 1))
        (zr-erc-reply-test--cap "LS" "message-tags")
        (should (equal (car sent) "CAP REQ :message-tags"))
        (should-not zr-erc-reply--caps)
        (zr-erc-reply-test--cap "ACK" "message-tags")
        (should (equal (car sent) "CAP REQ :echo-message"))
        (zr-erc-reply-test--cap "NAK" "echo-message")
        (should (equal zr-erc-reply--caps '("message-tags")))
        (should-not zr-erc-reply--pending)
        (zr-erc-reply-test--cap "DEL" "message-tags")
        (should-not zr-erc-reply--caps)
        (zr-erc-reply-test--cap "NEW" "message-tags")
        (should (equal (car sent) "CAP REQ :message-tags"))
        (zr-erc-reply--reset)
        (should-not zr-erc-reply--pending)
        (should-not zr-erc-reply--offered)))))

(ert-deftest zr-erc-reply-unsupported-server ()
  (with-temp-buffer
    (let ((erc-zr-reply-mode t) sent)
      (cl-letf (((symbol-function 'erc-server-send)
                 (lambda (line &rest _) (push line sent))))
        (zr-erc-reply-test--cap "LS" "echo-message sasl")
        (should-not sent)
        (should-not zr-erc-reply--caps)))))

(ert-deftest zr-erc-reply-send-tags-and-target-scope ()
  (let ((zr-erc-reply--outgoing '("#Chat" . "a; b\\c")))
    (cl-letf (((symbol-function 'zr-erc-reply--cap-p) (lambda (_) t)))
      (should (equal (zr-erc-reply--tag-message "PRIVMSG #chat :hello")
                     "@+reply=a\\:\\sb\\\\c PRIVMSG #chat :hello"))
      (should (equal (zr-erc-reply--tag-message "@+x=y PRIVMSG #Chat :hello")
                     "@+reply=a\\:\\sb\\\\c;+x=y PRIVMSG #Chat :hello"))
      (should (equal (zr-erc-reply--tag-message "PRIVMSG #other :hello")
                     "PRIVMSG #other :hello"))
      (should (equal (zr-erc-reply--tag-message "PONG :token") "PONG :token")))
    (cl-letf (((symbol-function 'zr-erc-reply--cap-p) #'ignore))
      (should-error (zr-erc-reply--tag-message "PRIVMSG #chat :hello")
                    :type 'user-error))))

(ert-deftest zr-erc-reply-send-remapped-tag ()
  (let ((zr-erc-reply--outgoing '("#chat" . "parent")))
    (cl-letf (((symbol-function 'zr-erc-reply--cap-p) (lambda (_) t)))
      (dolist (name '("+draft/reply" "+example.org/reply"))
        (let ((zr-erc-message-tag-send-remap (list (cons "+reply" name))))
          (should (equal
                   (zr-erc-reply--tag-message "@+x=y PRIVMSG #chat :hello")
                   (concat "@" name "=parent;+x=y PRIVMSG #chat :hello")))))
      (dolist (name '("" "+reply;other" "+reply=value" "+reply\r\n"))
        (let ((zr-erc-message-tag-send-remap (list (cons "+reply" name))))
          (should-error
           (zr-erc-reply--tag-message "PRIVMSG #chat :hello")
           :type 'user-error))))))

(defun zr-erc-reply-test--insert (id text &optional parent command reply-tag)
  "Insert ID, TEXT, PARENT and COMMAND, using REPLY-TAG or +reply."
  (let* ((erc-zr-reply-mode t)
         (erc-message-parsed
          (make-erc-response
           :command (or command "PRIVMSG") :sender "alice!u@host"
           :contents text
           :unparsed (concat "@msgid=" id
                              (and parent (concat ";" (or reply-tag "+reply")
                                                  "=" parent))
                              " :alice!u@host PRIVMSG #test :" text)))
         (start (point-max)))
    (goto-char start)
    (insert "<alice> " text "\n")
    (save-restriction
      (narrow-to-region start (point))
      (zr-erc-reply--remember))))

(ert-deftest zr-erc-reply-receive-remapped-tag ()
  (let ((zr-erc-message-tag-receive-remap
         '(("+custom/reply" . "+reply") ("draft/msgid" . "msgid"))))
    (should (equal
             (zr-erc-message-tags
              (make-erc-response
               :unparsed "@draft/msgid=child;+custom/reply=alias;+reply=canonical PRIVMSG #a :body"))
             '(("msgid" . "child") ("+reply" . "canonical"))))
    (with-temp-buffer
      (zr-erc-reply-test--insert "parent" "original")
      (zr-erc-reply-test--insert "child" "reply" "parent" nil "+custom/reply")
      (goto-char (zr-erc-reply--find "child"))
      (should (get-char-property (line-end-position) 'zr-erc-reply-indicator))
      (zr-erc-reply-jump)
      (should (= (point) (point-min)))))
  (let ((zr-erc-message-tag-receive-remap nil))
    (with-temp-buffer
      (zr-erc-reply-test--insert "child" "reply" "parent" nil "+draft/reply")
      (should-not (get-text-property (point-min) 'zr-erc-reply-parent)))))

(ert-deftest zr-erc-reply-visible-parent-and-navigation ()
  (with-temp-buffer
    (zr-erc-reply-test--insert "first" "明天几点开会？")
    (zr-erc-reply-test--insert "second" "十点" "first")
    (should (equal (buffer-string) "<alice> 明天几点开会？\n<alice> 十点\n"))
    (goto-char (zr-erc-reply--find (copy-sequence "second")))
    (should (equal (zr-erc-reply--preview (point)) "alice: 明天几点开会？"))
    (should (get-char-property (line-end-position) 'zr-erc-reply-indicator))
    (search-forward "十")
    (zr-erc-reply-jump)
    (should (= (point) (point-min)))
    ;; Buffer truncation must never redirect a stale reference elsewhere.
    (delete-region (point-min) (zr-erc-reply--find "second"))
    (goto-char (point-min))
    (should (equal (zr-erc-reply--preview (point)) "alice: 明天几点开会？"))
    (should-error (zr-erc-reply-jump) :type 'user-error)))

(ert-deftest zr-erc-reply-context-follows-window-visibility ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-reply-context-when-offscreen t)
        (zr-erc-reply--context-overlay nil)
        (zr-erc-reply--context-echo nil)
        (visible t)
        echo)
    (save-window-excursion
      (with-temp-buffer
        (erc-mode)
        (set-window-buffer (selected-window) (current-buffer))
        (zr-erc-reply-test--insert "parent" "original")
        (zr-erc-reply-test--insert "child" "reply" "parent")
        (goto-char (zr-erc-reply--find "child"))
        (cl-letf (((symbol-function 'pos-visible-in-window-p)
                   (lambda (position window &optional _partial)
                     (and visible (= position (point-min)) (eq window (selected-window)))))
                  ((symbol-function 'current-message) (lambda () echo))
                  ((symbol-function 'message) (lambda (format &rest args)
                                                (setq echo (and format (apply #'format format args))))))
          (zr-erc-reply--show-context)
          (should (= (overlay-start zr-erc-reply--context-overlay) (point-min)))
          (should (eq (overlay-get zr-erc-reply--context-overlay 'window) (selected-window)))
          (should-not echo)
          (setq visible nil)
          (zr-erc-reply--show-context)
          (should-not (overlay-buffer zr-erc-reply--context-overlay))
          (should (equal echo "↪ alice: original"))
          (setq echo "Another command's message")
          (zr-erc-reply--show-context)
          (should (equal echo "Another command's message"))
          (setq echo nil)
          (let ((zr-erc-reply-context-when-offscreen nil))
            (zr-erc-reply--show-context)
            (should-not echo))
          (zr-erc-reply--show-context)
          (goto-char (point-max))
          (zr-erc-reply--show-context)
          (should-not echo))))))

(ert-deftest zr-erc-reply-offscreen-overlay-is-window-local-and-temporary ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-reply-context-when-offscreen 'overlay)
        (zr-erc-reply--preview-overlay nil)
        (pre-command-hook nil))
    (save-window-excursion
      (with-temp-buffer
        (erc-mode)
        (delete-other-windows)
        (let* ((window (selected-window))
               (other (split-window-right))
               (excerpt "↪ alice: original"))
          (set-window-buffer window (current-buffer))
          (set-window-buffer other (current-buffer))
          (zr-erc-reply-test--insert "parent" "original")
          (zr-erc-reply-test--insert "middle" "first visible message")
          (zr-erc-reply-test--insert "child" "reply" "parent")
          (let ((top (zr-erc-reply--find "middle"))
                (child (zr-erc-reply--find "child"))
                (text (buffer-string)))
            (goto-char child)
            (set-window-start window top)
            (cl-letf (((symbol-function 'pos-visible-in-window-p) #'ignore)
                      ((symbol-function 'current-message) (lambda () "Other message")))
              (zr-erc-reply--show-context)
              (should (equal (get-char-property top 'display window) excerpt))
              (should-not (get-char-property top 'display other))
              (should (equal (buffer-string) text))
              (run-hooks 'pre-command-hook)
              (should-not zr-erc-reply--preview-overlay)
              (should-not (get-char-property top 'display window))
              (set-window-start window child)
              (zr-erc-reply--show-context)
              (should (= (overlay-start zr-erc-reply--preview-overlay) child))
              (should (equal (overlay-get zr-erc-reply--preview-overlay 'before-string)
                             (concat excerpt "\n")))
              (let ((zr-erc-reply-context-when-offscreen nil))
                (zr-erc-reply--show-context))
              (should-not zr-erc-reply--preview-overlay)
              (should-not pre-command-hook))))))))

(ert-deftest zr-erc-reply-filling-uses-the-message-body ()
  (let ((erc-modules nil)
        (erc-fill-function #'erc-fill-variable)
        (erc-fill-column 24))
    (unwind-protect
        (with-temp-buffer
          (erc-zr-reply-mode 1)
          (zr-erc-reply-test--insert "parent" "original")
          (let ((start (point-max)))
            (zr-erc-reply-test--insert "child" "one two three four five six seven" "parent")
            (save-restriction
              (narrow-to-region start (point-max))
              (erc-fill)
              (should (string-prefix-p "<alice> one"
                                       (buffer-substring-no-properties
                                        (point-min) (point-max))))
              (should (> (cl-count ?\n (buffer-string)) 1))
              (should (equal (get-text-property start 'zr-erc-reply-parent) "parent")))))
      (erc-zr-reply-mode -1))))

(ert-deftest zr-erc-reply-missing-parent-and-buffer-isolation ()
  (with-temp-buffer
    (zr-erc-reply-test--insert "same-id" "another conversation")
    (with-temp-buffer
      (zr-erc-reply-test--insert "reply" "body" "same-id" "NOTICE")
      (should (equal (zr-erc-reply--preview (point-min)) "Original unavailable: same-id"))
      (should-not (zr-erc-reply--find "same-id"))
      (goto-char (point-min))
      (should-error (zr-erc-reply-jump) :type 'user-error))))

(ert-deftest zr-erc-reply-bridge-reply-chain ()
  (with-temp-buffer
    (zr-erc-reply-test--insert
     "9744cgxk9kcy93pwkieje3vqzw" "说说"
     "85udcif97ek3hhikc2a5v74ewe" nil "+draft/reply")
    (should (equal (zr-erc-reply--preview (point-min))
                   "Original unavailable: 85udcif97ek3hhikc2a5v74ewe"))
    (goto-char (point-min))
    (should-error (zr-erc-reply-jump) :type 'user-error)
    (zr-erc-reply-test--insert
     "93hudzrjsp2a92yk68q428ccb6" "想说什么" "9744cgxk9kcy93pwkieje3vqzw")
    (zr-erc-reply-test--insert
     "r7jw8mf9znnm5ht5di9xem7v3w" "xxxx 我说呢"
     "93hudzrjsp2a92yk68q428ccb6" nil "+draft/reply")
    (goto-char (zr-erc-reply--find "r7jw8mf9znnm5ht5di9xem7v3w"))
    (should (equal (zr-erc-reply--preview (point)) "alice: 想说什么"))
    (zr-erc-reply-jump)
    (should (= (point) (zr-erc-reply--find "93hudzrjsp2a92yk68q428ccb6")))
    ;; Navigation also works from within the body.
    (goto-char (point-max))
    (search-backward "xxxx 我说呢")
    (zr-erc-reply-jump)
    (should (= (point) (zr-erc-reply--find "93hudzrjsp2a92yk68q428ccb6")))
    (zr-erc-reply-jump)
    (should (= (point) (point-min)))))

(ert-deftest zr-erc-reply-echo-suppression ()
  (dolist (echo '(nil t))
    (cl-letf (((symbol-function 'zr-erc-reply--cap-p) (lambda (_) echo)))
      (let ((input (make-erc-input :sendp t :insertp t)))
        (zr-erc-reply--suppress-input-echo input)
        (should (erc-input-sendp input))
        (should (eq (erc-input-insertp input) (not echo))))
      (dolist (parsed '(nil t))
        (dolist (kind '(input-chan-privmsg input-query-notice ctcp-action-input status))
          (let ((erc--msg-props (make-hash-table))
                (erc-message-parsed parsed)
                (erc-insert-this t))
            (puthash 'erc--msg kind erc--msg-props)
            (zr-erc-reply--suppress-command-echo "outgoing")
            (should (eq erc-insert-this (not (and echo (not parsed) (not (eq kind 'status))))))))))))

(ert-deftest zr-erc-reply-module-lifecycle ()
  (let ((erc-modules nil))
    (unwind-protect
        (progn
          (erc-zr-reply-mode 1)
          (erc-zr-reply-mode 1)
          (should (memq 'zr-reply erc-modules))
          (should (memq #'zr-erc-reply--suppress-input-echo erc-pre-send-functions))
          (should (timerp zr-erc-reply--context-timer))
          (erc-zr-reply-mode -1)
          (should-not zr-erc-reply--installed)
          (should-not (memq #'zr-erc-reply--suppress-input-echo erc-pre-send-functions))
          (should-not zr-erc-reply--context-timer))
      (erc-zr-reply-mode -1))))

(defmacro zr-erc-reply-test--with-server (&rest body)
  "Run BODY with a connected ERC buffer and a captured send queue."
  (declare (indent 0))
  `(with-temp-buffer
     (let ((erc-modules nil) (erc-zr-reply-mode t)
           (erc-server-auto-reconnect nil)
           (erc-send-modify-hook nil) (erc-send-post-hook nil)
           (transient-mark-mode t)
           (zr-erc-reply-region-quote 'append))
       (erc-mode)
       (setq-local erc-send-completed-hook nil)
       (setq erc-server-process
             (make-pipe-process :name "reply-test" :buffer (current-buffer)
                                :noquery t :sentinel #'ignore :filter #'ignore)
             erc-server-current-nick "me" erc-session-server "test"
             erc-server-connected t erc-default-recipients '("#test")
             erc-server-users (make-hash-table :test #'equal)
             erc-channel-users (make-hash-table :test #'equal)
             zr-erc-reply--caps '("message-tags"))
       (zr-erc-reply-test--insert "parent" "original line\n\n  第二行 \\&")
       (add-text-properties (point-min) (point-max) '(read-only t))
       (erc--initialize-markers (point) nil)
       (unwind-protect
           (cl-letf (((symbol-function 'erc-server-send-queue) #'ignore))
             ,@body)
         (when erc-server-flood-timer (cancel-timer erc-server-flood-timer))
         (delete-process erc-server-process)))))

(defun zr-erc-reply-test--select (text)
  "Activate a region containing literal TEXT in the original message."
  (goto-char (point-min))
  (search-forward text erc-insert-marker)
  (set-mark (- (point) (length text)))
  (setq mark-active t))

(ert-deftest zr-erc-reply-region-quoting-through-prompt ()
  (pcase-dolist
      (`(,option ,draft ,selection ,expected)
       '((append "答复" "original line\n\n  第二行 \\&\n"
                 "答复\n> original line\n> \n>   第二行 \\&\n> ")
         ("[q.*]" "Before\n[q.*]\nAfter\n[q.*]" "original line\n\n  第二行 \\&"
          "Before\n> original line\n> \n>   第二行 \\&\nAfter\n> original line\n> \n>   第二行 \\&")
         ("[quote]" "[QUOTE]" "original" "[QUOTE]\n> original")
         (nil "/literal reply" "original" "/literal reply")
         ("[quote]" "[quote]" nil "[quote]")
         (append "" "original" "> original")
         (append "reply\n" "original" "reply\n> original")))
    (zr-erc-reply-test--with-server
      (setq zr-erc-reply-region-quote option)
      (goto-char (point-max))
      (insert draft)
      (if selection
          (zr-erc-reply-test--select selection)
        (goto-char (point-min))
        (setq mark-active nil))
      (let (sent)
        (add-hook 'erc-send-completed-hook (lambda (text) (setq sent text)) nil t)
        (call-interactively #'zr-erc-reply)
        (should (equal sent expected))
        (should (string-empty-p (erc-user-input)))
        (should (equal (mapcar #'car erc-server-flood-queue)
                       (mapcar (lambda (line)
                                 (concat "@+reply=parent PRIVMSG #test :" line "\r\n"))
                               (split-string expected "\n"))))))))

(ert-deftest zr-erc-reply-region-reversed-and-narrowed ()
  (dolist (reversed '(nil t))
    (zr-erc-reply-test--with-server
      (goto-char (point-max))
      (insert "reply")
      (zr-erc-reply-test--select "original")
      (when reversed (exchange-point-and-mark))
      (narrow-to-region (region-beginning) (region-end))
      (let ((start (point-min)) (end (point-max)) (position (point)))
        (zr-erc-reply)
        (should (= start (point-min)))
        (should (= end (point-max)))
        (should (= position (point)))
        (should (equal (mapcar #'car erc-server-flood-queue)
                       '("@+reply=parent PRIVMSG #test :reply\r\n"
                         "@+reply=parent PRIVMSG #test :> original\r\n")))))))

(ert-deftest zr-erc-reply-region-failure-restores-draft ()
  (dolist (failure '(error quit abort))
    (zr-erc-reply-test--with-server
      (setq zr-erc-reply-region-quote "[quote]")
      (goto-char (point-max))
      (insert (propertize "/reply\n[quote]" 'zr-test-draft t))
      (zr-erc-reply-test--select "original")
      (let ((draft (buffer-substring erc-input-marker (point-max)))
            (position (point)))
        (add-hook 'erc--input-review-functions
                  (lambda (state)
                    (should (equal (erc--input-split-string state)
                                   "/reply\n> original"))
                    (pcase failure
                      ('abort (setf (erc--input-split-abortp state) '(test)))
                      (_ (signal failure '("Send failed")))))
                  -100 t)
        (if (eq failure 'abort)
            (zr-erc-reply)
          (condition-case err
              (progn (zr-erc-reply) (ert-fail "Expected send failure"))
            ((error quit) (should (eq (car err) failure)))))
        (should (= position (point)))
        (should (equal-including-properties
                 (buffer-substring erc-input-marker (point-max)) draft))
        (should-not erc-server-flood-queue)))))

(ert-deftest zr-erc-reply-region-completion-error-keeps-sent-draft-cleared ()
  (zr-erc-reply-test--with-server
    (goto-char (point-max))
    (insert "reply")
    (zr-erc-reply-test--select "original")
    (add-hook 'erc-send-completed-hook (lambda (_) (error "Completion failed")) nil t)
    (should-error (zr-erc-reply))
    (should (string-empty-p (erc-user-input)))
    (should (= (length erc-server-flood-queue) 2))))

(ert-deftest zr-erc-reply-region-empty-placeholder-and-empty-draft ()
  (zr-erc-reply-test--with-server
    (goto-char (point-max))
    (insert "reply")
    (zr-erc-reply-test--select "original")
    (setq zr-erc-reply-region-quote "")
    (should-error (zr-erc-reply) :type 'user-error)
    (should (equal (erc-user-input) "reply"))
    (should-not erc-server-flood-queue))
  (dolist (active '(nil t))
    (zr-erc-reply-test--with-server
      (goto-char (point-min))
      (set-mark (point))
      (setq mark-active active)
      (should-error (zr-erc-reply) :type 'user-error)
      (should (string-empty-p (erc-user-input)))
      (should-not erc-server-flood-queue))))

(defun zr-erc-reply-test--wait (predicate)
  "Wait at most ten seconds for PREDICATE while processing network input."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should (funcall predicate))))

(defun zr-erc-reply-test--position (buffer text)
  "Find literal TEXT in BUFFER, returning its start."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (when (search-forward text nil t) (- (point) (length text))))))

(defun zr-erc-reply-test--input (text)
  "Submit TEXT through ERC's prompt, just like typing RET."
  (goto-char (point-max))
  (insert text)
  (let ((erc-accidental-paste-threshold-seconds nil))
    (erc-send-current-line)))

(defun zr-erc-reply-test--reply (text)
  "Write TEXT into ERC's input area, then reply to the message at point."
  (save-excursion
    (goto-char (point-max))
    (insert text))
  (zr-erc-reply))

(ert-deftest zr-erc-reply-live-ergo ()
  (skip-unless (getenv "ZR_ERC_REPLY_TEST_PORT"))
  (let ((erc-modules '(networks button fill stamp))
        (zr-erc-stitch-rules
         '((:end " <clipped message>\\'"
            :start "\\`<clipped message> " :separator "")))
        (zr-erc-completion-rules
         '((:source sender :regexp "\\`\\(.+\\)-\\([0-9]+\\)/onebot\\'"
            :groups (1 2))))
        (erc-server-auto-reconnect nil)
        (erc-flood-protect nil)
        (erc-server-flood-penalty 0)
        (erc-prompt-for-password nil)
        (erc-kill-buffer-on-part nil)
        (erc-debug-irc-protocol t)
        (port (string-to-number (getenv "ZR_ERC_REPLY_TEST_PORT")))
        (old-buffers (buffer-list))
        alice bob a b ap bp)
    (unwind-protect
        (progn
          (erc-zr-reply-mode 1)
          (erc-zr-stitch-mode 1)
          (erc-zr-completion-mode 1)
          (erc-zr-link-mode 1)
          (setq alice (erc :server "127.0.0.1" :port port :nick "zr-alice"
                           :full-name "ERC reply test")
                bob (erc :server "127.0.0.1" :port port :nick "zr-bob"
                         :full-name "ERC reply test")
                ap (buffer-local-value 'erc-server-process alice)
                bp (buffer-local-value 'erc-server-process bob))
          (zr-erc-reply-test--wait
           (lambda ()
             (and (with-current-buffer alice (zr-erc-reply--cap-p "echo-message"))
                  (with-current-buffer bob (zr-erc-reply--cap-p "echo-message")))))
          (with-current-buffer alice (erc-cmd-JOIN "#zr-replies"))
          (with-current-buffer bob (erc-cmd-JOIN "#zr-replies"))
          (zr-erc-reply-test--wait
           (lambda ()
             (and (setq a (erc-get-buffer "#zr-replies" ap))
                  (setq b (erc-get-buffer "#zr-replies" bp)))))
          (with-current-buffer a (zr-erc-reply-test--input "明天几点开会？"))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position b "明天几点开会？")))
          (let ((original (with-current-buffer b
                            (goto-char (zr-erc-reply-test--position b "明天几点开会？"))
                            (get-text-property (point) 'zr-erc-reply-msgid))))
            (should original)
            (with-current-buffer b (zr-erc-reply-test--reply "十点开会"))
            (zr-erc-reply-test--wait
             (lambda () (and (zr-erc-reply-test--position a "十点开会")
                             (zr-erc-reply-test--position b "十点开会"))))
            (dolist (buffer (list a b))
              (with-current-buffer buffer
                (goto-char (zr-erc-reply-test--position buffer "十点开会"))
                (should (equal (zr-erc-reply--preview (point)) "zr-alice: 明天几点开会？"))
                (should (equal (get-text-property (point) 'zr-erc-reply-parent) original))
                (should (get-text-property (point) 'zr-erc-reply-msgid))
                (should-not (get-text-property (point) 'erc-parsed))
                (zr-erc-reply-jump)
                (should (equal (get-text-property (point) 'zr-erc-reply-msgid) original)))))
          ;; Own echoed messages are replyable, and displayed only once.
          (with-current-buffer a
            (goto-char (zr-erc-reply-test--position a "明天几点开会？"))
            (zr-erc-reply-test--reply "/literal reply, not a command"))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position b "/literal reply, not a command")))
          (dolist (buffer (list a b))
            (with-current-buffer buffer
              (goto-char (point-min))
              (should (= 1 (how-many "十点开会" (point-min) (point-max))))))
          ;; Ordinary /ME should also appear once while echo-message is active.
          (with-current-buffer a (zr-erc-reply-test--input "/me waves-test"))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position a "waves-test")))
          (with-current-buffer a
            (should (= 1 (how-many "waves-test" (point-min) (point-max)))))
          ;; Clipped protocol messages render once, with both IDs retained.
          (with-current-buffer b
            (erc-server-send "PRIVMSG #zr-replies :stitched-one <clipped message>" t)
            (erc-server-send "PRIVMSG #zr-replies :<clipped message> -two" t))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position a "stitched-one-two")))
          (with-current-buffer a
            (goto-char (zr-erc-reply-test--position a "stitched-one-two"))
            (let ((ids (get-text-property (point) 'zr-erc-reply-ids)))
              (should (= 2 (length ids)))
              (should (= (zr-erc-reply--find (car ids))
                         (zr-erc-reply--find (cadr ids))))))
          ;; Every fragment of a multiline/long reply keeps its reference.
          (let ((owner (if (with-current-buffer a
                             (string-match-p "@" (erc-get-channel-membership-prefix
                                                   (erc-current-nick)))) a b)))
            (with-current-buffer owner
              (erc-server-send "RELAYMSG #zr-replies 白雪-17225180/onebot :relay-completion-test" t)))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position a "relay-completion-test")))
          (with-current-buffer a
            (goto-char (point-max))
            (insert "@17")
            (erc-tab 1)
            (should (equal (erc-user-input) "@17225180"))
            (delete-region erc-input-marker (point-max)))
          (with-current-buffer b
            (erc-server-send "PRIVMSG #zr-replies :image https://example.test/erc-image.png" t))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position a "https://example.test/erc-image.png")))
          (with-current-buffer a
            (goto-char (zr-erc-reply-test--position a "https://example.test/erc-image.png"))
            (should (eq (plist-get (button-get (button-at (point)) 'zr-erc-link-item) :type) 'file))
            (should-not zr-erc-link--jobs))
          (let ((body (concat (make-string 700 ?x) "\nlast-fragment-test")) original)
            (with-current-buffer b
              (goto-char (zr-erc-reply-test--position b "明天几点开会？"))
              (setq original (get-text-property (point) 'zr-erc-reply-msgid))
              (zr-erc-reply-test--reply body))
            (zr-erc-reply-test--wait
             (lambda () (zr-erc-reply-test--position a "last-fragment-test")))
            (with-current-buffer a
              (goto-char (point-min))
              (while (re-search-forward "x\\{10,\\}\\|last-fragment-test" nil t)
                (should (equal (get-text-property (match-beginning 0)
                                                  'zr-erc-reply-parent)
                               original)))))
          ;; Private conversations use the same references and echo handling.
          (with-current-buffer a (zr-erc-reply-test--input "/msg zr-bob private-original-test"))
          (let (qa qb)
            (zr-erc-reply-test--wait
             (lambda () (and (setq qa (erc-get-buffer "zr-bob" ap))
                             (setq qb (erc-get-buffer "zr-alice" bp))
                             (zr-erc-reply-test--position qb "private-original-test"))))
            (with-current-buffer qb
              (goto-char (zr-erc-reply-test--position qb "private-original-test"))
              (zr-erc-reply-test--reply "private-reply-test"))
            (zr-erc-reply-test--wait
             (lambda () (and (zr-erc-reply-test--position qa "private-reply-test")
                             (zr-erc-reply-test--position qb "private-reply-test"))))
            (dolist (buffer (list qa qb))
              (with-current-buffer buffer
                (goto-char (zr-erc-reply-test--position buffer "private-reply-test"))
                (should (equal (zr-erc-reply--preview (point)) "zr-alice: private-original-test")))))
          ;; A server without echo-message still supports incoming references.
          (with-current-buffer bob (erc-server-send "CAP REQ :-echo-message" t))
          (zr-erc-reply-test--wait
           (lambda () (not (with-current-buffer bob
                            (zr-erc-reply--cap-p "echo-message")))))
          (with-current-buffer b
            (goto-char (zr-erc-reply-test--position b "明天几点开会？"))
            (zr-erc-reply-test--reply "no-echo-reply-test")
            (should (= 1 (how-many "no-echo-reply-test" (point-min) (point-max))))
            (goto-char (zr-erc-reply-test--position b "no-echo-reply-test"))
            (should (get-text-property (point) 'zr-erc-reply-parent))
            (should-not (get-text-property (point) 'zr-erc-reply-msgid)))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position a "no-echo-reply-test")))
          ;; Shutdown must remove all integration after the negative CAP ACKs.
          (erc-zr-reply-mode -1)
          (zr-erc-reply-test--wait (lambda () (not zr-erc-reply--installed)))
          (with-current-buffer a
            (zr-erc-reply-test--input "after-disable-test"))
          (zr-erc-reply-test--wait
           (lambda () (zr-erc-reply-test--position b "after-disable-test")))
          (with-current-buffer a
            (should (= 1 (how-many "after-disable-test" (point-min) (point-max)))))
          ;; Enabling on already registered connections negotiates afresh.
          (erc-zr-reply-mode 1)
          (zr-erc-reply-test--wait
           (lambda () (and (with-current-buffer alice (zr-erc-reply--cap-p "echo-message"))
                           (with-current-buffer bob (zr-erc-reply--cap-p "echo-message")))))
          (when-let* ((file (getenv "ZR_ERC_REPLY_TEST_TRANSCRIPT")))
            (with-current-buffer a (write-region (point-min) (point-max) file nil 'silent))))
      (when-let* ((file (getenv "ZR_ERC_REPLY_TEST_PROTOCOL"))
                  (buffer (get-buffer "*erc-protocol*")))
        (with-current-buffer buffer
          (let ((coding-system-for-write 'utf-8-emacs))
            (write-region (point-min) (point-max) file nil 'silent))))
      (dolist (process (list ap bp))
        (when (process-live-p process) (delete-process process)))
      (erc-zr-reply-mode -1)
      (erc-zr-stitch-mode -1)
      (erc-zr-completion-mode -1)
      (erc-zr-link-mode -1)
      (dolist (buffer (cl-set-difference (buffer-list) old-buffers))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'zr-erc-reply-test)
;;; zr-erc-reply-test.el ends here
