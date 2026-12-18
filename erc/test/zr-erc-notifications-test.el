;;; zr-erc-notifications-test.el --- ERC notification tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'erc-fill)
(require 'erc-sasl)
(require 'zr-erc-notifications)
(require 'zr-erc-display)
(require 'zr-erc-link)
(require 'zr-notify)

(defmacro zr-erc-notifications-test--with-module (&rest body)
  "Enable the module for BODY, retaining ERC's existing skip predicates."
  (declare (indent 0) (debug t))
  `(let ((erc-modules nil)
         (erc-desktop-notifications-skip-predicates
          (copy-sequence erc-desktop-notifications-skip-predicates)))
     (unwind-protect
         (progn (erc-zr-notifications-mode 1) ,@body)
       (erc-zr-notifications-mode -1))))

(defmacro zr-erc-notifications-test--with-conversation (target &rest body)
  "Run BODY with a real offline ERC insertion pipeline for TARGET."
  (declare (indent 1) (debug t))
  `(let ((erc-modules nil)
         (erc-fill-mode t)
         (erc--fill-wrap-scrolltobottom-exempt-p t)
         (erc-fill-wrap-merge nil)
         (erc-insert-modify-hook '(erc-match-message erc-fill))
         (erc-insert-post-hook nil)
         (erc-text-matched-hook '(erc-notifications-notify-on-match))
         (erc-match-functions
          (append (default-value 'erc-match-functions)
                  '(erc-desktop-notifications-match-query))))
     (with-temp-buffer
       (erc-mode)
       (setq erc-server-current-nick "me"
             erc-session-server "irc.example"
             erc--target (erc--target-from-string ,target))
       (setq erc-default-recipients (list (erc-target)))
       (erc--initialize-markers nil nil)
       (erc-fill-wrap-mode 1)
       (add-hook 'erc-insert-modify-hook #'erc-button-add-buttons -10 t)
       ,@body)))

(defmacro zr-erc-notifications-test--with-links (&rest body)
  "Enable link recognition for BODY and restore its notification hook."
  (declare (indent 0) (debug t))
  `(let ((erc-insert-post-hook (copy-sequence erc-insert-post-hook))
         (zr-erc-notifications-callback-range-functions
          (copy-sequence zr-erc-notifications-callback-range-functions)))
     (unwind-protect
         (progn (erc-zr-link-mode 1) ,@body)
       (erc-zr-link-mode -1))))

(defmacro zr-erc-notifications-test--with-server (&rest body)
  "Run BODY with a separate ERC server buffer and offline process."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (erc-mode)
     (setq erc-server-current-nick "me"
           erc-session-server "irc.example"
           erc-server-process
           (make-pipe-process :name "notifications-test" :buffer (current-buffer)
                              :noquery t :sentinel #'ignore :filter #'ignore))
     (erc--initialize-markers nil nil)
     (unwind-protect
         (let ((erc-timer-hook nil)) ,@body)
       (delete-process erc-server-process))))

(defun zr-erc-notifications-test--batch (marker &optional type parent)
  "Dispatch a BATCH with MARKER, TYPE and PARENT in this server buffer."
  (erc-call-hooks
   erc-server-process
   (make-erc-response
    :sender "irc.example" :command "BATCH"
    :command-args (append (list marker) (and type (list type "#c")))
    :unparsed (concat (and parent (concat "@batch=" parent " "))
                      ":irc.example BATCH " marker
                      (and type (concat " " type " #c"))))))

(defun zr-erc-notifications-test--response (sender body &optional tags command)
  "Create a parsed message from SENDER with BODY, TAGS and COMMAND."
  (let ((command (or command "PRIVMSG"))
        (target (if (erc-query-buffer-p) "me" (or (erc-target) "#c"))))
    (make-erc-response
     :sender sender :command command :command-args (list target body)
     :contents body
     :unparsed (concat (and tags (concat "@" tags " "))
                       ":" sender " " command " " target " :" body))))

(defun zr-erc-notifications-test--insert (nick body &optional tags)
  "Insert a PRIVMSG from NICK with BODY and raw TAGS through ERC."
  (let* ((parsed (zr-erc-notifications-test--response
                  (concat nick "!u@h") body tags))
         (erc--parsed-response parsed)
         (erc--msg-prop-overrides
          `((erc--msg . PRIVMSG) (erc--spkr . ,nick)
            (erc--pfx . erc--pfx-skip-spkr-fwd)))
         (start (marker-position erc-insert-marker)))
    (erc-display-message
     parsed nil (current-buffer)
     (concat "<" (propertize nick 'erc--speaker nick) "> " body))
    ;; Notification handling must let the later fill hook finish insertion.
    (should (get-text-property start 'line-prefix))
    (should (equal (get-text-property start 'wrap-prefix)
                   '(space :width erc-fill--wrap-value)))))

(ert-deftest zr-erc-notifications-module-lifecycle ()
  "Loading is inert; enabling twice preserves native predicates and hooks."
  (should-not erc-zr-notifications-mode)
  (should-not erc-notifications-mode)
  (should-not erc-match-mode)
  (let ((erc-modules nil)
        (erc-desktop-notifications-skip-predicates '(ignore))
        (insert-hook erc-insert-modify-hook)
        (match-hook erc-text-matched-hook)
        (notifications (symbol-function 'notifications-notify))
        (android (symbol-function 'android-notifications-notify)))
    (unwind-protect
        (progn
          (erc-zr-notifications-mode 1)
          (erc-zr-notifications-mode 1)
          (should (memq 'zr-notifications erc-modules))
          (should (memq #'ignore erc-desktop-notifications-skip-predicates))
          (should (= (cl-count #'zr-erc-notifications--skip-p
                               erc-desktop-notifications-skip-predicates) 1))
          (pcase-dolist (`(,function ,_where ,advice) zr-erc-notifications--advices)
            (should (advice-member-p advice function)))
          (should (eq (symbol-function 'notifications-notify) notifications))
          (should (eq (symbol-function 'android-notifications-notify) android))
          (erc-zr-notifications-mode -1)
          (erc-zr-notifications-mode -1)
          (should (equal erc-desktop-notifications-skip-predicates '(ignore)))
          (pcase-dolist (`(,function ,_where ,advice) zr-erc-notifications--advices)
            (should-not (advice-member-p advice function)))
          (should (equal erc-insert-modify-hook insert-hook))
          (should (equal erc-text-matched-hook match-hook))
          (should (eq (symbol-function 'notifications-notify) notifications))
          (should (eq (symbol-function 'android-notifications-notify) android)))
      (erc-zr-notifications-mode -1))))

(ert-deftest zr-erc-notifications-relay-sender-recognition ()
  "Accept tagged Unicode and slash NUHs without changing nickname validation."
  (zr-erc-notifications-test--with-module
    (dolist (tag '("draft/relaymsg=bot" "relaymsg=bot"))
      (dolist (command '("PRIVMSG" "NOTICE"))
        (dolist (sender '("aaaa-123/onebot!u@h" "张三-123/onebot!u@h"))
          (should (equal (erc-get-parsed-vector-nick
                          (zr-erc-notifications-test--response sender "hi" tag command))
                         sender)))))
    (should-not (erc-is-valid-nick-p "张三-123/onebot"))
    (dolist (sender '("server.example" "bad/relay!u" "bad/relay!u@"
                      "bad name/relay!u@h" "bad/relay!u@h\n"))
      (should-not (erc-get-parsed-vector-nick
                   (zr-erc-notifications-test--response sender "hi" "draft/relaymsg=bot"))))
    (should-not (erc-get-parsed-vector-nick
                 (zr-erc-notifications-test--response "张三/onebot!u@h" "hi")))
    (should-not (erc-get-parsed-vector-nick
                 (zr-erc-notifications-test--response
                  "张三/onebot!u@h" "hi" "draft/relaymsg=bot" "JOIN")))
    (should (equal (erc-get-parsed-vector-nick
                    (zr-erc-notifications-test--response "other!u@h" "hi"))
                   "other!u@h"))))

(ert-deftest zr-erc-notifications-mentions-and-self-echoes ()
  "Real mentions notify, self echoes and ordinary messages do not."
  (let (sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (dolist (sample '(("me" "hello" nil)
                            ("ME" "me: hello" nil)
                            ("other" "hello" nil)
                            ("张三/onebot" "hello" "draft/relaymsg=bot")
                            ("张三/onebot" "me: hello" nil)))
            (apply #'zr-erc-notifications-test--insert sample)
            (should-not sent))
          (dolist (sample '(("other" "me: hello" nil)
                            ("aaaa-123/onebot" "me: 你好" "draft/relaymsg=bot")
                            ("张三-123/onebot" "me: 你好" "relaymsg=bot")))
            (apply #'zr-erc-notifications-test--insert sample)
            (should (string-match-p (regexp-quote (car sample))
                                    (plist-get (car sent) :title))))
          (should (= (length sent) 3)))))))

(ert-deftest zr-erc-notifications-url-only-channel-mentions ()
  "Nicknames inside URLs do not notify, and disabling restores native behavior."
  (let ((regression "[me-123/relay] https://bridge.me.example/forward.md")
        (zr-erc-notifications-rules '((:notify t)))
        sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#relay"
          (dolist (body (list "[me-123/relay] [            ]"
                             regression
                             "https://example.test/me"
                             "https://example.test/?user=me"
                             "https://example.test/#me"
                             "HTTP://bridge.ME.example/forward.md"
                             "www.me.example/forward.md"
                             "ftp://bridge.me.example/forward.md"
                             "[https://bridge.me.example/forward.md]"
                             "[forward](https://bridge.me.example/forward.md)"
                             "<https://bridge.me.example/forward.md>"
                             "(https://bridge.me.example/forward.md)"
                             "https://bridge.me.example/a https://example.test/me"))
            (zr-erc-notifications-test--insert "bridge-bot" body)
            (should-not sent))
          (should (string-match-p (regexp-quote regression) (buffer-string)))
          (should (text-property-any (point-min) (point-max)
                                     'font-lock-face 'erc-current-nick-face))
          (erc-zr-notifications-mode -1)
          (zr-erc-notifications-test--insert "bridge-bot" regression)
          (should (= (length sent) 1)))))))

(ert-deftest zr-erc-notifications-mentions-outside-urls ()
  "Mentions outside URLs still notify with the original notification body."
  (let (sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (dolist (body '("me: https://bridge.me.example/forward.md"
                          "https://bridge.me.example/forward.md me: hello"
                          "https://example.test/me ME: hello https://example.test/#me"
                          "me: https://example.test/forward.md"
                          "(https://bridge.me.example/forward.md), me: hello"))
            (let ((count (length sent)))
              (zr-erc-notifications-test--insert "bridge-bot" body)
              (should (= (length sent) (1+ count)))
              (should (equal (plist-get (car sent) :body) (concat body "\n"))))))))))

(ert-deftest zr-erc-notifications-query-url-mentions ()
  "URLs in private messages preserve the native notification behavior."
  (dolist (body '("https://bridge.me.example/forward.md"
                  "https://example.test/forward.md"))
    (let (sent)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest options) (push options sent) 7)))
        (zr-erc-notifications-test--with-module
          (zr-erc-notifications-test--with-conversation "bridge-bot"
            (erc-zr-notifications-mode -1)
            (zr-erc-notifications-test--insert "bridge-bot" body)
            (let ((native-count (length sent)))
              (should (> native-count 0))
              (setq sent nil)
              (erc-zr-notifications-mode 1)
              (zr-erc-notifications-test--insert "bridge-bot" body)
              (should (= (length sent) native-count)))))))))

(ert-deftest zr-erc-notifications-link-callbacks-and-configuration ()
  "All link types are excluded by default; each callback can be allowed."
  (pcase-dolist (`(,callback ,rule ,body)
                '((zr-erc-link--file-callback
                   (:regexp "media:me" :replace "https://files.example/doc.pdf" :type file)
                   "media:me")
                  (zr-erc-link--file-callback
                   (:regexp "https://files\\.me\\.example/doc\\.pdf" :type file)
                   "https://files.me.example/doc.pdf")
                  (zr-erc-link--command-callback
                   (:regexp "action:me" :replace "/join #example" :type command)
                   "action:me")
                  (zr-erc-link--org-callback
                   (:regexp "project:me" :type org)
                   "project:me")))
    (let ((zr-erc-link-rules (list rule)) sent)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest options) (push options sent) 7))
                ((symbol-function 'zr-erc-link--fetch)
                 (lambda (&rest _) (ert-fail "Receiving links must not fetch")))
                ((symbol-function 'erc-send-input)
                 (lambda (&rest _) (ert-fail "Receiving links must not execute commands")))
                ((symbol-function 'org-link-open-from-string)
                 (lambda (&rest _) (ert-fail "Receiving links must not open Org links"))))
        (zr-erc-notifications-test--with-module
          (zr-erc-notifications-test--with-conversation "#c"
            (zr-erc-notifications-test--with-links
              (zr-erc-notifications-test--insert "bridge-bot" body)
              (should-not sent)
              (should (eq (button-get (next-button (point-min) t) 'erc-callback) callback))
              (let ((zr-erc-notifications-skip-callbacks
                     (remq callback zr-erc-notifications-skip-callbacks)))
                (zr-erc-notifications-test--insert "bridge-bot" body)
                (should (= (length sent) 1)))
              (setq sent nil)
              (zr-erc-notifications-test--insert "bridge-bot" (concat body " me: hello"))
              (should (= (length sent) 1))
              (setq sent nil)
              (let ((zr-erc-notifications-skip-callbacks nil))
                (zr-erc-notifications-test--insert "bridge-bot" body)
                (should (= (length sent) 1))))))))))

(ert-deftest zr-erc-notifications-link-selectors-order-and-disable ()
  "Notification ranges follow selectors, overlap order and link mode state."
  (pcase-dolist (`(,rules ,callbacks ,body)
                '((((:regexp "project:me" :type org :selector (:sender "^other$")))
                   (zr-erc-link--org-callback) "project:me")
                  (((:regexp "project:me" :type org)
                    (:regexp "project:me" :type command :replace "/join #example"))
                   (zr-erc-link--command-callback) "project:me")
                  (((:regexp "project:other" :type org)
                    (:regexp "me: project:other" :type command :replace "/join #example"))
                   (zr-erc-link--command-callback zr-erc-link--org-callback)
                   "me: project:other")))
    (let ((zr-erc-link-rules rules)
          (zr-erc-notifications-skip-callbacks callbacks)
          sent)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest options) (push options sent) 7)))
        (zr-erc-notifications-test--with-module
          (zr-erc-notifications-test--with-conversation "#c"
            (zr-erc-notifications-test--with-links
              (zr-erc-notifications-test--insert "bridge-bot" body)
              (should (= (length sent) 1))))))))
  (let ((zr-erc-link-rules '((:regexp "project:me" :type org))) sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (zr-erc-notifications-test--with-links
            (zr-erc-notifications-test--insert "bridge-bot" "project:me")
            (should-not sent)
            (erc-zr-link-mode -1)
            (zr-erc-notifications-test--insert "bridge-bot" "project:me")
            (should (= (length sent) 1))))))))

(ert-deftest zr-erc-notifications-custom-callback-and-nickname-buttons ()
  "Callback configuration filters custom buttons and preserves nickname buttons."
  (dolist (callback '(custom-link-callback erc-button--perform-nick-popup))
    (let ((zr-erc-notifications-skip-callbacks '(custom-link-callback)) sent)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest options) (push options sent) 7)))
        (zr-erc-notifications-test--with-module
          (zr-erc-notifications-test--with-conversation "#c"
            (add-hook 'erc-insert-modify-hook
                      (lambda ()
                        (save-excursion
                          (goto-char (point-min))
                          (search-forward "me:")
                          (put-text-property (- (point) 3) (1- (point)) 'erc-callback callback)))
                      -5 t)
            (zr-erc-notifications-test--insert "bridge-bot" "me: hello")
            (should (= (length sent) (if (eq callback 'custom-link-callback) 0 1)))
            (setq-local zr-erc-notifications-skip-callbacks nil)
            (setq sent nil)
            (zr-erc-notifications-test--insert "bridge-bot" "me: hello")
            (should (= (length sent) 1))))))))

(ert-deftest zr-erc-notifications-native-url-callback-can-be-allowed ()
  "Removing the native URL callback enables its nickname notifications."
  (let (sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (setq-local zr-erc-notifications-skip-callbacks
                      (remq 'browse-url-button-open-url zr-erc-notifications-skip-callbacks))
          (zr-erc-notifications-test--insert "bridge-bot" "https://files.me.example/doc.pdf")
          (should (= (length sent) 1)))))))

(ert-deftest zr-erc-notifications-queries-and-native-filtering ()
  "Relay private messages notify; native skip predicates still suppress them."
  (let (sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "张三/onebot"
          (zr-erc-notifications-test--insert "张三/onebot" "hello" "draft/relaymsg=bot")
          (should (= (length sent) 1))
          (zr-erc-notifications-test--insert "me" "hello")
          (should (= (length sent) 1))
          (add-hook 'erc-desktop-notifications-skip-predicates (lambda (_) t))
          (zr-erc-notifications-test--insert "张三/onebot" "hello" "draft/relaymsg=bot")
          (should (= (length sent) 1)))))))

(ert-deftest zr-erc-notifications-history-keeps-live-mentions-and-queries ()
  "Playback stays visible without notifying; interleaved live chat notifies."
  (dolist (type '("chathistory" "znc.in/playback"))
    (dolist (target '("#c" "张三/onebot"))
      (let ((zr-erc-notifications-rules '((:notify t))) sent)
        (cl-letf (((symbol-function 'notifications-notify)
                   (lambda (&rest options) (push options sent) 7)))
          (zr-erc-notifications-test--with-module
            (zr-erc-notifications-test--with-server
              (let ((process erc-server-process))
                (zr-erc-notifications-test--batch "+history" type)
                (zr-erc-notifications-test--with-conversation target
                  (setq erc-server-process process
                        zr-erc-notifications--last-id 42)
                  (dolist (nick '("other" "张三/onebot"))
                    (zr-erc-notifications-test--insert
                     nick "me: old message" "batch=history;draft/relaymsg=bot"))
                  (should (string-match-p "old message" (buffer-string)))
                  ;; Calls bypassing ERC's match API are suppressed as well.
                  (let ((erc--parsed-response
                         (zr-erc-notifications-test--response
                          "other!u@h" "me: old direct" "batch=history")))
                    (erc-notifications-notify "other" "me: old direct"))
                  (should-not sent)
                  (should (= zr-erc-notifications--last-id 42))
                  (zr-erc-notifications-test--insert
                   "张三/onebot" (if (erc-query-buffer-p) "live message" "me: live message")
                   "draft/relaymsg=bot")
                  (should (= (length sent) 1))
                  (should (= (plist-get (car sent) :replaces-id) 42))
                  (with-current-buffer (process-buffer process)
                    (zr-erc-notifications-test--batch "-history"))
                  (zr-erc-notifications-test--insert
                   "张三/onebot" (if (erc-query-buffer-p) "next message" "me: next message")
                   "draft/relaymsg=bot")
                  (should (= (length sent) 2)))))))))))

(ert-deftest zr-erc-notifications-nested-history-and-live-batches ()
  "Nested batches inherit history; unrelated and reused batch IDs stay live."
  (let (sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-server
          (let ((process erc-server-process) consumed)
            ;; Model multiline's consuming handler at its real hook depth.
            (add-hook (erc-get-hook "BATCH")
                      (lambda (_process parsed)
                        (when (member (car (erc-response.command-args parsed))
                                      '("+multiline" "-multiline"))
                          (push (gethash "multiline"
                                         zr-erc-notifications--history-batches)
                                consumed)
                          t))
                      -95 t)
            (zr-erc-notifications-test--batch "+history" "chathistory")
            (zr-erc-notifications-test--batch "+multiline" "draft/multiline" "history")
            (zr-erc-notifications-test--batch "+nested" "custom" "multiline")
            (zr-erc-notifications-test--batch "+live" "draft/multiline")
            (zr-erc-notifications-test--with-conversation "#c"
              (setq erc-server-process process)
              (dolist (id '("history" "multiline" "nested"))
                (zr-erc-notifications-test--insert
                 "other" "me: playback" (concat "batch=" id)))
              (should-not sent)
              (zr-erc-notifications-test--insert "other" "me: live" "batch=live")
              (should (= (length sent) 1))
              (with-current-buffer (process-buffer process)
                (zr-erc-notifications-test--batch "-nested")
                (zr-erc-notifications-test--batch "-multiline")
                (should (equal consumed '(nil t)))
                (zr-erc-notifications-test--batch "-history")
                (should (zerop (hash-table-count zr-erc-notifications--history-batches)))
                (zr-erc-notifications-test--batch "+multiline" "draft/multiline"))
              (zr-erc-notifications-test--insert
               "other" "me: reused batch" "batch=multiline")
              (should (= (length sent) 2)))))))))

(ert-deftest zr-erc-notifications-history-is-per-connection-and-reset ()
  "Connections isolate batch IDs; reconnect and disable discard history state."
  (zr-erc-notifications-test--with-module
    (zr-erc-notifications-test--with-server
      (let ((first erc-server-process))
        (zr-erc-notifications-test--batch "+history" "chathistory")
        (zr-erc-notifications-test--with-server
          (let ((second erc-server-process))
            (zr-erc-notifications-test--with-conversation "#c"
              (let ((erc--parsed-response
                     (zr-erc-notifications-test--response
                      "other!u@h" "me: hi" "batch=history")))
                (setq erc-server-process first)
                (should (zr-erc-notifications--history-p))
                (setq erc-server-process second)
                (should-not (zr-erc-notifications--history-p))))))
        (run-hook-with-args 'erc-disconnected-hook "me" "host" "reason")
        (should-not zr-erc-notifications--history-batches)
        (dolist (sasl '(nil t))
          (let ((erc-sasl-mode sasl) (erc-networks-mode t) sent)
            (zr-erc-notifications-test--batch "+history" "chathistory")
            (cl-letf (((symbol-function 'erc-server-send)
                       (lambda (line &rest _) (push line sent))))
              (run-hooks 'erc--server-post-connect-hook))
            (should-not zr-erc-notifications--history-batches)
            (should (equal (reverse sent)
                           (if sasl '("CAP REQ :batch")
                             '("CAP REQ :batch" "CAP END"))))))
        (zr-erc-notifications-test--batch "+history" "chathistory")
        (erc-zr-notifications-mode -1)
        (should-not zr-erc-notifications--history-batches)
        (should-not (memq #'zr-erc-notifications--batch
                          (symbol-value (erc-get-hook "BATCH"))))
        (should-not (memq #'zr-erc-notifications--negotiate
                          erc--server-post-connect-hook))))))

(ert-deftest zr-erc-notifications-display-nick-and-body ()
  "Sender, body and tag rules format mentions and queries before escaping."
  (let ((nick "张三-123/onebot")
        (body "[N<&] me: https://example.com/a https://example.com/b"))
    (dolist (target (list "#c" nick))
      (dolist (entry '(((:source sender :regexp "\\`\\(.+\\)-[0-9]+/onebot\\'"
                         :replace-sender "\\1") "张三" "[N<&] ")
                       ((:source body :regexp "\\`\\[\\([^]]+\\)\\] "
                         :replace-sender "\\1" :replace-text "") "N&lt;&amp;" "")
                       ((:source (:tag "+display-name")
                         :replace-sender (lambda (context) (plist-get context :value)))
                        "Tag Name" "[N<&] ")))
        (let (sent)
          (cl-letf (((symbol-function 'notifications-notify)
                     (lambda (&rest options) (setq sent options) 7)))
            (zr-erc-notifications-test--with-module
              (zr-erc-notifications-test--with-conversation target
                (setq-local zr-erc-display-rules
                            (list (car entry)
                                  '(:source (body rendered) :regexp "https?://[^[:space:]]+"
                                    :replace-text "[链接]")
                                  '(:source body :regexp "example" :replace-text "overlap")))
                (erc-zr-display-mode 1)
                (zr-erc-notifications-test--insert
                 nick body "draft/relaymsg=bot;+draft/display-name=Tag\\sName")
                (should (equal (plist-get sent :title)
                               (if (equal target nick) (cadr entry)
                                 (format "%s in %s" (cadr entry) (current-buffer)))))
                (should (equal (plist-get sent :body)
                               (concat (erc-compat--xml-escape-string (nth 2 entry) t)
                                       "me: [链接] [链接]"
                                       (unless (equal target nick) "\n"))))
                (should (string-match-p (regexp-quote body) (buffer-string)))))))))))

(ert-deftest zr-erc-notifications-display-is-local-and-toggleable ()
  "Configured rules apply only in enabled conversations, including empty text."
  (let ((zr-erc-display-rules
         '((:source sender :replace-sender "")
           (:source rendered :replace-text "")))
        sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (setq sent options) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "bot"
          (dolist (enabled '(nil t nil t))
            (erc-zr-display-mode (if enabled 1 -1))
            (erc-notifications-notify "bot" "hello")
            (should (equal (plist-get sent :title) (if enabled "" "bot")))
            (should (equal (plist-get sent :body) (if enabled "" "hello"))))
          (erc-zr-display-mode 1)
          (should (= (cl-count #'zr-erc-display--notification
                               zr-erc-notifications-format-functions) 1))
          (zr-erc-notifications-test--with-conversation "bot"
            (erc-notifications-notify "bot" "hello")
            (should (equal (plist-get sent :title) "bot"))
            (should (equal (plist-get sent :body) "hello"))))))))

(ert-deftest zr-erc-notifications-display-preserves-routing ()
  "Aliases preserve native titles and the original conversation action."
  (dolist (target '("#c" "bot"))
    (dolist (private '(nil t))
      (let ((zr-erc-display-rules
             '((:source sender :replace-sender "Alias<&")))
            sent lookup visited)
        (cl-letf (((symbol-function 'notifications-notify)
                   (lambda (&rest options) (setq sent options) 7))
                  ((symbol-function 'erc-get-buffer)
                   (lambda (nick &rest _) (setq lookup nick) (current-buffer)))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) (setq visited buffer))))
          (zr-erc-notifications-test--with-module
            (zr-erc-notifications-test--with-conversation target
              (erc-zr-display-mode 1)
              (erc-notifications-notify "bot" "hello" private)
              (should (equal (plist-get sent :title)
                             (if (or private (equal target "bot")) "Alias&lt;&amp;"
                               (format "Alias&lt;&amp; in %s" (current-buffer)))))
              (should (equal lookup (and private (not (equal target "bot")) "bot")))
              (funcall (plist-get sent :on-action))
              (should (eq visited (current-buffer))))))))))

(ert-deftest zr-erc-notifications-display-keeps-original-filtering ()
  "Display changes preserve mention detection, own echoes and rule selectors."
  (let ((zr-erc-display-rules
         '((:source sender :replace-sender "Alias")
           (:source rendered :replace-text "me: changed")))
        (zr-erc-notifications-rules
         '((:selector (:sender "^bot$" :body "^me:") :urgency critical)
           (:selector (:sender "^Alias$" :rendered "changed") :notify nil)
           (:selector (:body "muted") :notify nil)))
        sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (erc-zr-display-mode 1)
          (zr-erc-notifications-test--insert "bot" "hello")
          (zr-erc-notifications-test--insert "me" "me: echo")
          (zr-erc-notifications-test--insert "bot" "me: muted")
          (should-not sent)
          (zr-erc-notifications-test--insert "bot" "me: original")
          (should (= (length sent) 1))
          (should (eq (plist-get (car sent) :urgency) 'critical))
          (should (equal (plist-get (car sent) :body) "me: changed")))))))

(ert-deftest zr-erc-notifications-rule-context-and-overrides ()
  "Channel, sender, network, server, body, rendered text and tags can combine."
  (zr-erc-notifications-test--with-conversation "#catcat"
    (let ((erc--parsed-response
           (zr-erc-notifications-test--response
            "张三-123/onebot!u@h" "me: 原文" "draft/relaymsg=bot;+kind=urgent"))
          (zr-erc-notifications-rules
           '((:urgency low :group "General" :replaces-id 30)
             (:selector (:target "^#catcat$" :sender "^张三-123/onebot$"
                         :network "^TestNet$" :server "^irc\\.example$"
                         :body "原文" :rendered "显示内容"
                         :tags (("relaymsg") ("+kind" . "^urgent$")))
              :urgency critical :group "Important" :replaces-id 42)
             (:selector (:sender "^other$") :notify nil))))
      (cl-letf (((symbol-function 'erc-network) (lambda () 'TestNet)))
        (let ((settings (zr-erc-notifications--settings "Displayed name" "显示内容")))
          (should (plist-get settings :notify))
          (should (eq (plist-get settings :urgency) 'critical))
          (should (equal (plist-get settings :group) "Important"))
          (should (= (plist-get settings :replaces-id) 42))
          (should (eq (plist-get (zr-erc-notifications--settings "Displayed name" "other")
                                 :urgency)
                      'low))
          (let ((zr-erc-notifications-rules nil))
            (should (equal (plist-get (zr-erc-notifications--settings "other" "hi") :group)
                           "ERC TestNet #catcat (normal)"))))))))

(ert-deftest zr-erc-notifications-rule-break-and-explicit-nil ()
  (zr-erc-notifications-test--with-conversation "#c"
    (let ((zr-erc-notifications-rules
           '((:notify nil :urgency critical :group "First" :replaces-id 42)
             (:selector (:target "^#other$") :break t)
             (:selector (:target "^#c$") :notify t :urgency nil :group nil
              :replaces-id nil :break t)
             (:notify nil :urgency low))))
      (let ((settings (zr-erc-notifications--settings "other" "hi")))
        (should (plist-get settings :notify))
        (should (eq (plist-get settings :urgency) 'normal))
        (should (equal (plist-get settings :group) "ERC irc.example #c (normal)"))
        (should (plist-member settings :replaces-id))
        (should-not (plist-get settings :replaces-id))))))

(ert-deftest zr-erc-notifications-rule-suppression ()
  (let ((zr-erc-notifications-rules
         '((:selector (:sender "/onebot$" :target "^#c$") :notify nil)))
        sent)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options) (push options sent) 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (zr-erc-notifications-test--insert "张三/onebot" "me: hi" "draft/relaymsg=bot")
          (should-not sent)
          (zr-erc-notifications-test--insert "other" "me: hi")
          (should (= (length sent) 1))
          (setq-local zr-erc-notifications-rules '((:notify nil)))
          (erc-notifications-notify "other" "hi")
          (should (= (length sent) 1)))))))

(ert-deftest zr-erc-notifications-urgency-and-routing-order ()
  "Rules reach desktop and routed backends regardless of mode enable order."
  (dolist (routing-first '(nil t))
    (let ((erc-modules nil)
          (zr-erc-notifications-rules '((:urgency critical)))
          (zr-notify-function (lambda (&rest args) args))
          routed)
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest options) (setq routed options) 7)))
        (unwind-protect
            (progn
              (funcall (if routing-first #'zr-notify-mode #'erc-zr-notifications-mode) 1)
              (funcall (if routing-first #'erc-zr-notifications-mode #'zr-notify-mode) 1)
              (let ((zr-notify-function
                     (lambda (_title _body &rest options) (setq routed options) 7)))
                (zr-erc-notifications-test--with-conversation "#c"
                  (erc-notifications-notify "other" "me: hi")
                  (should (eq (plist-get routed :urgency) 'critical))))
              (zr-notify-mode -1)
              (zr-erc-notifications-test--with-conversation "#c"
                (erc-notifications-notify "other" "me: hi")
                (should (eq (plist-get routed :urgency) 'critical))))
          (erc-zr-notifications-mode -1)
          (zr-notify-mode -1))))))

(ert-deftest zr-erc-notifications-android-direct-and-routed ()
  "Android gets conversation groups through either ERC's direct or routed API."
  (dolist (direct '(nil t))
    (let ((system-type 'android)
          (zr-notify-function nil)
          (zr-erc-notifications-rules '((:urgency critical)))
          seen)
      (cl-letf (((symbol-value 'features)
                 (if direct (cons 'android features) (remq 'android features)))
                ((symbol-function 'android-notifications-notify)
                 (lambda (&rest options) (setq seen options) 7)))
        (zr-erc-notifications-test--with-module
          (unwind-protect
              (progn
                (unless direct (zr-notify-mode 1))
                (zr-erc-notifications-test--with-conversation "#c"
                  (setq-local zr-erc-display-rules
                              '((:source sender :replace-sender "other in Alias")
                                (:source rendered :replace-text "显示正文")))
                  (erc-zr-display-mode 1)
                  (erc-notifications-notify "other" "hi")
                  (should (equal (plist-get seen :title)
                                 (format "other in Alias in %s" (current-buffer))))
                  (should (equal (plist-get seen :body) "显示正文"))
                  (should (eq (plist-get seen :urgency) 'critical))
                  (should (equal (plist-get seen :group) "ERC irc.example #c (critical)"))
                  (setq-local zr-erc-notifications-rules
                              '((:urgency low :group "Quiet IRC")))
                  (erc-notifications-notify "other" "hi")
                  (should (eq (plist-get seen :urgency) 'low))
                  (should (equal (plist-get seen :group) "Quiet IRC")))
                (android-notifications-notify :title "Other" :body "App"
                                              :urgency 'normal :group "Other")
                (should (equal seen '(:title "Other" :body "App"
                                     :urgency normal :group "Other"))))
            (zr-notify-mode -1)))))))

(ert-deftest zr-erc-notifications-backend-bindings-restored-on-error ()
  "Temporary bindings restore defined and undefined backends after an error."
  (dolist (native '(nil t))
    (let* ((zr-erc-notifications-rules '((:urgency critical :group "ERC alerts")))
           seen
           (notifications (lambda (&rest options) (push options seen) 7))
           (android (and native (lambda (&rest options) (push options seen) 8))))
      (cl-letf (((symbol-function 'notifications-notify) notifications)
                ((symbol-function 'android-notifications-notify) android))
        (zr-erc-notifications-test--with-module
          (should-error
           (zr-erc-notifications--notify
            (lambda (&rest _)
              (notifications-notify :title "ERC" :body "desktop")
              (when native
                (android-notifications-notify :title "ERC" :body "Android"))
              (error "Sending failed"))
            "other" "hello")
           :type 'error)
          (should (eq (symbol-function 'notifications-notify) notifications))
          (should (eq (symbol-function 'android-notifications-notify) android))
          (should (cl-every (lambda (options)
                              (eq (plist-get options :urgency) 'critical))
                            seen))
          (when native
            (should (equal (plist-get (car seen) :group) "ERC alerts")))
          (notifications-notify :title "Other" :body "App")
          (should (equal (car seen) '(:title "Other" :body "App"))))))))

(ert-deftest zr-erc-notifications-android-unavailable-keeps-termux-fallback ()
  "Temporarily binding backends must not make an absent native API available."
  (let ((system-type 'android)
        (zr-notify-function nil)
        (zr-erc-notifications-rules '((:urgency critical)))
        seen)
    (cl-letf (((symbol-value 'features) (remq 'android features))
              ((symbol-function 'android-notifications-notify) nil)
              ((symbol-function 'zr-termux-notify)
               (lambda (&rest args) (setq seen args) "termux-id")))
      (zr-erc-notifications-test--with-module
        (unwind-protect
            (progn
              (zr-notify-mode 1)
              (zr-erc-notifications-test--with-conversation "#c"
                (setq-local zr-erc-display-rules
                            '((:source sender :replace-sender "Alias")
                              (:source rendered :replace-text "显示正文")))
                (erc-zr-display-mode 1)
                (erc-notifications-notify "other" "hello")
                (should (equal (car seen) (format "Alias in %s" (current-buffer))))
                (should (equal (cadr seen) "显示正文"))
                (should (eq (plist-get (cddr seen) :urgency) 'critical))
                (should-not (plist-member (cddr seen) :actions))
                (should (equal zr-erc-notifications--last-id "termux-id"))
                (should-not (fboundp 'android-notifications-notify))))
          (zr-notify-mode -1))))))

(ert-deftest zr-erc-notifications-nested-sends-use-inner-settings ()
  "A notification arriving during another send uses its own conversation rules."
  (let ((zr-erc-notifications-rules
         '((:urgency critical)
           (:selector (:target "^#inner$") :urgency low)))
        (next-id 0)
        seen)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options)
                 (push options seen)
                 (when (equal (plist-get options :body) "outer")
                   (zr-erc-notifications-test--with-conversation "#inner"
                     (erc-notifications-notify "other" "inner")))
                 (cl-incf next-id))))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#outer"
          (erc-notifications-notify "other" "outer")
          (should (equal (mapcar (lambda (options) (plist-get options :urgency))
                                (reverse seen))
                         '(critical low))))))))

(ert-deftest zr-erc-notifications-nested-sends-format-nick-once ()
  "An inner alias resembling the outer nickname is not replaced again."
  (let ((zr-erc-display-rules '((:source sender :replace-sender "Outer")))
        seen)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options)
                 (push options seen)
                 (when (equal (plist-get options :body) "outer")
                   (zr-erc-notifications-test--with-conversation "#inner"
                     (setq-local zr-erc-display-rules
                                 '((:source sender :replace-sender "bot in Alias")))
                     (erc-zr-display-mode 1)
                     (erc-notifications-notify "other" "inner")
                     (should (equal (plist-get (car seen) :title)
                                    (format "bot in Alias in %s" (current-buffer))))))
                 7)))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#outer"
          (erc-zr-display-mode 1)
          (erc-notifications-notify "bot" "outer")
          (should (equal (plist-get (cadr seen) :title)
                         (format "Outer in %s" (current-buffer))))
          (should-not zr-erc-notifications--nick))))))

(ert-deftest zr-erc-notifications-replacement-per-conversation ()
  "Channels retain separate IDs; native ERC's global ID is left alone."
  (let ((erc-notifications-last-notification 900)
        (next-id 0)
        replacements)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options)
                 (push (plist-get options :replaces-id) replacements)
                 (cl-incf next-id))))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#one"
          (erc-notifications-notify "other" "first")
          (should (= zr-erc-notifications--last-id 1))
          (zr-erc-notifications-test--with-conversation "#two"
            (erc-notifications-notify "other" "first")
            (erc-notifications-notify "other" "second")
            (should (= zr-erc-notifications--last-id 3)))
          (erc-notifications-notify "another" "second")
          (should (= zr-erc-notifications--last-id 4)))
        (should (equal (reverse replacements) '(nil nil 2 1)))
        (should (= erc-notifications-last-notification 900))))))

(ert-deftest zr-erc-notifications-custom-replacement-preserves-default ()
  "An explicit nil or ID bypasses and preserves the default conversation ID."
  (let ((next-id 0) replacements)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options)
                 (push (plist-get options :replaces-id) replacements)
                 (cl-incf next-id))))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (erc-notifications-notify "other" "first")
          (dolist (custom '(42 nil))
            (let ((zr-erc-notifications-rules (list (list :replaces-id custom))))
              (erc-notifications-notify "other" "custom")
              (should (= zr-erc-notifications--last-id 1))))
          (erc-notifications-notify "other" "default again")
          (should (= zr-erc-notifications--last-id 4))
          (should (equal (reverse replacements) '(nil 42 nil 1))))))))

(ert-deftest zr-erc-notifications-replacement-backend-results ()
  "String IDs work; boolean OSC success and backend failure are not cached."
  (let ((results '(t nil "termux-id" t nil "termux-id")) replacements)
    (cl-letf (((symbol-function 'notifications-notify)
               (lambda (&rest options)
                 (push (plist-get options :replaces-id) replacements)
                 (pop results))))
      (zr-erc-notifications-test--with-module
        (zr-erc-notifications-test--with-conversation "#c"
          (dotimes (_ 6) (erc-notifications-notify "other" "hi"))
          (should (equal zr-erc-notifications--last-id "termux-id"))
          (should (equal (reverse replacements)
                         '(nil nil nil "termux-id" "termux-id" "termux-id"))))))))

(provide 'zr-erc-notifications-test)
;;; zr-erc-notifications-test.el ends here
