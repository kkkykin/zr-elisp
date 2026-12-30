;;; zr-erc-views-test.el --- ERC message view tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'erc-fill)
(require 'zr-erc-views)

(defmacro zr-erc-views-test--with-module (&rest body)
  "Enable collection for BODY and clean up its records and views."
  (declare (indent 0) (debug t))
  `(let ((erc-modules nil)
         (zr-erc-views-rules nil)
         (zr-erc-views-limit 500)
         (speedbar-initial-expansion-mode-alist
          (copy-tree speedbar-initial-expansion-mode-alist)))
     (unwind-protect
         (progn (erc-zr-views-mode 1) ,@body)
       (erc-zr-views-mode -1)
       (when-let* ((buffer (get-buffer "*ERC Views*"))) (kill-buffer buffer)))))

(defmacro zr-erc-views-test--with-conversation (target &rest body)
  "Exercise the real offline ERC insertion pipeline for TARGET in BODY."
  (declare (indent 1) (debug t))
  `(let ((erc-modules nil)
         (erc-fill-mode t)
         (erc-insert-modify-hook '(erc-fill)))
     (with-temp-buffer
       (erc-mode)
       (setq erc-server-current-nick "me"
             erc-session-server "irc.example"
             erc--target (erc--target-from-string ,target)
             erc-default-recipients (list ,target))
       (erc--initialize-markers nil nil)
       ,@body)))

(defun zr-erc-views-test--insert (nick body &optional tags command)
  "Insert NICK's BODY, TAGS and COMMAND through ERC and return its record."
  (let* ((command (or command "PRIVMSG"))
         (target (if (erc-query-buffer-p) "me" (erc-target)))
         (parsed (make-erc-response
                  :sender (concat nick "!u@h") :command command
                  :command-args (list target body) :contents body
                  :unparsed (concat (and tags (concat "@" tags " "))
                                    ":" nick "!u@h " command " " target " :" body)))
         (erc--parsed-response parsed)
         (erc--msg-prop-overrides
          `((erc--msg . ,(intern command)) (erc--spkr . ,nick)
            (erc--pfx . erc--pfx-skip-spkr-fwd))))
    (erc-display-message parsed nil (current-buffer)
                         (concat "<" (propertize nick 'erc--speaker nick) "> " body))
    (car zr-erc-views--messages)))

(ert-deftest zr-erc-views-load-is-inert-and-independent ()
  (let ((form
         '(progn
            (require 'cl-lib)
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (&rest _) (error "Unexpected timer")))
                      ((symbol-function 'make-network-process)
                       (lambda (&rest _) (error "Unexpected connection"))))
              (require 'zr-erc-views))
            (when (or erc-zr-views-mode erc-match-mode
                      (get-buffer "*ERC Views*")
                      (assoc "ERC Mentions" speedbar-initial-expansion-mode-alist)
                      (featurep 'zr-erc-notifications))
              (error "Loading enabled a module or view")))))
    (with-temp-buffer
      (should (zerop (call-process invocation-name nil t nil "-Q" "--batch"
                                   "-L" (expand-file-name "erc")
                                   "--eval" (prin1-to-string form)))))))

(ert-deftest zr-erc-views-four-views-and-live-rule-changes ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((first (zr-erc-views-test--insert "alice" "me: hello"))
             (second (zr-erc-views-test--insert "张三-123/onebot" "普通消息"
                                                 "draft/relaymsg=bridge;+kind=urgent"))
             (own (zr-erc-views-test--insert "ME" "me: own echo")))
        (setq zr-erc-views--channel (current-buffer)
              zr-erc-views-rules
              '((:selector (:sender "^alice$" :target "^#one$"))
                (:selector (:sender "^张三-123/onebot$"
                            :tags (("relaymsg") ("+kind" . "^urgent$"))))))
        (should (equal (zr-erc-views--selected 'mentions) (list first)))
        (should (equal (zr-erc-views--selected 'notifications) (list first second)))
        (should (equal (zr-erc-views--selected 'rules) (list first second)))
        (should (equal (zr-erc-views--selected 'channel) (list first second own)))
        (setq zr-erc-views-rules '((:selector (:body "own echo"))))
        (should (equal (zr-erc-views--selected 'rules) (list own)))
        (setq zr-erc-views-rules nil)
        (should-not (zr-erc-views--selected 'rules))))))

(ert-deftest zr-erc-views-selectors-and-exclusions ()
  (let ((zr-erc-views-rules
         '((:selector (:target "^#a$" :sender "^alice$" :network "^Test$"
                       :server "^irc\\.example$" :body "urgent"
                       :rendered "ALIAS" :tags (("+kind" . "^alarm$"))))
           (:selector (:sender "^bot$") :include t)
           (:selector (:body "ignore") :include nil :break t)
           (:selector (:body "ignore") :include t))))
    (should (zr-erc-views--rules-p '(:target "#a" :sender "alice" :network "Test"
                                   :server "irc.example" :body "urgent"
                                   :rendered "<ALIAS> urgent"
                                   :tags (("+kind" . "alarm")))))
    (should-not (zr-erc-views--rules-p '(:target "#a" :sender "alice" :network "Else")))
    (should-not (zr-erc-views--rules-p '(:sender "bot" :body "ignore")))
    (should (zr-erc-views--rules-p '(:sender "bot" :body "hello")))))

(ert-deftest zr-erc-views-channel-isolates-connections-and-keeps-notices ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#same"
      (let ((chosen (current-buffer))
            (first (zr-erc-views-test--insert "alice" "one")))
        (zr-erc-views-test--with-conversation "#same"
          (setq erc-session-server "other.example")
          (let ((notice (zr-erc-views-test--insert "bot" "two" nil "NOTICE")))
            (setq zr-erc-views--channel chosen)
            (should (equal (zr-erc-views--selected 'channel) (list first)))
            (setq zr-erc-views--channel (current-buffer))
            (should (equal (zr-erc-views--selected 'channel) (list notice)))))))))

(ert-deftest zr-erc-views-local-sends-and-control-messages ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (setq zr-erc-views--channel (current-buffer))
      (let ((inhibit-read-only t)) (erc-display-msg "my draft"))
      (let ((own (car zr-erc-views--messages)))
        (should (equal (zr-erc-views--message-body own) "my draft"))
        (should (plist-get (zr-erc-views--message-context own) :own))
        (should-not (zr-erc-views--selected 'notifications))
        (zr-erc-views-test--insert "alice" "joined" nil "JOIN")
        (should (equal (zr-erc-views--selected 'channel) (list own)))))))

(ert-deftest zr-erc-views-actions-retain-multiline-bodies ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((message (zr-erc-views-test--insert "alice" "\1ACTION waves\n你好\1")))
        (should (string-search "* waves\n你好" (zr-erc-views--label message))))
      (let ((inhibit-read-only t)) (erc--send-action-display "waves"))
      (let ((message (car zr-erc-views--messages)))
        (should (plist-get (zr-erc-views--message-context message) :own))
        (should (string-search "* waves" (zr-erc-views--label message)))
        (should-not (zr-erc-views--message-notification message))))))

(ert-deftest zr-erc-views-predicates-use-original-body-and-source-buffer ()
  (zr-erc-views-test--with-module
    (let ((zr-erc-views-notification-functions '(zr-erc-views-private-p))
          (zr-erc-views-mention-functions
           (list (lambda (context)
                   (should (derived-mode-p 'erc-mode))
                   (string-match-p "custom" (plist-get context :body))))))
      (zr-erc-views-test--with-conversation "#one"
        (let ((message (zr-erc-views-test--insert "alice" "custom")))
          (should (zr-erc-views--message-mention message))
          (should-not (zr-erc-views--message-notification message))))
      (zr-erc-views-test--with-conversation "alice"
        (let ((message (zr-erc-views-test--insert "alice" "hello")))
          (should-not (zr-erc-views--message-mention message))
          (should (zr-erc-views--message-notification message)))))))

(ert-deftest zr-erc-views-ordinary-and-speedbar-share-text-and-jump ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((source (current-buffer))
             (message (zr-erc-views-test--insert "alice" "me: \2第一行\2\n第二行"))
             normal)
        (with-temp-buffer
          (zr-erc-views-mode)
          (zr-erc-views--render 'mentions)
          (setq normal (buffer-substring-no-properties (point-min) (point-max)))
          (goto-char (text-property-any (point-min) (point-max)
                                        'zr-erc-views-message message))
          (should (eq (get-text-property (point) 'face) 'bold))
          (search-forward "第一行")
          (should (memq 'erc-bold-face (get-text-property (match-beginning 0) 'face)))
          (save-window-excursion
            (zr-erc-views-visit)
            (should (eq (current-buffer) source))
            (should (= (point) (zr-erc-views--message-marker message)))))
        (with-temp-buffer
          (speedbar-mode)
          (zr-erc-views--render 'mentions t)
          (should (equal normal (buffer-substring-no-properties (point-min) (point-max))))
          (goto-char (text-property-any (point-min) (point-max)
                                        'zr-erc-views-message message))
          (should (eq (get-text-property (point) 'speedbar-token) message))
          (should (eq (get-text-property (point) 'speedbar-function)
                      #'zr-erc-views--speedbar-button)))))))

(ert-deftest zr-erc-views-expired-originals-do-not-jump-to-another-message ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((first (zr-erc-views-test--insert "alice" "me: first")))
        (let ((second (zr-erc-views-test--insert "bob" "me: second"))
              (inhibit-read-only t))
          (delete-region (point-min) (zr-erc-views--message-marker second))
          (should-error (zr-erc-views--visit first) :type 'user-error)
          (should (= (length (zr-erc-views--selected 'mentions)) 2)))))
    (should-error (zr-erc-views--visit (car zr-erc-views--messages)) :type 'user-error)))

(ert-deftest zr-erc-views-bounded-history-and-disable-release-markers ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((zr-erc-views-limit 1)
             (first (zr-erc-views-test--insert "alice" "first"))
             (second (zr-erc-views-test--insert "bob" "second")))
        (should (= (length zr-erc-views--messages) 1))
        (should-not (marker-buffer (zr-erc-views--message-marker first)))
        (erc-zr-views-mode -1)
        (should-not (marker-buffer (zr-erc-views--message-marker second)))
        (should-not zr-erc-views--timer)
        (should-not (memq #'zr-erc-views--remember erc-insert-post-hook))
        (should-not (assoc "ERC Mentions" speedbar-initial-expansion-mode-alist))
        (erc-zr-views-mode 1)
        (let ((zr-erc-views-limit 0))
          (zr-erc-views-test--insert "alice" "discarded")
          (should-not zr-erc-views--messages))))))

(ert-deftest zr-erc-views-single-buffer-switching-and-rule-refresh ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (zr-erc-views-test--insert "alice" "me: hello")
        (let ((buffer (zr-erc-views 'mentions)))
          (goto-char (point-min))
          (call-interactively (key-binding (kbd "n")))
          (should (= (line-number-at-pos) 2))
          (call-interactively (key-binding (kbd "p")))
          (should (= (point) (point-min)))
          (should (eq zr-erc-views--view 'mentions))
          (call-interactively (key-binding (kbd "N")))
          (should (eq (current-buffer) buffer))
          (should (eq zr-erc-views--view 'notifications))
          (zr-erc-views-rules)
          (should (string-search "No messages." (buffer-string)))
          (setq zr-erc-views-rules '((:selector (:sender "^alice$"))))
          (zr-erc-views-refresh)
          (should (string-search "me: hello" (buffer-string)))
          (should (eq (current-buffer) buffer)))))))

(ert-deftest zr-erc-views-refresh-preserves-offset-after-pruning ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((zr-erc-views-limit 2)
             (_first (zr-erc-views-test--insert "alice" "me: first"))
             (second (zr-erc-views-test--insert "bob" "me: second\ncontinued"))
             (source (current-buffer)))
        (with-temp-buffer
          (zr-erc-views-mode)
          (zr-erc-views--render 'mentions)
          (goto-char (point-min))
          (search-forward "continued")
          (let ((offset (nth 2 (zr-erc-views--anchor (point)))))
            (with-current-buffer source (zr-erc-views-test--insert "carol" "me: third"))
            (zr-erc-views--render 'mentions)
            (should (eq (get-text-property (point) 'zr-erc-views-message) second))
            (should (= (nth 2 (zr-erc-views--anchor (point))) offset)))
          (goto-char (point-max))
          (with-current-buffer source (zr-erc-views-test--insert "dave" "me: fourth"))
          (zr-erc-views--render 'mentions)
          (should (= (point) (point-max))))))))

(ert-deftest zr-erc-views-native-speedbar-window-and-view-switching ()
  (require 'erc-speedbar)
  (save-window-excursion
    (let ((speedbar-prefer-window t)
          (speedbar-verbosity-level 0))
      (unwind-protect
          (zr-erc-views-test--with-module
            (zr-erc-views-test--with-conversation "#one"
              (setq erc-channel-users (make-hash-table :test #'equal)
                    erc-channel-topic "")
              (let ((source (current-buffer)))
                (zr-erc-views-test--insert "alice" "me: hello")
                (zr-erc-views-speedbar)
                (should (eq (current-buffer) speedbar-buffer))
                (should (eq (key-binding (kbd "RET")) #'zr-erc-views-visit))
                (should (string-search "me: hello" (buffer-string)))
                (goto-char (point-min))
                (call-interactively (key-binding (kbd "n")))
                (should (= (line-number-at-pos) 2))
                (call-interactively (key-binding (kbd "p")))
                (should (= (point) (point-min)))
                (should (eq (zr-erc-views--speedbar-view) 'mentions))
                (search-forward "me: hello")
                (backward-char)
                (speedbar-do-function-pointer)
                (should (eq (current-buffer) source))
                (should (eq (get-text-property (point) 'zr-erc-views-id)
                            (zr-erc-views--message-id (car zr-erc-views--messages))))
                (speedbar-get-focus)
                (call-interactively (key-binding (kbd "N")))
                (should (equal speedbar-initial-expansion-list-name "ERC Notifications"))
                (zr-erc-views-rules)
                (should (string-search "No messages." (buffer-string)))
                (setq zr-erc-views-rules '((:selector (:sender "^alice$"))))
                (zr-erc-views-refresh)
                (should (string-search "me: hello" (buffer-string)))
                ;; Native ERC localized support must not replace the stream.
                (with-current-buffer source (speedbar-update-contents))
                (with-current-buffer speedbar-buffer
                  (should (string-search "me: hello" (buffer-string))))
                (speedbar-change-initial-expansion-list "buffers")
                (with-current-buffer speedbar-buffer (should truncate-lines)))))
        (speedbar-window-mode -1)))))

(ert-deftest zr-erc-views-history-batches-and-interleaved-live-messages ()
  (zr-erc-views-test--with-module
    (with-temp-buffer
      (let ((erc-modules nil)) (erc-mode))
      (setq erc-server-current-nick "me"
            erc-session-server "irc.example"
            erc-server-process
            (make-pipe-process :name "views-test" :buffer (current-buffer)
                               :noquery t :sentinel #'ignore :filter #'ignore))
      (unwind-protect
          (progn
            (zr-erc-views--setup)
            (dolist (args '(("+history" "chathistory") ("+child" "draft/multiline")))
              (erc-call-hooks
               erc-server-process
               (make-erc-response
                :command "BATCH" :sender "irc.example" :command-args args
                :unparsed (concat (and (equal (car args) "+child") "@batch=history ")
                                  ":irc.example BATCH " (string-join args " ")))))
            (let ((server-process erc-server-process))
              (zr-erc-views-test--with-conversation "#one"
                (setq erc-server-process server-process)
                (let ((history (zr-erc-views-test--insert "alice" "me: history" "batch=child"))
                      (live (zr-erc-views-test--insert "bob" "me: live")))
                  (should-not (zr-erc-views--message-mention history))
                  (should-not (zr-erc-views--message-notification history))
                  (should (equal (zr-erc-views--selected 'mentions) (list live)))
                  (setq zr-erc-views--channel (current-buffer))
                  (should (= (length (zr-erc-views--selected 'channel)) 2)))))
            (run-hook-with-args 'erc-disconnected-hook "test")
            (should-not zr-erc-views--batches))
        (delete-process erc-server-process)))))

(provide 'zr-erc-views-test)
;;; zr-erc-views-test.el ends here
