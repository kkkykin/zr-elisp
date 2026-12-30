;;; zr-erc-views-test.el --- ERC message view tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'erc-fill)
(require 'zr-erc-views)
(require 'zr-erc-display)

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
                      (featurep 'zr-erc-notifications) (featurep 'zr-erc-display))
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
             (next (zr-erc-views-test--insert "bob" "me: 下一条"))
             normal)
        (with-temp-buffer
          (zr-erc-views-mode)
          (zr-erc-views--render 'mentions)
          (setq normal (buffer-substring-no-properties (point-min) (point-max)))
          (goto-char (text-property-any (point-min) (point-max)
                                        'zr-erc-views-message next))
          (should (equal (buffer-substring-no-properties (- (point) 4) (point))
                         "第二行\n"))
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

(ert-deftest zr-erc-views-display-rules-preserve-original-selection ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((zr-erc-display-rules
             '((:selector (:sender "^bot$" :target "^#one$"
                           :tags (("+kind" . "^urgent$")))
                :source rendered :regexp "^<bot>" :replace-sender "Alias")
               (:source body :regexp "me:" :replace-text "")
               (:source body :regexp "\\[same\\]" :replace-text "[shown]")
               (:source rendered :regexp "same" :replace-text "overlap")
               (:source body :regexp "stop" :replace-text "done" :break t)
               (:source body :regexp "tail" :replace-text "wrong")))
            (zr-erc-views-rules '((:selector (:sender "^bot$" :body "^me:")))))
        (erc-zr-display-mode 1)
        (let* ((message (zr-erc-views-test--insert
                         "bot" "me: [same] and [same] stop tail" "+kind=urgent"))
               (label (zr-erc-views--label message))
               (original (buffer-string)))
          (should (string-search "<Alias>\n [shown] and [shown] done tail" label))
          (should-not (string-search "overlap" label))
          (should (equal (zr-erc-views--selected 'mentions) (list message)))
          (should (equal (zr-erc-views--selected 'rules) (list message)))
          (should (equal (plist-get (zr-erc-views--message-context message) :sender) "bot"))
          (with-temp-buffer
            (zr-erc-views-mode)
            (zr-erc-views--render 'mentions)
            (should (string-search "<Alias>" (buffer-string))))
          (with-temp-buffer
            (speedbar-mode)
            (zr-erc-views--render 'mentions t)
            (should (string-search "[shown] and [shown]" (buffer-string))))
          (should (equal (buffer-string) original)))))))

(ert-deftest zr-erc-views-display-refresh-is-local-and-toggleable ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let* ((source (current-buffer))
               (message (zr-erc-views-test--insert "bot" "me: original"))
               (view (zr-erc-views 'mentions)))
          (with-current-buffer source
            (setq-local zr-erc-display-rules
                        '((:source sender :replace-sender "First")
                          (:source body :replace-text "formatted")))
            (erc-zr-display-mode 1))
          (should (string-search "<First>\nformatted" (buffer-string)))
          (with-current-buffer source
            (setq-local zr-erc-display-rules
                        '((:source sender :replace-sender "Second")
                          (:source body :replace-text "")))
            (zr-erc-display-refresh))
          (should (string-suffix-p "<Second>\n" (buffer-string)))
          (with-current-buffer source (erc-zr-display-mode -1))
          (should (string-search "<bot>\nme: original" (buffer-string)))
          (should (eq (current-buffer) view))
          (zr-erc-views-test--with-conversation "#two"
            (setq-local zr-erc-display-rules '((:source sender :replace-sender "Unused")))
            (let ((other (zr-erc-views-test--insert "bot" "me: other")))
              (should (string-search "<bot>" (zr-erc-views--label other)))))
          (should (zr-erc-views--message-mention message)))))))

(ert-deftest zr-erc-views-display-rendered-matches-project-through-filling ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((erc-fill-column 22)
            (zr-erc-display-rules
             '((:source rendered :regexp "\\[one\\]" :replace-text "[ONE]")
               (:source body :regexp "\\[two\\]" :replace-text "[TWO]"))))
        ;; A trailing timestamp must not become part of the projected body.
        (add-hook 'erc-insert-modify-hook
                  (lambda ()
                    (goto-char (1- (point-max)))
                    (insert (propertize " 12:34" 'field 'erc-timestamp)))
                  75 t)
        (erc-zr-display-mode 1)
        (let* ((body "me: [one] words that wrap [two]\nexplicit newline\n")
               (message (zr-erc-views-test--insert "bot" body))
               (context (zr-erc-views--message-context message))
               (label (zr-erc-views--label message)))
          (should (string-search "\n" (plist-get context :rendered-body)))
          (should-not (string-search "12:34" (plist-get context :rendered-body)))
          (should (string-search "me: [ONE] words that wrap [TWO]\nexplicit newline\n" label))
          (should (equal (zr-erc-views--message-body message) body)))))))

(ert-deftest zr-erc-views-narrow-windows-wrap-and-resize-without-filling ()
  (save-window-excursion
    (let ((truncate-partial-width-windows t))
      (zr-erc-views-test--with-module
        (zr-erc-views-test--with-conversation "#one"
          (let* ((body (concat "me: " (make-string 90 ?x) "\n显式换行"))
                 (message (zr-erc-views-test--insert "bot" body))
                 (window (split-window (selected-window) 28 'right)))
            (dolist (frontend '(ordinary speedbar))
              (with-temp-buffer
                (if (eq frontend 'ordinary)
                    (progn (zr-erc-views-mode) (zr-erc-views--render 'mentions))
                  (speedbar-mode)
                  (let ((speedbar-buffer (current-buffer))
                        (speedbar-initial-expansion-list-name "ERC Mentions"))
                    (zr-erc-views--speedbar-sync)))
                (set-window-buffer window (current-buffer))
                (with-selected-window window
                  (goto-char (point-min))
                  (search-forward "me: ")
                  (beginning-of-line)
                  (let ((start (point)) (end (line-end-position))
                        (text (buffer-string)))
                    (vertical-motion 1 window)
                    (should (< start (point) end))
                    (should (eq (get-text-property (point) 'zr-erc-views-message) message))
                    (let ((narrow-end (point)))
                      (window-resize window 6 t)
                      (goto-char start)
                      (vertical-motion 1 window)
                      (should (> (point) narrow-end))
                      (window-resize window -6 t))
                    (should (equal (buffer-string) text))
                    (should (string-search body (buffer-substring-no-properties
                                                (point-min) (point-max))))))
                (when (eq frontend 'speedbar)
                  (let ((speedbar-buffer (current-buffer))
                        (speedbar-initial-expansion-list-name "buffers"))
                    (zr-erc-views--speedbar-sync))
                  (should truncate-partial-width-windows))))))))))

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

(ert-deftest zr-erc-views-default-view-and-explicit-selection ()
  (save-window-excursion
    (let ((speedbar-prefer-window t)
          (speedbar-verbosity-level 0))
      (unwind-protect
          (zr-erc-views-test--with-module
            (zr-erc-views-test--with-conversation "#one"
              (zr-erc-views-test--insert "bot" "me: hello")
              (setq zr-erc-views-rules '((:selector (:sender "^bot$"))))
              (let ((buffer (zr-erc-views)))
                (should (eq zr-erc-views--view 'rules))
                (should (string-search "me: hello" (buffer-string)))
                (zr-erc-views-speedbar)
                (should (eq (zr-erc-views--speedbar-view) 'rules))
                (let ((zr-erc-views-default-view 'notifications))
                  (zr-erc-views)
                  (should (eq (current-buffer) buffer))
                  (should (eq zr-erc-views--view 'notifications))
                  (zr-erc-views-speedbar)
                  (should (eq (zr-erc-views--speedbar-view) 'notifications))
                  (zr-erc-views-speedbar 'mentions)
                  (should (eq (zr-erc-views--speedbar-view) 'mentions))
                  (zr-erc-views 'mentions)
                  (should (eq zr-erc-views--view 'mentions))))))
        (speedbar-window-mode -1)))))

(ert-deftest zr-erc-views-body-limit-preserves-full-message-and-formatting ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let* ((body (concat "me: \2中文\2 " (make-string 340 ?x) "\nimportant-tail"))
               (zr-erc-views-rules '((:selector (:body "important-tail"))))
               (zr-erc-display-rules
                '((:source sender :replace-sender "Alias")
                  (:source body :regexp "important-tail" :replace-text "shown-tail"))))
          (erc-zr-display-mode 1)
          (let* ((message (zr-erc-views-test--insert "bot" body))
                 (source (current-buffer))
                 (original (buffer-string)))
            (dolist (limit '(300 12 1 0 nil))
              (let ((zr-erc-views-message-max-length limit)
                    (expected (pcase limit
                                (300 (concat "me: 中文 " (make-string 292 ?x) "…"))
                                (12 "me: 中文 xxxx…")
                                (1 "…") (0 "")
                                (_ (concat "me: 中文 " (make-string 340 ?x) "\nshown-tail")))))
                (dolist (frontend '(ordinary speedbar))
                  (with-temp-buffer
                    (if (eq frontend 'ordinary) (zr-erc-views-mode) (speedbar-mode))
                    (zr-erc-views--render 'rules (eq frontend 'speedbar))
                    (let* ((start (text-property-any (point-min) (point-max)
                                                    'zr-erc-views-message message))
                           (end (1- (next-single-property-change
                                     start 'zr-erc-views-message nil (point-max)))))
                      (goto-char start)
                      (should (search-forward "<Alias>" (line-end-position) t))
                      (if (string-empty-p expected)
                          (should (= (point) end))
                        (forward-line)
                        (should (equal (buffer-substring-no-properties (point) end) expected)))
                      (when (or (null limit) (> limit 6))
                        (search-forward "中文" end t)
                        (should (memq 'erc-bold-face
                                      (get-text-property (match-beginning 0) 'face))))
                      (if (eq frontend 'speedbar)
                          (should (eq (get-text-property start 'speedbar-token) message))
                        (goto-char start)
                        (zr-erc-views-visit)
                        (should (eq (current-buffer) source))
                        (should (= (point) (zr-erc-views--message-marker message)))))))))
            (should (equal (zr-erc-views--message-body message) body))
            (should (equal (zr-erc-views--selected 'rules) (list message)))
            (should (equal (zr-erc-views--selected 'mentions) (list message)))
            (should (equal (buffer-string) original))))))))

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
                (zr-erc-views-speedbar 'mentions)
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
                (with-current-buffer source
                  (setq-local zr-erc-display-rules
                              '((:source sender :replace-sender "Alias")
                                (:source body :replace-text "view body")))
                  (erc-zr-display-mode 1))
                (should (string-search "<Alias>\nview body" (buffer-string)))
                (with-current-buffer source (erc-zr-display-mode -1))
                (should (string-search "<alice>\nme: hello" (buffer-string)))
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
