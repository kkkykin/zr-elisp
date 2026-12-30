;;; zr-erc-views-test.el --- ERC message view tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'erc-fill)
(require 'zr-erc-views)
(require 'zr-erc-display)
(require 'zr-erc-reply)
(require 'zr-erc-link)

(defvar zr-erc-views-test--process nil)

(defmacro zr-erc-views-test--with-server (&rest body)
  "Run BODY with an isolated live ERC process and server state."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (let ((erc-modules nil) (erc-server-auto-reconnect nil)) (erc-mode))
     (let ((zr-erc-views-test--process
            (make-pipe-process :name "views-send-test" :buffer (current-buffer)
                               :noquery t :sentinel #'ignore :filter #'ignore)))
       (setq erc-server-process zr-erc-views-test--process
             erc-server-current-nick "me" erc-session-server "irc.example"
             erc-server-connected t erc-server-users (make-hash-table :test #'equal))
       (unwind-protect
           (cl-letf (((symbol-function 'erc-server-send-queue) #'ignore)) ,@body)
         (when erc-server-flood-timer (cancel-timer erc-server-flood-timer))
         (when (process-live-p zr-erc-views-test--process)
           (delete-process zr-erc-views-test--process))))))

(defmacro zr-erc-views-test--with-connected-channel (target &rest body)
  "Run BODY in TARGET on the isolated server's live process."
  (declare (indent 1) (debug t))
  `(zr-erc-views-test--with-conversation ,target
     (setq erc-server-process zr-erc-views-test--process erc-server-connected t
           erc-channel-users (make-hash-table :test #'equal))
     ,@body))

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

(defun zr-erc-views-test--await-update ()
  "Wait for the actual coalesced arrival timer, failing if it stalls."
  (let ((deadline (time-add (current-time) 2)))
    (while (and zr-erc-views--timer (time-less-p (current-time) deadline))
      (sleep-for 0.02)))
  (should-not zr-erc-views--timer))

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
                      (featurep 'zr-erc-notifications) (featurep 'zr-erc-display)
                      (featurep 'zr-erc-link))
              (error "Loading enabled a module or view")))))
    (with-temp-buffer
      (should (zerop (call-process invocation-name nil t nil "-Q" "--batch"
                                   "-L" (expand-file-name "erc")
                                   "--eval" (prin1-to-string form)))))))

(ert-deftest zr-erc-views-three-views-and-live-rule-changes ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((first (zr-erc-views-test--insert "alice" "me: hello"))
             (second (zr-erc-views-test--insert "张三-123/onebot" "普通消息"
                                                 "draft/relaymsg=bridge;+kind=urgent"))
             (own (zr-erc-views-test--insert "ME" "me: own echo")))
        (setq zr-erc-views-rules
              '((:selector (:sender "^alice$" :target "^#one$"))
                (:selector (:sender "^张三-123/onebot$"
                            :tags (("relaymsg") ("+kind" . "^urgent$"))))))
        (should (equal (zr-erc-views--selected 'mentions) (list first)))
        (should (equal (zr-erc-views--selected 'notifications) (list first second)))
        (should (equal (zr-erc-views--selected 'rules) (list first second)))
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

(ert-deftest zr-erc-views-rules-isolate-connections-and-keep-notices ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#same"
      (let ((first (zr-erc-views-test--insert "alice" "one")))
        (zr-erc-views-test--with-conversation "#same"
          (setq erc-session-server "other.example")
          (let ((notice (zr-erc-views-test--insert "bot" "two" nil "NOTICE")))
            (setq zr-erc-views-rules '((:selector (:server "^irc\\.example$" :target "^#same$"))))
            (should (equal (zr-erc-views--selected 'rules) (list first)))
            (setq zr-erc-views-rules '((:selector (:server "^other\\.example$" :target "^#same$"))))
            (should (equal (zr-erc-views--selected 'rules) (list notice)))))))))

(ert-deftest zr-erc-views-local-sends-and-control-messages ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((inhibit-read-only t)) (erc-display-msg "my draft"))
      (let ((own (car zr-erc-views--messages)))
        (should (equal (zr-erc-views--message-body own) "my draft"))
        (should (plist-get (zr-erc-views--message-context own) :own))
        (should-not (zr-erc-views--selected 'notifications))
        (zr-erc-views-test--insert "alice" "joined" nil "JOIN")
        (should (equal zr-erc-views--messages (list own)))))))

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
          (setq normal
                (buffer-substring-no-properties
                 (point-min)
                 (next-single-property-change
                  (text-property-any (point-min) (point-max) 'zr-erc-views-message next)
                  'zr-erc-views-message nil (point-max))))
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

(ert-deftest zr-erc-views-links-keep-source-actions-through-display ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (unwind-protect
            (progn
              (erc-zr-link-mode 1)
              (zr-erc-views-test--with-connected-channel "#one"
                (let ((source (current-buffer)) calls
                      (erc-button-buttonize-nicks nil)
                      (zr-erc-link-rules
                       '((:type file :headers (("X-Origin" . "one")))
                         (:selector (:sender "^bot$" :target "^#one$")
                          :regexp "forward(\\(#[^)]+\\))" :replace "/join \\1" :type command)
                         (:regexp "project:[[:alpha:]]+" :type org)
                         (:regexp "https://example\\.test/[^[:space:]]+\\.png" :type file)))
                      (zr-erc-display-rules
                       '((:source sender :replace-sender "Alias")
                         (:source body :regexp "https://example\\.test/p\\.png" :replace-text "[image]")
                         (:source body :regexp "forward(#[^)]+)" :replace-text "[forward]")
                         (:source body :regexp "project:ABC" :replace-text "[doc]")
                         (:source body :regexp "https://example\\.test/page" :replace-text "[page]"))))
                  (add-hook 'erc-insert-modify-hook #'erc-button-add-buttons -10 t)
                  (erc-zr-display-mode 1)
                  (cl-letf (((symbol-function 'zr-erc-link--fetch-1)
                             (lambda (item &rest _)
                               (push (list (current-buffer) 'file (plist-get item :target)) calls)))
                            ((symbol-function 'erc-send-input)
                             (lambda (text &rest _) (push (list (current-buffer) 'command text) calls)))
                            ((symbol-function 'org-link-open-from-string)
                             (lambda (text prefix)
                               (should (equal prefix '(4)))
                               (push (list (current-buffer) 'org text) calls)))
                            ((symbol-function 'browse-url-button-open-url)
                             (lambda (url &rest _) (push (list (current-buffer) 'url url) calls))))
                    (let ((message (zr-erc-views-test--insert
                                    "bot" "https://example.test/p.png forward(#other) project:ABC https://example.test/page")))
                      (should-not calls)
                      (dolist (frontend '(ordinary speedbar))
                        (with-temp-buffer
                          (if (eq frontend 'ordinary) (zr-erc-views-mode) (speedbar-mode))
                          (let ((count (length calls)))
                            (zr-erc-views--render 'notifications (eq frontend 'speedbar))
                            (should (= (length calls) count)))
                          (dolist (label '("[image]" "[forward]" "[doc]" "[page]"))
                            (goto-char (point-min))
                            (search-forward label)
                            (backward-char)
                            (should (eq (get-text-property (point) 'zr-erc-views-message) message))
                            (let ((current-prefix-arg '(4)))
                              (if (eq frontend 'ordinary)
                                  (call-interactively (key-binding (kbd "RET")))
                                (speedbar-do-function-pointer))))))
                      (should (= (length calls) 8))
                      (dolist (call calls) (should (eq (car call) source)))
                      (should (= (cl-count (list source 'file "https://example.test/p.png") calls :test #'equal) 2))
                      (should (= (cl-count (list source 'command "/join #other") calls :test #'equal) 2))
                      (should (= (cl-count (list source 'org "project:ABC") calls :test #'equal) 2))
                      (should (= (cl-count (list source 'url "https://example.test/page") calls :test #'equal) 2)))))))
          (erc-zr-link-mode -1))))))

(ert-deftest zr-erc-views-action-links-keep-original-url ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((source (current-buffer)) opened
            (erc-button-buttonize-nicks nil)
            (zr-erc-views-rules '((:selector (:target "^#one$")))))
        (add-hook 'erc-insert-modify-hook #'erc-button-add-buttons -10 t)
        (let ((inhibit-read-only t))
          (erc--send-action-display "shares https://example.test/page"))
        (let ((message (car zr-erc-views--messages)))
          (with-temp-buffer
            (zr-erc-views-mode)
            (zr-erc-views--render 'rules)
            (should (string-search "* shares https://example.test/page" (buffer-string)))
            (goto-char (point-min)) (search-forward "example.test/page") (backward-char)
            (cl-letf (((symbol-function 'browse-url-button-open-url)
                       (lambda (url &rest _) (setq opened (list (current-buffer) url)))))
              (zr-erc-link-open))
            (should (equal opened (list source "https://example.test/page"))))
          (should-not (text-property-not-all 0 (length (zr-erc-views--message-body message))
                                             'zr-erc-views-link nil
                                             (zr-erc-views--message-body message))))))))

(ert-deftest zr-erc-views-link-open-and-file-ranges-use-source-settings ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((source (current-buffer)) calls
              (zr-erc-link-rules '((:regexp "https?://[^[:space:]]+\\.png" :type file)))
              (erc-button-buttonize-nicks nil))
          (unwind-protect
              (progn
                (erc-zr-link-mode 1)
                (setq-local zr-erc-link-http-options '(:timeout 17))
                (add-hook 'erc-insert-modify-hook #'erc-button-add-buttons -10 t)
                (zr-erc-views-test--insert "bot" "https://example.test/a.png https://example.test/b.png tail")
                (cl-letf (((symbol-function 'zr-erc-link--fetch-1)
                           (lambda (item &rest _)
                             (push (list (current-buffer) (plist-get item :target)
                                         (plist-get zr-erc-link-http-options :timeout)) calls))))
                  (dolist (frontend '(ordinary speedbar))
                    (with-temp-buffer
                      (if (eq frontend 'ordinary) (zr-erc-views-mode) (speedbar-mode))
                      (zr-erc-views--render 'notifications (eq frontend 'speedbar))
                      (goto-char (point-min)) (search-forward "tail")
                      (zr-erc-link-open)
                      (should (equal (car calls) (list source "https://example.test/b.png" 17)))
                      (setq calls nil)
                      (zr-erc-link-open (point-min) (point-max))
                      (should (= (length calls) 2))
                      (dolist (call calls) (should (eq (car call) source)))
                      (setq calls nil)
                      (with-current-buffer source (setq-local zr-erc-link-open-callbacks nil))
                      (should-error (zr-erc-link-open) :type 'user-error)
                      (with-current-buffer source
                        (kill-local-variable 'zr-erc-link-open-callbacks))
                      (setq-local zr-erc-link-open-callbacks nil)
                      (should-error (zr-erc-link-open) :type 'user-error)))))
            (erc-zr-link-mode -1)))))))

(ert-deftest zr-erc-views-truncation-does-not-activate-partial-links ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (unwind-protect
          (progn
            (erc-zr-link-mode 1)
            (let ((zr-erc-link-rules '((:regexp "https?://[^[:space:]]+" :type file)))
                  (zr-erc-views-message-max-length 14))
              (zr-erc-views-test--insert "bot" "https://example.test/long.png")
              (dolist (frontend '(ordinary speedbar))
                (with-temp-buffer
                  (if (eq frontend 'ordinary) (zr-erc-views-mode) (speedbar-mode))
                  (zr-erc-views--render 'notifications (eq frontend 'speedbar))
                  (should (string-search "https://examp…" (buffer-string)))
                  (should-not (text-property-not-all (point-min) (point-max) 'erc-callback nil))
                  (goto-char (point-max))
                  (should-error (zr-erc-link-open) :type 'user-error)))))
        (erc-zr-link-mode -1)))))

(ert-deftest zr-erc-views-tag-links-survive-formatting-and-respect-truncation ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((source (current-buffer)) fetched
            (zr-erc-link-rules
             '((:type file :max-age 60 :headers (("X-Tag" . "yes")))
               (:url-tag "+image" :type file)
               (:url-tag "+duplicate" :type file)))
            (zr-erc-display-rules '((:source body :replace-text "Hi"))))
        (unwind-protect
            (progn
              (erc-zr-link-mode 1)
              (erc-zr-display-mode 1)
              (let ((message (zr-erc-views-test--insert
                              "bot" "hello"
                              "+image=https://example.test/tag.png;+duplicate=https://example.test/tag.png")))
                (dolist (frontend '(ordinary speedbar))
                  (with-temp-buffer
                    (if (eq frontend 'ordinary) (zr-erc-views-mode) (speedbar-mode))
                    (zr-erc-views--render 'notifications (eq frontend 'speedbar))
                    (goto-char (point-min)) (search-forward "Hi [file]") (backward-char)
                    (let* ((button (button-at (point)))
                           (item (button-get button 'zr-erc-link-item))
                           (time (plist-get item :time)))
                      (should (eq (get-text-property (point) 'zr-erc-views-message) message))
                      (should (= (length (zr-erc-link--file-buttons (point-min) (point-max))) 1))
                      (should (equal (plist-get (plist-get item :rule) :headers) '(("X-Tag" . "yes"))))
                      (cl-letf (((symbol-function 'zr-erc-link--fetch-1)
                                 (lambda (value &rest _)
                                   (setq fetched (list (current-buffer) (plist-get value :target)
                                                       (plist-get value :time))))))
                        (zr-erc-link-open))
                      (should (equal fetched (list source "https://example.test/tag.png" time))))
                    (let ((zr-erc-views-message-max-length 7))
                      (zr-erc-views--render 'notifications (eq frontend 'speedbar))
                      (should (string-search "Hi [fi…" (buffer-string)))
                      (should-not (text-property-not-all (point-min) (point-max) 'erc-callback nil)))))))
          (erc-zr-link-mode -1))))))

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
          (should (string-search "<Second>\nERC [" (buffer-string)))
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

(ert-deftest zr-erc-views-input-is-editable-and-survives-refresh ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let* ((source (current-buffer))
               (message (zr-erc-views-test--insert "bot" "me: original"))
               (view (zr-erc-views 'mentions)))
          (execute-kbd-macro "npmNrgc")
          (should (equal (zr-erc-views--draft) "npmNrgc"))
          (backward-char 2)
          (with-current-buffer source (zr-erc-views-test--insert "bot" "me: new"))
          (zr-erc-views-refresh)
          (should (equal (zr-erc-views--draft) "npmNrgc"))
          (should (= (- (point) zr-erc-views--input-marker) 5))
          (goto-char (text-property-any (point-min) (point-max)
                                        'zr-erc-views-message message))
          (should-error (insert "changed history") :type 'text-read-only)
          (zr-erc-views-input)
          (should (eq (current-buffer) view))
          (should (= (point) (point-max))))))))

(ert-deftest zr-erc-views-latest-send-confirms-and-freezes-destination ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#one"
          (let ((one (current-buffer))
                (old (zr-erc-views-test--insert "alice" "first")) sent prompt)
            (zr-erc-views-test--with-connected-channel "#two"
              (let ((two (current-buffer)))
                (zr-erc-views-test--insert "bob" "second")
                (goto-char (point-max)) (insert "source two draft")
                (zr-erc-views 'notifications)
                ;; Copied message properties inside input must not select
                ;; that old message or bypass latest-target confirmation.
                (insert (propertize "view draft" 'zr-erc-views-message old))
                (backward-char)
                (cl-letf (((symbol-function 'y-or-n-p)
                           (lambda (question)
                             (setq prompt question)
                             (with-current-buffer one
                               (zr-erc-views-test--insert "alice" "intervening arrival"))
                             (zr-erc-views-refresh)
                             t))
                          ((symbol-function 'erc-server-send)
                           (lambda (line &rest _) (push (list (current-buffer) line) sent))))
                  (should (zr-erc-views-send)))
                (should (string-search "irc.example #two" prompt))
                (should (string-empty-p (zr-erc-views--draft)))
                (should (cl-some (lambda (item)
                                   (and (eq (car item) two)
                                        (string-search "PRIVMSG #two :view draft" (cadr item))))
                                 sent))
                (should (equal (with-current-buffer two (erc-user-input)) "source two draft"))))))))))

(ert-deftest zr-erc-views-message-send-selects-original-connection-without-confirmation ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#same"
          (let* ((connection erc-server-process)
                 (message (zr-erc-views-test--insert "alice" "first")) sent)
            (zr-erc-views-test--with-server
              (zr-erc-views-test--with-connected-channel "#same"
                (setq erc-session-server "irc.second")
                (zr-erc-views-test--insert "bob" "second")
                (zr-erc-views 'notifications)
                (insert "explicit draft")
                (goto-char (text-property-any (point-min) (point-max)
                                              'zr-erc-views-message message))
                (cl-letf (((symbol-function 'y-or-n-p)
                           (lambda (&rest _) (error "Unexpected confirmation")))
                          ((symbol-function 'erc-server-send)
                           (lambda (line &rest _) (push (cons erc-server-process line) sent))))
                  (call-interactively (key-binding (kbd "C-c C-c"))))
                (should (cl-some (lambda (item)
                                   (and (eq (car item) connection)
                                        (string-search "PRIVMSG #same :explicit draft" (cdr item))))
                                 sent))
                (should (string-empty-p (zr-erc-views--draft)))))))))))

(ert-deftest zr-erc-views-cancelled-filtered-and-failed-sends-keep-drafts ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#one"
          (let ((source (current-buffer)))
            (zr-erc-views-test--insert "alice" "latest")
            (goto-char (point-max)) (insert "source draft")
            (zr-erc-views 'notifications)
            (insert "retained view draft")
            (cl-letf (((symbol-function 'y-or-n-p) #'ignore)
                      ((symbol-function 'erc-server-send)
                       (lambda (&rest _) (error "Unexpected send"))))
              (should-not (zr-erc-views-send)))
            (should (equal (zr-erc-views--draft) "retained view draft"))
            (let ((filter (lambda (input) (setf (erc-input-sendp input) nil))))
              (with-current-buffer source (add-hook 'erc-pre-send-functions filter nil t))
              (unwind-protect
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                            ((symbol-function 'erc-server-send)
                             (lambda (&rest _) (error "Filtered input reached transport"))))
                    (should-not (zr-erc-views-send)))
                (with-current-buffer source (remove-hook 'erc-pre-send-functions filter t))))
            (should (equal (zr-erc-views--draft) "retained view draft"))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                      ((symbol-function 'erc-server-send)
                       (lambda (&rest _) (error "Test transport failure"))))
              (should-error (zr-erc-views-send) :type 'error))
            (should (equal (zr-erc-views--draft) "retained view draft"))
            (should (equal (with-current-buffer source (erc-user-input)) "source draft"))))))))

(ert-deftest zr-erc-views-confirmation-rechecks-connection-and-target ()
  (save-window-excursion
    (dolist (change '(disconnect target draft))
      (zr-erc-views-test--with-module
        (zr-erc-views-test--with-server
          (zr-erc-views-test--with-connected-channel "#one"
            (let ((source (current-buffer)))
              (zr-erc-views-test--insert "alice" "latest")
              (goto-char (point-max)) (insert "source draft")
              (zr-erc-views 'notifications)
              (insert "view draft")
              (cl-letf (((symbol-function 'y-or-n-p)
                         (lambda (&rest _)
                           (pcase change
                             ('disconnect (delete-process zr-erc-views-test--process))
                             ('target (with-current-buffer source
                                        (setq erc-default-recipients '("#elsewhere"))))
                             ('draft (goto-char (point-max)) (insert " changed")))
                           t))
                        ((symbol-function 'erc-server-send)
                         (lambda (&rest _) (error "Changed context reached transport"))))
                (should-error (zr-erc-views-send) :type 'user-error))
              (should (equal (zr-erc-views--draft)
                             (if (eq change 'draft) "view draft changed" "view draft")))
              (should (equal (with-current-buffer source (erc-user-input)) "source draft")))))))))

(ert-deftest zr-erc-views-context-action-replies-from-both-frontends ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (unwind-protect
            (progn
              (erc-zr-reply-mode 1)
              (setq zr-erc-reply--caps '("message-tags"))
              (zr-erc-views-test--with-connected-channel "#one"
                (let* ((source (current-buffer))
                       (message (zr-erc-views-test--insert "alice" "original" "msgid=parent"))
                       (view (zr-erc-views 'notifications)) sent)
                  (with-current-buffer source
                    (goto-char (point-max)) (insert "source draft"))
                  (dolist (frontend '(ordinary speedbar))
                    (with-current-buffer view
                      (goto-char (point-max)) (insert "/join #literal-reply"))
                    (with-temp-buffer
                      (let ((speedbar-initial-expansion-list-name "ERC Notifications"))
                        (if (eq frontend 'ordinary) (set-buffer view)
                          (speedbar-mode)
                          (let ((speedbar-buffer (current-buffer)))
                            (zr-erc-views--speedbar-sync)))
                        (goto-char (text-property-any (point-min) (point-max)
                                                      'zr-erc-views-message message))
                        (cl-letf (((symbol-function 'y-or-n-p)
                                   (lambda (&rest _) (error "Message reply asked for confirmation"))))
                          (call-interactively (key-binding (kbd "M-RET"))))))
                    (should (string-empty-p (with-current-buffer view (zr-erc-views--draft))))
                    (should (equal (with-current-buffer source (erc-user-input)) "source draft")))
                  (setq sent (with-current-buffer (process-buffer zr-erc-views-test--process)
                               (mapcar #'car erc-server-flood-queue)))
                  (should (= (cl-count-if
                              (lambda (line)
                                (string-search "@+reply=parent PRIVMSG #one :/join #literal-reply" line))
                              sent) 2)))))
          (erc-zr-reply-mode -1))))))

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
                (should-error (zr-erc-views 'channel) :type 'user-error)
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

(ert-deftest zr-erc-views-refresh-preserves-buffer-local-settings ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((alice (zr-erc-views-test--insert "alice" (concat "me: " (make-string 40 ?x))))
              (bob (zr-erc-views-test--insert "bob" "me: excluded")))
          (zr-erc-views 'rules)
          (setq-local zr-erc-views-rules '((:selector (:sender "^alice$")))
                      zr-erc-views-message-max-length 12)
          (zr-erc-views-refresh)
          (should (text-property-any (point-min) (point-max) 'zr-erc-views-message alice))
          (should-not (text-property-any (point-min) (point-max) 'zr-erc-views-message bob))
          (should (string-search "\nme: xxxxxxx…\n" (buffer-string))))))))

(ert-deftest zr-erc-views-arrivals-preserve-draft-point-in-saved-excursions ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((one (current-buffer)))
          (dotimes (i 35)
            (zr-erc-views-test--insert "bot" (format "me: initial %d" i)))
          (zr-erc-views-test--with-conversation "#two"
            (let ((two (current-buffer)))
              (zr-erc-views 'mentions)
              (insert "my draft")
              (dolist (offset '(0 5 8))
                (goto-char (+ zr-erc-views--input-marker offset))
                (with-current-buffer (if (= offset 5) one two)
                  (zr-erc-views-test--insert "bot" (format "me: arrival %d" offset)))
                ;; An outer caller's saved point must survive after the timer
                ;; returns, including when the destination in the prompt changes.
                (save-excursion (zr-erc-views-test--await-update))
                (should (equal (zr-erc-views--draft) "my draft"))
                (should (= (- (point) zr-erc-views--input-marker) offset)))
              (delete-region zr-erc-views--input-marker (point-max))
              (with-current-buffer one (zr-erc-views-test--insert "bot" "me: latest"))
              (save-excursion (zr-erc-views-test--await-update))
              (should (= (point) (point-max)))
              (should (= (window-point) (point-max)))
              (should (string-search "me: latest" (buffer-string))))))))))

(ert-deftest zr-erc-views-arrivals-preserve-history-in-each-window ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((source (current-buffer)) (zr-erc-views-limit 35) (stamp (current-time)))
          (dotimes (_i 35)
            (setf (zr-erc-views--message-time
                   (zr-erc-views-test--insert "bot" "me: repeated preview")) stamp))
          (zr-erc-views 'mentions)
          (let* ((messages (reverse zr-erc-views--messages))
                 (other (split-window-right))
                 (windows (list (selected-window) other)) anchors)
            (cl-loop for window in windows for index in '(5 15) do
                     (let* ((start (text-property-any (point-min) (point-max)
                                                     'zr-erc-views-message (nth index messages)))
                            (position (+ 4 (text-property-any
                                            (point-min) (point-max) 'zr-erc-views-message
                                            (nth (+ index 2) messages)))))
                       (set-window-buffer window (current-buffer))
                       (set-window-point window position)
                       (set-window-start window start t)
                       (push (list window (zr-erc-views--anchor start)
                                   (zr-erc-views--anchor position)) anchors)))
            (with-current-buffer source
              (setf (zr-erc-views--message-time
                     (zr-erc-views-test--insert "bot" "me: repeated preview")) stamp))
            (save-excursion (zr-erc-views-test--await-update))
            (dolist (entry anchors)
              (pcase-let ((`(,window ,start ,position) entry))
                (should (equal (cdr (zr-erc-views--anchor (window-start window))) (cdr start)))
                (should (equal (cdr (zr-erc-views--anchor (window-point window)))
                               (cdr position)))))
            (should (eq (zr-erc-views--message-at-point) (nth 7 messages)))))))))

(ert-deftest zr-erc-views-speedbar-arrivals-follow-and-preserve-history ()
  (save-window-excursion
    (let ((speedbar-prefer-window t) (speedbar-verbosity-level 0))
      (unwind-protect
          (zr-erc-views-test--with-module
            (zr-erc-views-test--with-conversation "#one"
              (let ((source (current-buffer)) (zr-erc-views-limit 35))
                (dotimes (i 35)
                  (zr-erc-views-test--insert "bot" (format "me: initial %d" i)))
                (zr-erc-views-speedbar 'mentions)
                (goto-char (point-max))
                (with-current-buffer source (zr-erc-views-test--insert "bot" "me: latest"))
                (save-excursion (zr-erc-views-test--await-update))
                (should (= (point) (point-max)))
                (should (= (window-point) (point-max)))
                (goto-char (point-min)) (search-forward "me: initial 15") (backward-char)
                (let ((anchor (zr-erc-views--anchor (point))))
                  (with-current-buffer source (zr-erc-views-test--insert "bot" "me: another"))
                  (save-excursion (zr-erc-views-test--await-update))
                  (should (equal (cdr (zr-erc-views--anchor (point))) (cdr anchor)))))))
        (speedbar-window-mode -1)))))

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
                (call-interactively (key-binding (kbd "i")))
                (should (derived-mode-p 'zr-erc-views-mode))
                (insert "speedbar input draft")
                (speedbar-get-focus)
                (should (equal (zr-erc-views--draft) "speedbar input draft"))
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

(ert-deftest zr-erc-views-native-speedbar-link-open-uses-original-buffer ()
  (save-window-excursion
    (let ((speedbar-prefer-window t) (speedbar-verbosity-level 0))
      (unwind-protect
          (zr-erc-views-test--with-module
            (zr-erc-views-test--with-conversation "#one"
              (setq erc-channel-users (make-hash-table :test #'equal) erc-channel-topic "")
              (let ((source (current-buffer)) calls)
                (unwind-protect
                    (progn
                      (erc-zr-link-mode 1)
                      (zr-erc-views-test--insert "bot" "https://example.test/window.png")
                      (zr-erc-views-speedbar 'notifications)
                      (cl-letf (((symbol-function 'zr-erc-link--fetch-1)
                                 (lambda (item &rest _)
                                   (push (list (current-buffer) (plist-get item :target)) calls))))
                        (goto-char (point-min)) (search-forward "window.png") (backward-char)
                        (zr-erc-link-open)
                        (speedbar-get-focus)
                        (goto-char (point-min)) (search-forward "window.png") (backward-char)
                        (speedbar-do-function-pointer))
                      (should (equal calls (make-list 2 (list source "https://example.test/window.png")))))
                  (erc-zr-link-mode -1)))))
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
                  (setq zr-erc-views-rules '((:selector (:target "^#one$"))))
                  (should (= (length (zr-erc-views--selected 'rules)) 2)))))
            (run-hook-with-args 'erc-disconnected-hook "test")
            (should-not zr-erc-views--batches))
        (delete-process erc-server-process)))))

(provide 'zr-erc-views-test)
;;; zr-erc-views-test.el ends here
