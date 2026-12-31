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
  "Enable collection for BODY and clean up its records and view buffer."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (let ((erc-modules nil)
           (zr-erc-views-rules nil)
           (zr-erc-views-limit 500)
           (zr-erc-views--buffer nil)
           (zr-erc-views-display 'side-window)
           (zr-erc-views-side 'right))
       (unwind-protect
           (progn (erc-zr-views-mode 1) ,@body)
         (erc-zr-views-mode -1)
         (when (buffer-live-p zr-erc-views--buffer)
           (kill-buffer zr-erc-views--buffer))))))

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
             erc-default-recipients (list ,target)
             erc-channel-users (make-hash-table :test #'equal)
             erc-channel-topic "")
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

(defun zr-erc-views-test--open (&optional view)
  "Select the view window explicitly for tests of browsing commands."
  (let ((buffer (zr-erc-views (or view zr-erc-views-default-view))))
    (select-window (get-buffer-window zr-erc-views--buffer))
    buffer))

(defmacro zr-erc-views-test--with-context (&rest body)
  "Run BODY with separate editing, input and view buffers."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (with-temp-buffer
       (delete-other-windows)
       (switch-to-buffer (current-buffer))
       (insert "first line\nworking line\n")
       (goto-char (point-max))
       (let* ((editor (current-buffer))
              (window (selected-window))
              (other (split-window-right))
              (input (generate-new-buffer " *views-input*"))
              (view (generate-new-buffer " *views-context*"))
              (message (zr-erc-views--make-message
                        :context '(:sender "alice" :target "#one" :server "irc.example")
                        :body "original message" :marker (make-marker) :time (current-time)
                        :notification t))
              (zr-erc-views--buffer view)
              (zr-erc-views--messages (list message))
              (zr-erc-views--selection message)
              (zr-erc-views-scroll-to-selection nil)
              (zr-erc-views-context-when-offscreen t)
              (zr-erc-views--input-origin
               (list :window window :minibuffer input :context-overlay nil)))
         (unwind-protect
             (progn
               (ignore editor)
               (with-current-buffer input (insert "draft text"))
               (set-window-buffer other input)
               (with-current-buffer view
                 (zr-erc-views-mode)
                 (zr-erc-views--render 'notifications))
               ,@body)
           (zr-erc-views--clear-context zr-erc-views--input-origin t)
           (kill-buffer input)
           (kill-buffer view))))))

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
                      (featurep 'speedbar)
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

(ert-deftest zr-erc-views-keeps-styles-newlines-and-source-navigation ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((source (current-buffer))
             (message (zr-erc-views-test--insert "alice" "me: \2第一行\2\n第二行"))
             (next (zr-erc-views-test--insert "bob" "me: 下一条")))
        (with-temp-buffer
          (zr-erc-views-mode)
          (zr-erc-views--render 'mentions)
          (goto-char (text-property-any (point-min) (point-max)
                                        'zr-erc-views-message next))
          (should (equal (buffer-substring-no-properties (- (point) 4) (point)) "第二行\n"))
          (goto-char (text-property-any (point-min) (point-max)
                                        'zr-erc-views-message message))
          (should (eq (get-text-property (point) 'face) 'bold))
          (should (eq (button-get (button-at (point)) 'zr-erc-views-message) message))
          (should (eq (button-get (button-at (point)) 'action)
                      #'zr-erc-views--message-action))
          (search-forward "第一行")
          (should (memq 'erc-bold-face (get-text-property (match-beginning 0) 'face)))
          (save-window-excursion
            (zr-erc-views-visit)
            (should (eq (current-buffer) source))
            (should (= (point) (zr-erc-views--message-marker message)))))))))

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
            (should (string-search "<Alias>" (buffer-string)))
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

                      (with-temp-buffer
                        (zr-erc-views-mode)
                        (let ((count (length calls)))
                          (zr-erc-views--render 'notifications)
                          (should (= (length calls) count)))
                        (dolist (label '("[image]" "[forward]" "[doc]" "[page]"))
                          (goto-char (point-min))
                          (search-forward label)
                          (backward-char)
                          (should (eq (get-text-property (point) 'zr-erc-views-message) message))
                          (let ((current-prefix-arg '(4)))
                            (push-button))))
                      (should (= (length calls) 4))
                      (dolist (call calls) (should (eq (car call) source)))
                      (should (= (cl-count (list source 'file "https://example.test/p.png") calls :test #'equal) 1))
                      (should (= (cl-count (list source 'command "/join #other") calls :test #'equal) 1))
                      (should (= (cl-count (list source 'org "project:ABC") calls :test #'equal) 1))
                      (should (= (cl-count (list source 'url "https://example.test/page") calls :test #'equal) 1)))))))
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

                  (with-temp-buffer
                    (zr-erc-views-mode)
                    (zr-erc-views--render 'notifications)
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
                    (should-error (zr-erc-link-open) :type 'user-error))))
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

              (with-temp-buffer
                (zr-erc-views-mode)
                (zr-erc-views--render 'notifications)
                (should (string-search "https://examp…" (buffer-string)))
                (should-not (text-property-not-all (point-min) (point-max) 'erc-callback nil))
                (goto-char (point-max))
                (should-error (zr-erc-link-open) :type 'user-error))))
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

                (with-temp-buffer
                  (zr-erc-views-mode)
                  (zr-erc-views--render 'notifications)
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
                    (zr-erc-views--render 'notifications)
                    (should (string-search "Hi [fi…" (buffer-string)))
                    (should-not (text-property-not-all (point-min) (point-max) 'erc-callback nil))))))
          (erc-zr-link-mode -1))))))

(ert-deftest zr-erc-views-display-refresh-is-local-and-toggleable ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let* ((source (current-buffer))
               (message (zr-erc-views-test--insert "bot" "me: original"))
               (view (zr-erc-views-test--open 'mentions)))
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

            (with-temp-buffer
              (zr-erc-views-mode)
              (zr-erc-views--render 'mentions)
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

              (should-not truncate-partial-width-windows))))))))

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
        (erc-zr-views-mode 1)
        (let ((zr-erc-views-limit 0))
          (zr-erc-views-test--insert "alice" "discarded")
          (should-not zr-erc-views--messages))))))

(ert-deftest zr-erc-views-switching-and-rule-refresh ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (zr-erc-views-test--insert "alice" "me: hello")
        (let ((buffer (zr-erc-views-test--open 'mentions)))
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

(ert-deftest zr-erc-views-display-is-read-only-and-preserves-focus ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((source (current-buffer)))
          (zr-erc-views-test--insert "alice" "hello")
          (switch-to-buffer source)
          (goto-char (point-min))
          (let* ((window (selected-window))
                 (position (point))
                 (view (zr-erc-views 'notifications)))
            (should (eq (current-buffer) source))
            (should (eq (selected-window) window))
            (should (= (point) position))
            (should (get-buffer-window view))
            (with-current-buffer view
              (should (derived-mode-p 'zr-erc-views-mode))
              (should buffer-read-only)
              (should-not (buffer-modified-p))
              (should-error (insert "draft") :type 'buffer-read-only)
              (should (string-suffix-p "hello\n" (buffer-string)))
              (should-not (lookup-key zr-erc-views-mode-map (kbd "i")))
              (should-not (lookup-key zr-erc-views-mode-map (kbd "M-RET")))
              (should-not (commandp (lookup-key zr-erc-views-mode-map (kbd "C-c C-c")))))
            (zr-erc-views-test--insert "bob" "arrival")
            (zr-erc-views-test--await-update)
            (should (eq (current-buffer) source))
            (should (eq (selected-window) window))))))))

(ert-deftest zr-erc-track-remap-and-plain-switch-follow-module-lifecycle ()
  (let ((erc-track-minor-mode t))
    (zr-erc-views-test--with-module
      (should (eq (key-binding (kbd "C-c C-SPC")) #'zr-erc-track-switch-buffer))
      (let (argument)
        (cl-letf (((symbol-function 'erc-track-switch-buffer)
                   (lambda (arg) (setq argument arg)))
                  ((symbol-function 'read-from-minibuffer)
                   (lambda (&rest _) (error "Plain switching opened input"))))
          (let ((current-prefix-arg nil))
            (call-interactively (key-binding (kbd "C-c C-SPC")))))
        (should (= argument 1))))
    (should (eq (key-binding (kbd "C-c C-SPC")) #'erc-track-switch-buffer))))

(ert-deftest zr-erc-track-universal-prefix-freezes-destination-through-pruning ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#one"
          (let ((one (current-buffer)) sent prompt)
            (zr-erc-views-test--insert "alice" "first")
            (goto-char (point-max)) (insert "one pending")
            (zr-erc-views-test--with-connected-channel "#two"
              (let ((two (current-buffer)))
                (zr-erc-views-test--insert "bob" "latest")
                (goto-char (point-max)) (insert "two pending")
                (zr-erc-views 'notifications)
                (cl-letf (((symbol-function 'read-from-minibuffer)
                           (lambda (question &rest _)
                             (setq prompt question zr-erc-views-limit 1)
                             (with-current-buffer one
                               (zr-erc-views-test--insert "alice" "intervening arrival"))
                             (zr-erc-views-refresh)
                             "minibuffer text"))
                          ((symbol-function 'y-or-n-p)
                           (lambda (&rest _) (error "Unexpected confirmation")))
                          ((symbol-function 'erc-server-send)
                           (lambda (line &rest _) (push (list (current-buffer) line) sent))))
                  (let ((current-prefix-arg '(4)))
                    (should (call-interactively #'zr-erc-track-switch-buffer))))
                (should (string-search "Message to irc.example #two: " prompt))
                (should (eq (current-buffer) two))
                (should (cl-some (lambda (item)
                                   (and (eq (car item) two)
                                        (string-search "PRIVMSG #two :minibuffer text" (cadr item))))
                                 sent))
                (should (equal (erc-user-input) "two pending"))
                (should (= (- (point) erc-input-marker) (length "two pending")))
                (should (equal (with-current-buffer one (erc-user-input)) "one pending"))))))))))

(ert-deftest zr-erc-track-numeric-prefix-uses-view-rules-and-original-connection ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#same"
          (let ((connection erc-server-process) sent)
            (zr-erc-views-test--insert "alice" "first")
            (zr-erc-views-test--with-server
              (zr-erc-views-test--with-connected-channel "#same"
                (setq erc-session-server "irc.second")
                (zr-erc-views-test--insert "alice" "second")
                (zr-erc-views-test--insert "ignored" "excluded latest")
                (let ((view (zr-erc-views 'rules)))
                  (with-current-buffer view
                    (setq-local zr-erc-views-rules '((:selector (:sender "^alice$"))))))
                (cl-letf (((symbol-function 'read-from-minibuffer)
                           (lambda (prompt &rest _)
                             (should (string-search "irc.example #same" prompt))
                             "older destination"))
                          ((symbol-function 'erc-server-send)
                           (lambda (line &rest _) (push (cons erc-server-process line) sent))))
                  (let ((current-prefix-arg 2))
                    (should (call-interactively #'zr-erc-track-switch-buffer))))
                (should (cl-some (lambda (item)
                                   (and (eq (car item) connection)
                                        (string-search "PRIVMSG #same :older destination" (cdr item))))
                                 sent))))))))))

(ert-deftest zr-erc-track-minibuffer-ret-and-meta-ret-send-and-reply ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (unwind-protect
            (progn
              (erc-zr-reply-mode 1)
              (setq zr-erc-reply--caps '("message-tags"))
              (zr-erc-views-test--with-connected-channel "#one"
                (let ((source (current-buffer)))
                  (zr-erc-views-test--insert "alice" "original" "msgid=parent")
                  (goto-char (point-max)) (insert "source pending")
                  (zr-erc-views 'notifications)
                  (dolist (reply '(nil t))
                    (cl-letf (((symbol-function 'read-from-minibuffer)
                               (lambda (_prompt _initial map &rest _)
                                 (when reply
                                   (setq zr-erc-views-limit 1)
                                   (zr-erc-views-test--insert "bob" "newer" "msgid=later")
                                   (cl-letf (((symbol-function 'exit-minibuffer) #'ignore)
                                             ((symbol-function 'minibuffer-contents-no-properties)
                                              (lambda () "/join #literal-reply")))
                                     (call-interactively (lookup-key map (kbd "M-RET")))))
                                 (if reply "/join #literal-reply" "normal message"))))
                      (should (zr-erc-track-switch-buffer '(4))))
                    (should (eq (current-buffer) source))
                    (should (equal (erc-user-input) "source pending")))
                  (let ((sent (with-current-buffer (process-buffer erc-server-process)
                                (mapcar #'car erc-server-flood-queue))))
                    (should (member "PRIVMSG #one :normal message\r\n" sent))
                    (should (member "@+reply=parent PRIVMSG #one :/join #literal-reply\r\n" sent))
                    (should-not (cl-some (lambda (line) (string-prefix-p "JOIN #literal-reply" line))
                                         sent))))))
          (erc-zr-reply-mode -1))))))

(ert-deftest zr-erc-track-prefix-without-view-uses-default ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-server
      (zr-erc-views-test--with-connected-channel "#one"
        (let ((zr-erc-views-default-view 'notifications) sent)
          (zr-erc-views-test--insert "alice" "latest")
          (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "default view"))
                    ((symbol-function 'erc-server-send)
                     (lambda (line &rest _) (push line sent))))
            (should (zr-erc-track-switch-buffer '(4))))
          (should-not (get-buffer "*ERC Views*"))
          (should (member "PRIVMSG #one :default view" sent)))))))

(ert-deftest zr-erc-track-invalid-prefix-and-empty-view-do-not-open-input ()
  (zr-erc-views-test--with-module
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (&rest _) (error "Invalid target opened input"))))
      (dolist (arg '(0 -1 2 (4)))
        (should-error (zr-erc-track-switch-buffer arg) :type 'user-error)))))

(ert-deftest zr-erc-track-cancelled-and-failed-input-preserves-source-draft ()
  (dolist (failure '(cancel blank filter transport disconnect target))
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#one"
          (let ((source (current-buffer)) (zr-erc-views-default-view 'notifications)
                (attempts 0))
            (zr-erc-views-test--insert "alice" "latest"
                                       "msgid=parent")
            (goto-char (point-max)) (insert "source pending")
            (when (eq failure 'filter)
              (add-hook 'erc-pre-send-functions
                        (lambda (input) (setf (erc-input-sendp input) nil)) nil t))
            (cl-letf (((symbol-function 'read-from-minibuffer)
                       (lambda (_prompt _initial _map &rest _)
                         (pcase failure
                           ('cancel (signal 'quit nil))
                           ('disconnect (delete-process erc-server-process))
                           ('target (setq erc-default-recipients '("#elsewhere"))))
                         (if (eq failure 'blank) " " "failed text")))
                      ((symbol-function 'erc-server-send)
                       (lambda (&rest _)
                         (cl-incf attempts)
                         (error "Transport failure or unexpected send"))))
              (if (eq failure 'cancel)
                  (should (eq (condition-case nil (zr-erc-track-switch-buffer '(4))
                                (quit 'cancelled)) 'cancelled))
                (should-error (zr-erc-track-switch-buffer '(4))
                              :type (if (eq failure 'transport) 'error 'user-error))))
            (should (= attempts (if (eq failure 'transport) 1 0)))
            (should (eq (current-buffer) source))
            (should (equal (erc-user-input) "source pending"))
            (should (= (- (point) erc-input-marker) (length "source pending")))))))))

(ert-deftest zr-erc-track-highlight-keeps-the-captured-message-and-focus ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (zr-erc-views-test--with-connected-channel "#one"
          (let ((source (current-buffer))
                (message (zr-erc-views-test--insert "alice" "chosen message" "msgid=chosen")))
            (zr-erc-views-test--insert "alice" "latest message" "msgid=latest")
            (goto-char (point-max)) (insert "pending draft")
            (goto-char (+ erc-input-marker 5))
            (let* ((window (selected-window))
                   (view (zr-erc-views 'notifications))
                   (view-point (with-current-buffer view (point))))
              (cl-letf (((symbol-function 'read-from-minibuffer)
                         (lambda (prompt &rest _)
                           (should (equal prompt "Message to irc.example #one: "))
                           (with-current-buffer view
                             (let ((overlay zr-erc-views--selection-overlay))
                               (should (overlayp overlay))
                               (should (eq (overlay-get overlay 'face) 'highlight))
                               (should (eq (get-text-property (overlay-start overlay)
                                                              'zr-erc-views-message) message))
                               (should (eq (get-text-property (1- (overlay-end overlay))
                                                              'zr-erc-views-message) message))
                               (should (= (point) view-point))))
                           (zr-erc-views-test--insert "bob" "new arrival")
                           (zr-erc-views-refresh)
                           (with-current-buffer view
                             (should (eq (get-text-property
                                          (overlay-start zr-erc-views--selection-overlay)
                                          'zr-erc-views-message) message)))
                           (should (eq (current-buffer) source))
                           (should (eq (selected-window) window))
                           "quick message"))
                        ((symbol-function 'erc-server-send) #'ignore))
                (should (zr-erc-track-switch-buffer 2)))
              (with-current-buffer view (should-not zr-erc-views--selection-overlay))
              (should (eq (selected-window) window))
              (should (eq (current-buffer) source))
              (should (equal (erc-user-input) "pending draft"))
              (should (= (- (point) erc-input-marker) 5)))))))))

(ert-deftest zr-erc-track-highlight-clears-on-cancel-and-send-failure ()
  (dolist (failure '(cancel transport))
    (save-window-excursion
      (zr-erc-views-test--with-module
        (zr-erc-views-test--with-server
          (zr-erc-views-test--with-connected-channel "#one"
            (zr-erc-views-test--insert "alice" "latest")
            (let ((view (zr-erc-views 'notifications))
                  (input (generate-new-buffer " *views-cancel-input*"))
                  context-overlay)
              (unwind-protect
                  (progn
                    (display-buffer input)
                    (cl-letf (((symbol-function 'zr-erc-views--selection-visible-p) #'ignore)
                              ((symbol-function 'read-from-minibuffer)
                               (lambda (&rest _)
                                 (with-current-buffer view
                                   (should (overlayp zr-erc-views--selection-overlay)))
                                 (with-current-buffer input
                                   (insert "retained input")
                                   (zr-erc-views--setup-input-context)
                                   (setq context-overlay
                                         (plist-get zr-erc-views--input-origin :context-overlay))
                                   (should (overlayp context-overlay)))
                                 (if (eq failure 'cancel) (signal 'quit nil) "failed text")))
                              ((symbol-function 'erc-server-send)
                               (lambda (&rest _) (error "Transport failed"))))
                      (if (eq failure 'cancel)
                          (should (eq (condition-case nil (zr-erc-track-switch-buffer '(4))
                                        (quit 'cancelled)) 'cancelled))
                        (should-error (zr-erc-track-switch-buffer '(4)) :type 'error)))
                    (with-current-buffer view (should-not zr-erc-views--selection-overlay))
                    (should-not (overlay-buffer context-overlay))
                    (with-current-buffer input
                      (should-not (memq #'zr-erc-views--show-context post-command-hook))))
                (kill-buffer input)))))))))

(ert-deftest zr-erc-views-highlight-does-not-follow-a-pruned-message ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let* ((source (current-buffer))
             (message (zr-erc-views-test--insert "alice" "repeated preview")))
        (with-temp-buffer
          (zr-erc-views-mode)
          (let ((zr-erc-views--buffer (current-buffer))
                (zr-erc-views--selection message))
            (setq zr-erc-views--view 'notifications)
            (zr-erc-views-refresh)
            (should (overlayp zr-erc-views--selection-overlay))
            (with-current-buffer source
              (let ((zr-erc-views-limit 1))
                (zr-erc-views-test--insert "alice" "repeated preview")))
            (zr-erc-views-refresh)
            (should-not zr-erc-views--selection-overlay)))))))

(ert-deftest zr-erc-views-offscreen-context-defaults-to-minibuffer ()
  (should (eq (default-value 'zr-erc-views-context-when-offscreen) t))
  (should (eq (default-value 'zr-erc-views-scroll-to-selection) t))
  (zr-erc-views-test--with-context
    (let ((point-before (point)) (start-before (window-start window)))
      (with-current-buffer input (zr-erc-views--setup-input-context))
      (let ((overlay (plist-get zr-erc-views--input-origin :context-overlay)))
        (should (eq (overlay-buffer overlay) input))
        (should (eq (overlay-get overlay 'window) other))
        (should (string-search "alice: original message" (overlay-get overlay 'before-string)))
        (should (= (overlay-start overlay) (overlay-end overlay)))
        (with-current-buffer input
          (should (equal (buffer-string) "draft text"))
          (should (memq #'zr-erc-views--show-context post-command-hook)))
        (should (= (point) point-before))
        (should (= (window-start window) start-before))
        (zr-erc-views--clear-context zr-erc-views--input-origin t)
        (should-not (overlay-buffer overlay))
        (with-current-buffer input
          (should-not (memq #'zr-erc-views--show-context post-command-hook)))))))

(ert-deftest zr-erc-views-visible-highlight-suppresses-context ()
  (zr-erc-views-test--with-context
    (set-window-buffer other view)
    (let ((start (with-current-buffer view
                   (text-property-any (point-min) (point-max) 'zr-erc-views-message message))))
      (set-window-start other start)
      (set-window-point other start)
      (should (zr-erc-views--selection-visible-p))
      (zr-erc-views--show-context)
      (should-not (plist-get zr-erc-views--input-origin :context-overlay))
      (set-window-buffer other input)
      (zr-erc-views--show-context)
      (should (overlayp (plist-get zr-erc-views--input-origin :context-overlay)))
      (set-window-buffer other view)
      (set-window-start other start)
      (set-window-point other start)
      (zr-erc-views--show-context)
      (should-not (plist-get zr-erc-views--input-origin :context-overlay)))))

(ert-deftest zr-erc-views-partially-visible-message-needs-no-context ()
  (zr-erc-views-test--with-context
    (setf (zr-erc-views--message-body message)
          (mapconcat #'identity (make-list 80 "long message line") "\n"))
    (with-current-buffer view (zr-erc-views--render 'notifications))
    (set-window-buffer other view)
    (let ((middle (with-current-buffer view
                    (goto-char (point-min)) (search-forward "long message line")
                    (forward-line 4) (point))))
      (set-window-start other middle)
      (set-window-point other middle)
      (should (zr-erc-views--selection-visible-p))
      (zr-erc-views--show-context)
      (should-not (plist-get zr-erc-views--input-origin :context-overlay)))))

(ert-deftest zr-erc-views-context-overlay-is-window-local-and-optional ()
  (zr-erc-views-test--with-context
    (let ((zr-erc-views-context-when-offscreen 'overlay)
          (text (buffer-string)) (position (point)))
      (set-window-buffer other editor)
      (set-window-point window position)
      (zr-erc-views--show-context)
      (let* ((overlay (plist-get zr-erc-views--input-origin :context-overlay))
             (start (overlay-start overlay)))
        (should (eq (overlay-buffer overlay) editor))
        (should (eq (overlay-get overlay 'window) window))
        (should (string-search "alice: original message" (get-char-property start 'display window)))
        (should-not (get-char-property start 'display other))
        (should (equal (buffer-string) text))
        (should (= (point) position))
        (set-window-point window start)
        (zr-erc-views--show-context)
        (should (string-search "alice: original message"
                               (overlay-get (plist-get zr-erc-views--input-origin :context-overlay)
                                            'before-string)))
        (let ((zr-erc-views-context-when-offscreen nil))
          (zr-erc-views--show-context))
        (should-not (plist-get zr-erc-views--input-origin :context-overlay))))))

(ert-deftest zr-erc-views-scrolling-to-selection-is-optional ()
  (zr-erc-views-test--with-context
    (let ((latest (copy-zr-erc-views--message message)))
      (setf (zr-erc-views--message-body latest) "latest message")
      (setq zr-erc-views--messages (list latest message))
      (with-current-buffer view (zr-erc-views--render 'notifications))
      (set-window-buffer other view)
      (let ((start (with-current-buffer view
                     (text-property-any (point-min) (point-max) 'zr-erc-views-message message)))
            (latest-start (with-current-buffer view
                            (text-property-any (point-min) (point-max) 'zr-erc-views-message latest)))
            (point-before (point)))
        (set-window-start other latest-start)
        (set-window-point other latest-start)
        (zr-erc-views--highlight-selection)
        (should (= (window-start other) latest-start))
        (should-not (zr-erc-views--selection-visible-p))
        (let ((zr-erc-views-scroll-to-selection t))
          (zr-erc-views--highlight-selection))
        (should (= (window-start other) start))
        (should (zr-erc-views--selection-visible-p))
        (should (eq (selected-window) window))
        (should (= (point) point-before))))))

(ert-deftest zr-erc-track-minibuffer-checks-keep-invalid-input-open ()
  (dolist (failure '(blank missing-id reply-disabled capability))
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-server
        (unwind-protect
            (progn
              (when (eq failure 'capability)
                (erc-zr-reply-mode 1)
                (setq zr-erc-reply--caps nil))
              (zr-erc-views-test--with-connected-channel "#one"
                (let ((zr-erc-views--input-origin
                       (list :buffer (current-buffer) :process erc-server-process
                             :target "#one" :reply-id (unless (eq failure 'missing-id) "parent")))
                      (zr-erc-views--reply nil)
                      exited feedback)
                  (cl-letf (((symbol-function 'minibuffer-contents-no-properties)
                             (lambda () (if (eq failure 'blank) " " "retained text")))
                            ((symbol-function 'minibuffer-message)
                             (lambda (format &rest args) (setq feedback (apply #'format format args))))
                            ((symbol-function 'exit-minibuffer) (lambda () (setq exited t))))
                    (call-interactively (lookup-key zr-erc-views-minibuffer-map
                                                    (kbd (if (eq failure 'blank) "RET" "M-RET")))))
                  (should-not exited)
                  (should-not zr-erc-views--reply)
                  (should (string-search
                           (pcase failure
                             ('blank "empty") ('missing-id "message ID")
                             ('reply-disabled "Enable") ('capability "message-tags"))
                           feedback)))))
          (erc-zr-reply-mode -1))))))

(ert-deftest zr-erc-track-normal-input-retains-erc-command-processing ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-server
      (zr-erc-views-test--with-connected-channel "#one"
        (let ((zr-erc-views-default-view 'notifications) sent)
          (zr-erc-views-test--insert "alice" "latest")
          (cl-letf (((symbol-function 'read-from-minibuffer)
                     (lambda (&rest _) "/msg #elsewhere hello"))
                    ((symbol-function 'erc-server-send)
                     (lambda (line &rest _) (push line sent))))
            (should (zr-erc-track-switch-buffer '(4))))
          (should (member "PRIVMSG #elsewhere :hello" sent)))))))

(ert-deftest zr-erc-views-default-view-and-explicit-selection ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (zr-erc-views-test--insert "bot" "me: hello")
        (setq zr-erc-views-rules '((:selector (:sender "^bot$"))))
        (let ((buffer (zr-erc-views-test--open)))
          (should (eq zr-erc-views--view 'rules))
          (should (eq buffer zr-erc-views--buffer))
          (should-error (zr-erc-views-test--open 'channel) :type 'user-error)
          (should (string-search "me: hello" (buffer-string)))
          (let ((zr-erc-views-default-view 'notifications))
            (zr-erc-views-test--open)
            (should (eq (current-buffer) buffer))
            (should (eq zr-erc-views--view 'notifications))
            (zr-erc-views-test--open 'mentions)
            (should (eq zr-erc-views--view 'mentions))))))))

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
                 (original (buffer-string)))
            (dolist (limit '(300 12 1 0 nil))
              (let ((zr-erc-views-message-max-length limit)
                    (expected (pcase limit
                                (300 (concat "me: 中文 " (make-string 292 ?x) "…"))
                                (12 "me: 中文 xxxx…")
                                (1 "…") (0 "")
                                (_ (concat "me: 中文 " (make-string 340 ?x) "\nshown-tail")))))

                (with-temp-buffer
                  (zr-erc-views-mode)
                  (zr-erc-views--render 'rules)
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
                    (should (eq (button-get (button-at start) 'zr-erc-views-message) message))))))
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
          (zr-erc-views-test--open 'rules)
          (setq-local zr-erc-views-rules '((:selector (:sender "^alice$")))
                      zr-erc-views-message-max-length 12)
          (zr-erc-views-refresh)
          (should (text-property-any (point-min) (point-max) 'zr-erc-views-message alice))
          (should-not (text-property-any (point-min) (point-max) 'zr-erc-views-message bob))
          (should (string-search "\nme: xxxxxxx…\n" (buffer-string))))))))

(ert-deftest zr-erc-views-arrivals-follow-end-in-saved-excursions ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((source (current-buffer)))
          (zr-erc-views-test--insert "bot" "me: initial")
          (zr-erc-views-test--open 'mentions)
          (goto-char (point-max))
          (with-current-buffer source (zr-erc-views-test--insert "bot" "me: latest"))
          (save-excursion (zr-erc-views-test--await-update))
          (should (= (point) (point-max)))
          (should (= (window-point) (point-max)))
          (should (string-search "me: latest" (buffer-string))))))))

(ert-deftest zr-erc-views-opens-at-end-and-follows-without-taking-focus ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((source (current-buffer))
              (zr-erc-views-rules '((:selector (:target "^#one$")))))
          (dotimes (i 35)
            (zr-erc-views-test--insert "bot" (format "me: initial %d" i)))
          (switch-to-buffer source)
          (goto-char (point-min))
          (let ((origin (selected-window)) (position (point)))
            (dolist (view '(nil mentions notifications rules))
              (let* ((buffer (zr-erc-views view))
                     (window (get-buffer-window buffer)))
                (should (eq (selected-window) origin))
                (should (eq (current-buffer) source))
                (should (= (point) position))
                (with-current-buffer buffer
                  (should (= (point) (point-max)))
                  (should (= (window-point window) (point-max)))
                  (should (= (window-end window t) (point-max)))
                  (should (> (window-start window) (point-min)))
                  ;; Reopening or switching a view starts at its latest message.
                  (set-window-point window (point-min))
                  (set-window-start window (point-min) t))))
            (let* ((buffer (zr-erc-views 'rules))
                   (window (get-buffer-window buffer)))
              (zr-erc-views-test--insert "bot" "me: latest")
              (zr-erc-views-test--await-update)
              (should (eq (selected-window) origin))
              (should (eq (current-buffer) source))
              (should (= (point) position))
              (with-current-buffer buffer
                (should (= (window-point window) (point-max)))
                (should (= (window-end window t) (point-max)))))))))))

(ert-deftest zr-erc-views-arrivals-preserve-history-in-each-window ()
  (save-window-excursion
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (let ((source (current-buffer)) (zr-erc-views-limit 35) (stamp (current-time)))
          (dotimes (_i 35)
            (setf (zr-erc-views--message-time
                   (zr-erc-views-test--insert "bot" "me: repeated preview")) stamp))
          (zr-erc-views-test--open 'mentions)
          (let* ((messages (reverse zr-erc-views--messages))
                 (other (split-window (get-largest-window) nil 'right))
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

(ert-deftest zr-erc-views-default-side-window-is-right-and-reused ()
  (zr-erc-views-test--with-module
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((origin (selected-window))
             (buffer (zr-erc-views 'notifications))
             (window (get-buffer-window buffer)))
        (should (eq (window-parameter window 'window-side) 'right))
        (should (eq (selected-window) origin))
        (should (equal (buffer-name buffer) "*ERC Views*"))
        (should (= (window-total-width window) zr-erc-views-width))
        (should (eq (zr-erc-views 'mentions) buffer))
        (should (eq (get-buffer-window buffer) window))
        (should (= (length (get-buffer-window-list buffer)) 1))))))

(ert-deftest zr-erc-views-side-window-survives-delete-other-windows-and-skips-cycling ()
  (dolist (side '(right left top bottom))
    (zr-erc-views-test--with-module
      (let* ((zr-erc-views-side side)
             (zr-erc-views-width 28)
             (zr-erc-views-height 8)
             (origin (selected-window))
             (buffer (zr-erc-views))
             (window (get-buffer-window buffer))
             (other (split-window-below)))
        (call-interactively (key-binding (kbd "C-x o")))
        (should (eq (selected-window) other))
        (call-interactively (key-binding (kbd "C-x o")))
        (should (eq (selected-window) origin))
        (call-interactively (key-binding (kbd "C-x 1")))
        (should-not (window-live-p other))
        (should (window-live-p window))
        (should (eq (window-buffer window) buffer))
        ;; Speedbar also preserves these parameters across side-window toggles.
        (window-toggle-side-windows)
        (should-not (get-buffer-window buffer))
        (window-toggle-side-windows)
        (let ((restored (get-buffer-window buffer))
              (origin (selected-window)))
          (should (window-live-p restored))
          (call-interactively (key-binding (kbd "C-x o")))
          (should (eq (selected-window) origin))
          (call-interactively (key-binding (kbd "C-x 1")))
          (should (window-live-p restored)))))))

(ert-deftest zr-erc-views-toggle-keeps-collection-and-reopens-the-selected-view ()
  (dolist (display '(side-window buffer))
    (zr-erc-views-test--with-module
      (zr-erc-views-test--with-conversation "#one"
        (switch-to-buffer (current-buffer))
        (let* ((zr-erc-views-display display)
               (origin (selected-window))
               (source (current-buffer))
               (message (zr-erc-views-test--insert "alice" "initial"))
               (position (point))
               (buffer (zr-erc-views)))
          (should (get-buffer-window buffer))
          (should (eq (buffer-local-value 'zr-erc-views--view buffer) 'rules))
          (zr-erc-views-notifications)
          (should (get-buffer-window buffer))
          ;; Hiding preserves focus even after moving away from the opener.
          (let ((other (split-window-below)))
            (select-window other)
            (zr-erc-views)
            (should (eq (selected-window) other))
            (delete-window other))
          (zr-erc-views 'notifications)
          (should (eq (zr-erc-views) buffer))
          (should-not (get-buffer-window buffer t))
          (should (buffer-live-p buffer))
          (should erc-zr-views-mode)
          (should (memq message zr-erc-views--messages))
          (should (marker-buffer (zr-erc-views--message-marker message)))
          (should (eq (selected-window) origin))
          (should (= (point) position))
          (zr-erc-views-test--insert "alice" "while hidden")
          (zr-erc-views-test--await-update)
          (should-not (get-buffer-window buffer t))
          (should (eq (zr-erc-views) buffer))
          (should (eq (selected-window) origin))
          (with-current-buffer buffer
            (should (eq zr-erc-views--view 'notifications))
            (should (string-search "while hidden" (buffer-string)))
            (should (= (point) (point-max))))
          ;; Prefix selection shows the chosen view even when already visible.
          (let ((current-prefix-arg '(4)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) "mentions")))
              (call-interactively #'zr-erc-views)))
          (should (eq (buffer-local-value 'zr-erc-views--view buffer) 'mentions))
          (select-window (get-buffer-window buffer))
          (call-interactively #'zr-erc-views)
          (should-not (get-buffer-window buffer t))
          (should (eq (selected-window) origin))
          (should (eq (current-buffer) source)))))))

(ert-deftest zr-erc-views-side-and-dimensions-are-configurable ()
  (dolist (side '(right left top bottom))
    (zr-erc-views-test--with-module
      (let* ((zr-erc-views-side side)
             (zr-erc-views-width 28)
             (zr-erc-views-height 8)
             (buffer (zr-erc-views))
             (window (get-buffer-window buffer)))
        (should (eq (window-parameter window 'window-side) side))
        (should (= (if (memq side '(left right))
                       (window-total-width window) (window-total-height window))
                   (if (memq side '(left right)) 28 8)))))))

(ert-deftest zr-erc-views-ordinary-window-and-display-buffer-rules ()
  (zr-erc-views-test--with-module
    (let* ((zr-erc-views-display 'buffer)
           (origin (selected-window))
           (buffer (zr-erc-views))
           (window (get-buffer-window buffer)))
      (should (window-live-p window))
      (should-not (window-parameter window 'window-side))
      (should (eq (selected-window) origin))
      (should (eq (get-buffer-window (zr-erc-views 'rules)) window))))
  (zr-erc-views-test--with-module
    (let* ((display-buffer-alist
            '(("\\`\\*ERC Views\\*\\'" display-buffer-at-bottom (window-height . 8))))
           (buffer (zr-erc-views))
           (window (get-buffer-window buffer)))
      (should-not (window-parameter window 'window-side))
      (should (= (window-total-height window) 8)))))

(ert-deftest zr-erc-views-ordinary-display-reuses-ordinary-windows-alongside-side-windows ()
  (zr-erc-views-test--with-module
    (let* ((zr-erc-views-side 'left)
           (zr-erc-views-width 25)
           (buffer (zr-erc-views))
           (side-window (get-buffer-window buffer))
           (zr-erc-views-display 'buffer))
      (zr-erc-views 'rules)
      (let ((window (cl-find-if-not
                     (lambda (window) (window-parameter window 'window-side))
                     (get-buffer-window-list buffer))))
        (should (window-live-p window))
        (should (eq (window-buffer side-window) buffer))
        (zr-erc-views 'rules)
        (should (= (length (get-buffer-window-list buffer)) 2))
        (should (eq (window-buffer window) buffer))))))

(ert-deftest zr-erc-views-frame-parameters-and-reuse ()
  ;; Exercise the native frame display actions with a frame factory suitable
  ;; for batch Emacs, which cannot create an additional terminal frame.
  (zr-erc-views-test--with-module
    (let ((zr-erc-views-display 'frame)
          (zr-erc-views-frame-parameters '((width . 55) (height . 24)))
          (frame (selected-frame)) parameters (created 0))
      (unwind-protect
          (let ((pop-up-frame-function
                 (lambda ()
                   (setq parameters pop-up-frame-alist created (1+ created))
                   (set-frame-parameter frame 'zr-erc-views frame)
                   frame)))
            (let ((buffer (zr-erc-views 'mentions)))
              (should (equal (alist-get 'width parameters) 55))
              (should (equal (alist-get 'height parameters) 24))
              (should (alist-get 'zr-erc-views parameters))
              (should (eq (zr-erc-views 'notifications) buffer))
              (should (= created 1))
              (should (eq (window-buffer (frame-selected-window frame)) buffer))
              (let ((other (split-window-right)))
                (set-window-buffer other (get-buffer-create "*scratch*"))
                (select-window other)
                (zr-erc-views 'rules)
                (should (= created 1))
                (should (= (length (get-buffer-window-list buffer)) 1))
                (should (eq (zr-erc-views) buffer))
                (should-not (get-buffer-window buffer))
                (should (eq (selected-window) other))
                (should (eq (zr-erc-views) buffer))
                (should (= created 1))
                (should (get-buffer-window buffer))
                (should (eq (buffer-local-value 'zr-erc-views--view buffer) 'rules)))))
        (set-frame-parameter frame 'zr-erc-views nil)))))

(ert-deftest zr-erc-views-quit-and-disable-preserve-the-buffer-lifecycle ()
  (zr-erc-views-test--with-module
    (should-not zr-erc-views--buffer)
    (zr-erc-views-test--with-conversation "#one"
      (let* ((source (current-buffer))
             (_message (zr-erc-views-test--insert "alice" "initial"))
             (view (zr-erc-views-test--open 'notifications))
             (window (selected-window)))
        (call-interactively (key-binding (kbd "q")))
        (should-not (window-live-p window))
        (should (buffer-live-p view))
        (with-current-buffer source (zr-erc-views-test--insert "alice" "while hidden"))
        (zr-erc-views-test--await-update)
        (should-not (get-buffer-window view))
        (with-current-buffer view
          (should (string-search "while hidden" (buffer-string))))
        (should (eq (zr-erc-views 'notifications) view))
        (erc-zr-views-mode -1)
        (should (get-buffer-window view))
        (with-current-buffer view
          (should (string-search "collection disabled" (buffer-string)))
          (should (string-search "No messages." (buffer-string))))))))

(ert-deftest zr-erc-views-buttons-use-original-conversation-in-side-window ()
  (zr-erc-views-test--with-module
    (zr-erc-views-test--with-conversation "#one"
      (let ((source (current-buffer)) calls)
        (unwind-protect
            (progn
              (erc-zr-link-mode 1)
              (zr-erc-views-test--insert "bot" "https://example.test/window.png")
              (zr-erc-views-test--open 'notifications)
              (cl-letf (((symbol-function 'zr-erc-link--fetch-1)
                         (lambda (item &rest _)
                           (push (list (current-buffer) (plist-get item :target)) calls))))
                (goto-char (point-min)) (search-forward "window.png") (backward-char)
                (call-interactively (key-binding (kbd "RET"))))
              (should (equal calls (list (list source "https://example.test/window.png"))))
              (goto-char (text-property-any (point-min) (point-max)
                                           'zr-erc-views-message (car zr-erc-views--messages)))
              (push-button)
              (should (eq (current-buffer) source))
              (should (eq (get-text-property (point) 'zr-erc-views-id)
                          (zr-erc-views--message-id (car zr-erc-views--messages)))))
          (erc-zr-link-mode -1))))))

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
