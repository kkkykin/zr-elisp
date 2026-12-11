;;; zr-erc-multiline-test.el --- Multiline protocol tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Set ZR_ERC_MULTILINE_TEST_PORT to test against an isolated local Ergo.
;;; Code:
(require 'ert)
(require 'zr-erc-multiline)
(require 'zr-erc-reply)
(require 'erc-fill)
(require 'zr-erc-media)
(require 'zr-erc-completion)
(require 'treesit)
(require 'org)

(defmacro zr-erc-multiline-test--with-server (&rest body)
  (declare (indent 0))
  `(with-temp-buffer
     (let ((erc-modules nil) (erc-server-auto-reconnect nil)
           (erc-send-modify-hook nil) (erc-send-post-hook nil))
       (erc-mode)
       (setq erc-server-process
             (make-pipe-process :name "multiline-test" :buffer (current-buffer) :noquery t
                                :sentinel #'ignore :filter #'ignore)
             erc-server-current-nick "me" erc-session-server "test"
             erc-server-connected t erc-default-recipients '("#test")
             erc-server-users (make-hash-table :test #'equal)
             zr-erc-multiline--caps (list "batch" "draft/multiline")
             zr-erc-multiline--offered
             (copy-tree '(("batch") ("draft/multiline" . "max-bytes=4096,max-lines=100"))))
       (erc--initialize-markers (point) nil)
       (unwind-protect
           (cl-letf (((symbol-function 'erc-server-send-queue) #'ignore)) ,@body)
         (zr-erc-multiline--flush-all)
         (when erc-server-flood-timer (cancel-timer erc-server-flood-timer))
         (delete-process erc-server-process)))))

(defun zr-erc-multiline-test--response (command args &optional text tags sender)
  "Create a response with COMMAND, ARGS, TEXT, TAGS and SENDER."
  (make-erc-response
   :sender (or sender "alice!u@host") :command command
   :command-args args :contents (or text (car (last args)))
   :unparsed (concat (and tags (concat "@" tags " "))
                     ":" (or sender "alice!u@host") " " command " "
                     (string-join args " "))))

(defun zr-erc-multiline-test--cap (command text &optional continued)
  (zr-erc-multiline--cap
   nil (zr-erc-multiline-test--response
        "CAP" (append (list "me" command) (and continued '("*")) (list text)) text)))

(ert-deftest zr-erc-multiline-capabilities-and-disable-during-negotiation ()
  (zr-erc-multiline-test--with-server
    (let ((erc-zr-multiline-mode t) sent)
      (setq zr-erc-multiline--caps nil zr-erc-multiline--offered nil
            zr-erc-multiline--buffers (list (current-buffer)))
      (cl-letf (((symbol-function 'erc-server-send)
                 (lambda (line &rest _) (push line sent))))
        (zr-erc-multiline--negotiate)
        (should (equal (reverse sent) '("CAP LS 302" "CAP LIST")))
        (zr-erc-multiline-test--cap "LS" "draft/multiline=max-bytes=4096,max-lines=100" t)
        (should (= 2 (length sent)))
        (zr-erc-multiline-test--cap "LS" "batch echo-message")
        (should (equal (car sent) "CAP REQ :batch"))
        (zr-erc-multiline-test--cap "ACK" "batch")
        (should (equal (car sent) "CAP REQ :draft/multiline"))
        (setq erc-zr-multiline-mode nil)
        (zr-erc-multiline--unregister)
        (zr-erc-multiline-test--cap "ACK" "draft/multiline")
        (should (equal (car sent) "CAP REQ :-draft/multiline"))
        (zr-erc-multiline-test--cap "ACK" "-draft/multiline")
        (should (equal zr-erc-multiline--caps '("batch")))
        (should-not zr-erc-multiline--pending)))))

(ert-deftest zr-erc-multiline-capability-removal-and-reoffer ()
  (zr-erc-multiline-test--with-server
    (let ((erc-zr-multiline-mode t) sent)
      (setq zr-erc-multiline--buffers (list (current-buffer)))
      (cl-letf (((symbol-function 'erc-server-send)
                 (lambda (line &rest _) (push line sent))))
        (zr-erc-multiline-test--cap "LIST" "batch draft/multiline echo-message")
        (should (member "echo-message" zr-erc-multiline--caps))
        (zr-erc-multiline-test--cap "DEL" "draft/multiline")
        (should-not (zr-erc-multiline--active-p))
        (zr-erc-multiline-test--cap "NEW" "draft/multiline=max-bytes=100,max-lines=2")
        (should (equal sent '("CAP REQ :draft/multiline")))
        (zr-erc-multiline-test--cap "NAK" "draft/multiline")
        (should-not (zr-erc-multiline--active-p))
        (should-not zr-erc-multiline--pending)
        (zr-erc-multiline--reset)
        (should-not zr-erc-multiline--caps)))))

(ert-deftest zr-erc-multiline-lossless-unicode-fragments ()
  (zr-erc-multiline-test--with-server
    (let* ((erc-split-line-length 10)
           (text "\n你好 世界🙂  尾\n\nend\n")
           (parts (zr-erc-multiline--fragments text "#test")))
      (should (equal
               (apply #'concat
                      (cl-loop for part in parts for i from 0
                               collect (concat (and (> i 0) (not (cdr part)) "\n")
                                               (car part))))
               text))
      (should (cl-some #'cdr parts))
      (dolist (part parts)
        (should (<= (string-bytes (encode-coding-string (car part) 'utf-8)) 10))
        (should-not (and (cdr part) (string-empty-p (car part))))))))

(ert-deftest zr-erc-multiline-prompt-queue-and-hard-newlines ()
  (zr-erc-multiline-test--with-server
    (let ((erc-accidental-paste-threshold-seconds nil)
          (erc-fill-function #'erc-fill-variable)
          (erc-fill-column 80))
      (erc-zr-multiline-mode 1)
      (add-hook 'erc-send-modify-hook #'erc-fill nil t)
      (erc-server-send "PRIVMSG #test :older")
      (goto-char (point-max))
      (insert "first\n\n  indented\nlast\n")
      (erc-send-current-line)
      (should (= (length erc-server-flood-queue) 2))
      (let* ((wire (mapcar (lambda (line) (concat line "\r\n"))
                           (split-string (apply #'concat (mapcar #'car erc-server-flood-queue))
                                         "\r\n" t)))
             (id (progn (string-match "BATCH [+]\\([^ ]+\\)" (nth 1 wire))
                        (match-string 1 (nth 1 wire)))))
        (should (equal (car wire) "PRIVMSG #test :older\r\n"))
        (should (equal (nth 2 wire) (concat "@batch=" id " PRIVMSG #test :first\r\n")))
        (should (equal (nth 3 wire) (concat "@batch=" id " PRIVMSG #test :\r\n")))
        (should (equal (nth 4 wire) (concat "@batch=" id " PRIVMSG #test :  indented\r\n")))
        (should (equal (nth 6 wire) (concat "@batch=" id " PRIVMSG #test :\r\n")))
        (should (equal (nth 7 wire) (concat "BATCH -" id "\r\n"))))
      (should (string-match-p "first\n\n[ ]*indented\n[ ]*last\n\n" (buffer-string)))
      (should (string-empty-p (erc-user-input)))
      (erc-zr-multiline-mode -1))))

(ert-deftest zr-erc-multiline-wrap-incoming-and-local-echo ()
  (dolist (outgoing '(nil t))
    (zr-erc-multiline-test--with-server
      (let ((erc-fill-mode t)
            (erc--fill-wrap-scrolltobottom-exempt-p t)
            (erc-fill-wrap-merge nil)
            (text "first\n\n  second\nlast\n"))
        (erc-fill-wrap-mode 1)
        (erc-zr-multiline-mode 1)
        (add-hook 'erc-insert-modify-hook #'erc-fill nil t)
        (add-hook 'erc-send-modify-hook #'erc-fill nil t)
        (if outgoing
            (let ((inhibit-read-only t))
              (zr-erc-multiline--send (make-erc-input :string text :sendp t :insertp t)))
          (let ((erc--msg-props
                 (map-into `((erc--msg . PRIVMSG) (erc--spkr . "alice")
                             (erc--pfx . ,#'erc--pfx-skip-spkr-fwd)
                             (erc--ts . ,(current-time)))
                           'hash-table)))
            (erc-insert-line
             (concat "<" (propertize "alice" 'erc--speaker "alice") "> "
                     (zr-erc-multiline--hard-newlines text) "\n")
             (current-buffer))))
        (let* ((end (marker-position erc-insert-marker))
               (original (buffer-substring-no-properties (point-min) end)))
          (should (string-suffix-p (concat text "\n") original))
          (dotimes (_ 2)
            (save-excursion
              (goto-char (point-min))
              (search-forward "first\n" end)
              (while (< (point) (1- end))
                (should (equal (get-char-property (point) 'line-prefix)
                               '(space :width erc-fill--wrap-value)))
                (forward-line)))
            (erc-fill-wrap-refill-buffer nil))
          (should (equal (buffer-substring-no-properties (point-min) end) original)))
        (erc-zr-multiline-mode -1)
        (should-not (memq #'zr-erc--align-wrap-lines erc-insert-post-hook))
        (should-not (memq #'zr-erc--align-wrap-lines erc-send-post-hook))))))

(ert-deftest zr-erc-multiline-over-limit-keeps-prompt-and-sends-nothing ()
  (zr-erc-multiline-test--with-server
    (let ((erc-accidental-paste-threshold-seconds nil))
      (erc-zr-multiline-mode 1)
      (setq zr-erc-multiline--offered '(("draft/multiline" . "max-bytes=5,max-lines=2")))
      (goto-char (point-max))
      (insert "你好\nend")
      (should-error (erc-send-current-line) :type 'user-error)
      (should (equal (erc-user-input) "你好\nend"))
      (should-not erc-server-flood-queue)
      (setq zr-erc-multiline--offered '(("draft/multiline" . "max-bytes=100,max-lines=2")))
      (delete-region erc-input-marker (point-max))
      (insert "one\n\nthree")
      (should-error (erc-send-current-line) :type 'user-error)
      (should (equal (erc-user-input) "one\n\nthree"))
      (should-not erc-server-flood-queue)
      (erc-zr-multiline-mode -1))))

(ert-deftest zr-erc-multiline-command-lines-inside-chat-are-literal ()
  (zr-erc-multiline-test--with-server
    (let ((erc-accidental-paste-threshold-seconds nil))
      (erc-zr-multiline-mode 1)
      (goto-char (point-max))
      (insert "example commands:\n/join #example\n/me waves")
      (erc-send-current-line)
      (should (= (length erc-server-flood-queue) 1))
      (should (string-match-p "PRIVMSG #test :/join #example\r\n" (caar erc-server-flood-queue)))
      (should (string-match-p "PRIVMSG #test :/me waves\r\n" (caar erc-server-flood-queue)))
      (erc-zr-multiline-mode -1))))

(ert-deftest zr-erc-multiline-buffer-scope-and-hook-restoration ()
  (zr-erc-multiline-test--with-server
    (let ((original-review erc--input-review-functions)
          (original-check erc--check-prompt-input-functions)
          (server (current-buffer))
          (process erc-server-process))
      (erc-zr-multiline-mode 1)
      (with-temp-buffer
        (let ((erc-modules nil)) (erc-mode))
        (setq erc-server-process process erc-default-recipients '("#other"))
        (should-not (zr-erc-multiline--active-p))
        (erc-zr-multiline-mode 1)
        (should (zr-erc-multiline--active-p))
        (with-current-buffer server (erc-zr-multiline-mode -1))
        (should (zr-erc-multiline--active-p))
        (erc-zr-multiline-mode -1))
      (should (equal erc--input-review-functions original-review))
      (should (equal erc--check-prompt-input-functions original-check))
      (should-not (local-variable-p 'erc--input-review-functions))
      (should-not (local-variable-p 'erc--check-prompt-input-functions))
      (should (equal zr-erc-multiline--pending '("-draft/multiline"))))))

(ert-deftest zr-erc-multiline-outgoing-reply-tags-and-echo ()
  (zr-erc-multiline-test--with-server
    (let ((erc-zr-reply-mode t)
          (zr-erc-reply--outgoing '("#test" . "parent; id"))
          (zr-erc-message-tag-send-remap '(("+reply" . "+draft/reply")))
          (zr-erc-multiline--serial 0)
          displayed)
      (erc-zr-multiline-mode 1)
      (push "echo-message" zr-erc-multiline--caps)
      (cl-letf (((symbol-function 'erc-display-msg) (lambda (text) (push text displayed))))
        (zr-erc-multiline--send (make-erc-input :string "one\ntwo" :sendp t :insertp t)))
      (should-not displayed)
      (should (equal (mapcar #'car erc-server-flood-queue)
                     (list (concat "@+draft/reply=parent\\:\\sid BATCH +zr1 draft/multiline #test\r\n"
                                   "@batch=zr1 PRIVMSG #test :one\r\n"
                                   "@batch=zr1 PRIVMSG #test :two\r\n" "BATCH -zr1\r\n"))))
      (erc-zr-multiline-mode -1))))

(ert-deftest zr-erc-multiline-receive-interleaved-batches-and-metadata ()
  (zr-erc-multiline-test--with-server
    (let (delivered)
      (cl-letf (((symbol-function 'zr-erc-multiline--deliver)
                 (lambda (_process parsed) (push parsed delivered))))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response
                                     "BATCH" '("+a" "draft/multiline" "#test") nil
                                     "msgid=whole;+draft/reply=parent;time=2026-12-09T12:00:00Z"))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response
                                     "BATCH" '("+b" "draft/multiline" "#other")))
        (dolist (part '(("one" "batch=a") ("" "batch=a")
                        ("two" "batch=a") ("续" "batch=a;draft/multiline-concat")))
          (should (zr-erc-multiline--receive
                   nil (zr-erc-multiline-test--response "PRIVMSG" (list "#test" (car part))
                                                       (car part) (cadr part)))))
        (should-not (zr-erc-multiline--receive
                     nil (zr-erc-multiline-test--response "PRIVMSG" '("#test" "ordinary"))))
        (zr-erc-multiline--receive nil (zr-erc-multiline-test--response
                                      "NOTICE" '("#other" "notice") "notice" "batch=b"))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response "BATCH" '("-b")))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response "BATCH" '("-a")))
        (should (= (length delivered) 2))
        (should (equal (erc-response.contents (car delivered)) "one\n\ntwo续"))
        (should (equal (zr-erc-message-ids (car delivered)) '("whole")))
        (should (equal (cdr (assoc "+reply" (zr-erc-message-tags (car delivered)))) "parent"))
        (should (equal (erc-response.command (cadr delivered)) "NOTICE"))
        (should (= (hash-table-count zr-erc-multiline--batches) 0))))))

(ert-deftest zr-erc-multiline-malformed-and-oversized-retain-originals ()
  (zr-erc-multiline-test--with-server
    (let ((zr-erc-multiline-max-bytes 3) delivered)
      (cl-letf (((symbol-function 'zr-erc-multiline--deliver)
                 (lambda (_process parsed) (push parsed delivered))))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response
                                     "BATCH" '("+a" "draft/multiline" "#test")))
        (zr-erc-multiline--receive nil (zr-erc-multiline-test--response
                                      "PRIVMSG" '("#test" "four") "four" "batch=a"))
        (should (equal (erc-response.contents (car delivered)) "four"))
        (should-not (zr-erc-response-p (car delivered)))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response
                                     "BATCH" '("+b" "draft/multiline" "#test")))
        (should-not (zr-erc-multiline--receive
                     nil (zr-erc-multiline-test--response
                          "PRIVMSG" '("#test" "bad") "bad" "batch=b;draft/multiline-concat")))
        (should (= (hash-table-count zr-erc-multiline--batches) 0))
        (should-not (zr-erc-multiline--batch
                     nil (zr-erc-multiline-test--response "BATCH" '("+outer" "chathistory"))))))))

(ert-deftest zr-erc-multiline-timeout-and-disconnect-flush ()
  (zr-erc-multiline-test--with-server
    (let ((zr-erc-multiline-timeout 0.01) delivered)
      (cl-letf (((symbol-function 'zr-erc-multiline--deliver)
                 (lambda (_process parsed) (push parsed delivered))))
        (zr-erc-multiline--batch nil (zr-erc-multiline-test--response
                                     "BATCH" '("+a" "draft/multiline" "#test")))
        (zr-erc-multiline--receive nil (zr-erc-multiline-test--response
                                      "PRIVMSG" '("#test" "unfinished") "unfinished" "batch=a"))
        (let ((deadline (+ (float-time) 1)))
          (while (and (null delivered) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (should (equal (erc-response.contents (car delivered)) "unfinished"))
        (should (= (hash-table-count zr-erc-multiline--batches) 0))
        (zr-erc-multiline--reset)
        (should-not zr-erc-multiline--caps)))))

(ert-deftest zr-erc-multiline-compose-local-keymap-return-and-reuse ()
  (zr-erc-multiline-test--with-server
    (let ((source (current-buffer)) editor)
      (should (eq (lookup-key erc-mode-map (kbd "M-RET")) #'zr-erc-context-action))
      (should-error (zr-erc-context-action) :type 'user-error)
      (erc-zr-multiline-mode 1)
      (should (eq (key-binding (kbd "M-RET")) #'zr-erc-context-action))
      (goto-char (point-max))
      (insert "draft\n  tail\n")
      (backward-char 3)
      (save-window-excursion
        (save-current-buffer
          (call-interactively (key-binding (kbd "M-RET")))
          (setq editor (buffer-local-value 'zr-erc-multiline--compose-buffer source)))
        (with-current-buffer editor
          (should (eq major-mode 'org-mode))
          (should (eq zr-erc-input-source source))
          (should (eq (key-binding (kbd "C-x C-s")) #'zr-erc-multiline-compose-finish))
          (should (string-match-p "C-x C-s" header-line-format))
          (dolist (key '("TAB" "M-RET" "C-M-i" "C-c C-c" "C-c C-k" "C-c C-s"))
            (let ((expected (let ((zr-erc-multiline-compose-mode nil))
                              (key-binding (kbd key)))))
              (should (eq (key-binding (kbd key)) expected))))
          (should (equal (buffer-string) "draft\n  tail\n"))
          (should (= (point) (- (point-max) 3)))
          (goto-char (point-max))
          (insert (propertize "@{abc}" 'zr-erc-mention '(:text "{abc}" :label "Alias"))))
        (save-current-buffer (should (eq (zr-erc-multiline-edit) editor)))
        (should (equal (erc-user-input) "draft\n  tail\n"))
        (with-current-buffer editor
          (call-interactively (key-binding (kbd "C-x C-s")))))
      (should-not (buffer-live-p editor))
      (should-not zr-erc-multiline--compose-buffer)
      (should (equal (erc-user-input) "draft\n  tail\n@{abc}"))
      (should (equal (get-text-property (1- (point-max)) 'zr-erc-mention)
                     '(:text "{abc}" :label "Alias")))
      (should-not erc-server-flood-queue)
      (erc-zr-multiline-mode -1)
      (should (eq (key-binding (kbd "M-RET")) #'zr-erc-context-action))
      (should-error (zr-erc-context-action) :type 'user-error))))

(ert-deftest zr-erc-context-action-history-sends-input-as-reply ()
  (zr-erc-multiline-test--with-server
    (setq erc-channel-users (make-hash-table :test #'equal))
    (erc-display-message nil nil (current-buffer)
                         (propertize "previous message" 'zr-erc-reply-msgid "original"
                                     'zr-erc-reply-summary "Alice: previous message"))
    (goto-char (point-max)) (insert "/join #literal-reply")
    (goto-char (point-min))
    (search-forward "previous message") (backward-char 1)
    (unwind-protect
        (progn
          (erc-zr-reply-mode 1)
          (setq zr-erc-reply--caps (list "message-tags"))
          (should-not erc-zr-multiline-mode)
          (call-interactively (key-binding (kbd "M-RET"))))
      (erc-zr-reply-mode -1)
      (zr-erc-reply--reset))
    (should (string-empty-p (erc-user-input)))
    (should (equal (caar erc-server-flood-queue)
                   "@+reply=original PRIVMSG #test :/join #literal-reply\r\n"))
    (should-not (buffer-live-p zr-erc-multiline--compose-buffer))
    (should-not (memq #'zr-erc-reply--reply-at-point
                      (default-value 'zr-erc-context-action-functions)))))

(ert-deftest zr-erc-reply-compose-then-send-multiline ()
  (dolist (echo '(nil t))
    (zr-erc-multiline-test--with-server
      (setq erc-channel-users (make-hash-table :test #'equal))
      (erc-zr-multiline-mode 1)
      (unwind-protect
          (progn
            (erc-zr-reply-mode 1)
            (setq zr-erc-reply--caps (append '("message-tags") (and echo '("echo-message"))))
            (when echo (push "echo-message" zr-erc-multiline--caps))
            (erc-display-message nil nil (current-buffer)
                                 (propertize "previous message" 'zr-erc-reply-msgid "original"
                                             'zr-erc-reply-summary "Alice: previous message"))
            (goto-char (point-max)) (insert "draft")
            (let ((source (current-buffer)) editor
                  (text "/join #literal\n\n你好\nlast\n") completed)
              (save-window-excursion
                (save-current-buffer
                  (call-interactively (key-binding (kbd "M-RET")))
                  (setq editor (buffer-local-value 'zr-erc-multiline--compose-buffer source)))
                (with-current-buffer editor
                  (erase-buffer) (insert text)
                  (call-interactively (key-binding (kbd "C-x C-s")))))
              (should-not (buffer-live-p editor))
              (should (equal (erc-user-input) text))
              (should-not erc-server-flood-queue)
              (goto-char (point-min)) (search-forward "previous message") (backward-char)
              (let ((original-point (point))
                    (erc-send-completed-hook (list (lambda (body) (setq completed body)))))
                (call-interactively (key-binding (kbd "M-RET")))
                (should (= (point) original-point)))
              (should (equal completed text))
              (should (string-empty-p (erc-user-input)))
              (should (= 1 (length erc-server-flood-queue)))
              (should (string-prefix-p "@+reply=original BATCH +" (caar erc-server-flood-queue)))
              (should (string-match-p "PRIVMSG #test :/join #literal\r\n"
                                      (caar erc-server-flood-queue)))
              (should (string-match-p "PRIVMSG #test :\r\nBATCH -"
                                      (caar erc-server-flood-queue)))
              (should (= (how-many "^<me> /join #literal" (point-min) erc-insert-marker)
                         (if echo 0 1)))))
        (erc-zr-reply-mode -1)
        (zr-erc-reply--reset)
        (erc-zr-multiline-mode -1)))))

(ert-deftest zr-erc-reply-invalid-input-retains-draft ()
  (zr-erc-multiline-test--with-server
    (let ((erc-zr-reply-mode t))
      (setq zr-erc-reply--caps '("message-tags"))
      (erc-display-message nil nil (current-buffer)
                           (propertize "previous message" 'zr-erc-reply-msgid "original"))
      (goto-char (point-max)) (insert " \n\t")
      (goto-char (point-min)) (search-forward "previous message") (backward-char)
      (should-error (zr-erc-reply) :type 'user-error)
      (should (equal (erc-user-input) " \n\t"))
      (save-excursion
        (goto-char erc-input-marker)
        (delete-region (point) (point-max))
        (insert "keep this draft"))
      (setq zr-erc-reply--caps nil)
      (should-error (zr-erc-reply) :type 'user-error)
      (setq zr-erc-reply--caps '("message-tags"))
      (let ((inhibit-read-only t))
        (remove-text-properties (point-min) erc-insert-marker '(zr-erc-reply-msgid nil)))
      (should-error (zr-erc-reply) :type 'user-error)
      (should (equal (erc-user-input) "keep this draft"))
      (should-not erc-server-flood-queue))))

(ert-deftest zr-erc-reply-send-error-or-quit-restores-draft ()
  (dolist (failure '(error quit))
    (zr-erc-multiline-test--with-server
      (let ((erc-zr-reply-mode t)
            (text (propertize "/literal reply" 'zr-erc-mention '(:label "Alias")))
            (erc-pre-send-functions
             (list (lambda (_state) (signal failure '("Send interrupted"))))))
        (setq zr-erc-reply--caps '("message-tags"))
        (erc-display-message nil nil (current-buffer)
                             (propertize "previous message" 'zr-erc-reply-msgid "original"))
        (goto-char (point-max)) (insert text)
        (goto-char (point-min)) (search-forward "previous message") (backward-char)
        (save-restriction
          (narrow-to-region (point-min) erc-insert-marker)
          (let ((original-point (point))
                (original-end (point-max)))
            (should (eq (condition-case err (zr-erc-reply) ((error quit) (car err))) failure))
            (should (= (point) original-point))
            (should (= (point-max) original-end))))
        (should (equal-including-properties
                 (buffer-substring erc-input-marker (point-max)) text))
        (should-not erc-server-flood-queue)))))

(ert-deftest zr-erc-reply-over-limit-retains-draft-for-retry ()
  (zr-erc-multiline-test--with-server
    (let ((erc-zr-reply-mode t))
      (setq zr-erc-reply--caps '("message-tags")
            erc-channel-users (make-hash-table :test #'equal))
      (erc-zr-multiline-mode 1)
      (unwind-protect
          (progn
            (erc-display-message nil nil (current-buffer)
                                 (propertize "previous message" 'zr-erc-reply-msgid "original"))
            (goto-char (point-max)) (insert "one\ntwo")
            (goto-char (point-min)) (search-forward "previous message") (backward-char)
            (setq zr-erc-multiline--offered '(("draft/multiline" . "max-bytes=5,max-lines=2")))
            (should-error (zr-erc-reply) :type 'user-error)
            (should (equal (erc-user-input) "one\ntwo"))
            (should-not erc-server-flood-queue)
            (setq zr-erc-multiline--offered '(("draft/multiline" . "max-bytes=100,max-lines=2")))
            (zr-erc-reply)
            (should (string-empty-p (erc-user-input)))
            (should (= 1 (length erc-server-flood-queue)))
            (should (string-prefix-p "@+reply=original BATCH +" (caar erc-server-flood-queue))))
        (erc-zr-multiline-mode -1)))))

(ert-deftest zr-erc-reply-region-quote-multiline-batch-and-limit ()
  (zr-erc-multiline-test--with-server
    (let ((erc-zr-reply-mode t) (transient-mark-mode t)
          (zr-erc-reply-region-quote "[quote]")
          (original "previous message\n\n  第二行"))
      (setq zr-erc-reply--caps '("message-tags")
            erc-channel-users (make-hash-table :test #'equal))
      (erc-zr-multiline-mode 1)
      (unwind-protect
          (progn
            (erc-display-message nil nil (current-buffer)
                                 (propertize original 'zr-erc-reply-msgid "original"))
            (goto-char (point-max))
            (insert "reply\n[quote]")
            (goto-char (point-min))
            (search-forward original)
            (set-mark (- (point) (length original)))
            (setq mark-active t
                  zr-erc-multiline--offered
                  '(("draft/multiline" . "max-bytes=16,max-lines=4")))
            (should-error (zr-erc-reply) :type 'user-error)
            (should (equal (erc-user-input) "reply\n[quote]"))
            (should-not erc-server-flood-queue)
            (setq zr-erc-multiline--offered
                  '(("draft/multiline" . "max-bytes=100,max-lines=4")))
            (let* (completed
                   (erc-send-completed-hook
                    (list (lambda (text) (setq completed text)))))
              (zr-erc-reply)
              (should (equal completed "reply\n> previous message\n> \n>   第二行")))
            (should (string-empty-p (erc-user-input)))
            (should (= 1 (length erc-server-flood-queue)))
            (let ((wire (caar erc-server-flood-queue)))
              (should (string-prefix-p "@+reply=original BATCH +" wire))
              (should (equal
                       (cl-loop for line in (split-string wire "\r\n" t)
                                when (string-match " PRIVMSG #test :\\(.*\\)\\'" line)
                                collect (match-string 1 line))
                       '("reply" "> previous message" "> " ">   第二行")))))
        (erc-zr-multiline-mode -1)))))

(ert-deftest zr-erc-reply-completion-error-keeps-sent-input-cleared ()
  (zr-erc-multiline-test--with-server
    (setq erc-channel-users (make-hash-table :test #'equal))
    (unwind-protect
        (progn
          (erc-zr-reply-mode 1)
          (setq zr-erc-reply--caps '("message-tags"))
          (erc-display-message nil nil (current-buffer)
                               (propertize "previous message" 'zr-erc-reply-msgid "original"))
          (goto-char (point-max)) (insert "already sent")
          (goto-char (point-min)) (search-forward "previous message") (backward-char)
          (let ((erc-send-completed-hook (list (lambda (_text) (error "Completion failed")))))
            (should-error (zr-erc-reply) :type 'error))
          (should (string-empty-p (erc-user-input)))
          (should (equal (mapcar #'car erc-server-flood-queue)
                         '("@+reply=original PRIVMSG #test :already sent\r\n"))))
      (erc-zr-reply-mode -1)
      (zr-erc-reply--reset))))

(ert-deftest zr-erc-context-action-custom-handler-and-prompt-boundaries ()
  (zr-erc-multiline-test--with-server
    (erc-zr-multiline-mode 1)
    (goto-char erc-insert-marker)
    (should-error (zr-erc-context-action) :type 'user-error)
    (goto-char erc-input-marker)
    (let* ((current-prefix-arg '(4)) seen skipped
           (handler (lambda () (setq seen current-prefix-arg) t))
           (later (lambda () (setq skipped t))))
      (unwind-protect
          (progn
            (add-hook 'zr-erc-context-action-functions later 10 t)
            (add-hook 'zr-erc-context-action-functions handler nil t)
            (zr-erc-context-action)
            (should (equal seen '(4)))
            (should-not skipped))
        (remove-hook 'zr-erc-context-action-functions handler t)
        (remove-hook 'zr-erc-context-action-functions later t)))
    (should-not erc-server-flood-queue)
    (should-not (buffer-live-p zr-erc-multiline--compose-buffer))
    (erc-zr-multiline-mode -1))
  (with-temp-buffer
    (should-error (zr-erc-context-action) :type 'user-error)))

(ert-deftest zr-erc-multiline-compose-finish-detects-conflicts ()
  (zr-erc-multiline-test--with-server
    (let ((source (current-buffer)) editor)
      (erc-zr-multiline-mode 1)
      (goto-char (point-max)) (insert "original")
      (save-window-excursion
        (save-current-buffer (setq editor (zr-erc-multiline-edit)))
        (insert " changed elsewhere")
        (with-current-buffer editor
          (insert "edited ")
          (should-error (zr-erc-multiline-compose-finish) :type 'user-error))
        (should (buffer-live-p editor))
        (should (equal (erc-user-input) "original changed elsewhere"))
        (setq erc-default-recipients '("#other"))
        (with-current-buffer editor
          (should-error (zr-erc-multiline-compose-finish) :type 'user-error)
          (zr-erc-multiline-compose-cancel)))
      (should (equal (erc-user-input) "original changed elsewhere"))
      (should-not (buffer-live-p editor))
      (should-not erc-server-flood-queue)
      (with-current-buffer source (erc-zr-multiline-mode -1)))))

(ert-deftest zr-erc-multiline-compose-uses-source-completion-rules-and-members ()
  (zr-erc-multiline-test--with-server
    (erc-zr-multiline-mode 1)
    (setq-local zr-erc-completion-rules
                '((:source sender :regexp "\\`\\(.+\\)-\\([0-9A-Z]+\\)/qqofficial\\'"
                   :groups (1 2) :insert "{\\2}" :label "\\1")))
    (erc-display-message
     nil nil (current-buffer)
     (propertize "<relay> previous message"
                 'zr-erc-completion-context '(:sender "Alias-ABC123/qqofficial")))
    (setq erc-channel-users (make-hash-table :test #'equal))
    (puthash "alice" (cons (make-erc-server-user :nickname "Alice")
                           (make-erc-channel-user)) erc-channel-users)
    (goto-char (point-max)) (insert "@Ali")
    (let (editor)
      (save-window-excursion
        (save-current-buffer (setq editor (zr-erc-multiline-edit)))
        (with-current-buffer editor
          (goto-char (point-max))
          (call-interactively (key-binding (kbd "C-M-i")))
          (should (equal (buffer-string) "@{ABC123}"))
          (should (equal (get-text-property 2 'zr-erc-mention)
                         '(:text "{ABC123}" :label "Alias")))
          (erase-buffer) (insert "hello Ali")
          (call-interactively (key-binding (kbd "C-M-i")))
          (should (equal (buffer-string) "hello Alice"))
          (zr-erc-multiline-compose-finish)))
      (should (equal (erc-user-input) "hello Alice")))
    (erc-zr-multiline-mode -1)))

(ert-deftest zr-erc-multiline-compose-async-upload-inserts-at-captured-point ()
  (let ((file (make-temp-file "erc-compose-upload-")))
    (unwind-protect
        (zr-erc-multiline-test--with-server
          (let ((source (current-buffer)) callback backend-buffer editor job)
            (erc-zr-multiline-mode 1)
            (setq-local zr-erc-media-auto-send t
                        zr-erc-media-link-format
                        (lambda (url file)
                          (format "[%s](%s)" (file-name-nondirectory file) url))
                        zr-upload-backend-rules '((".*" custom))
                        zr-upload-backends
                        `((custom . ,(lambda (_file done)
                                       (setq callback done backend-buffer (current-buffer))
                                       #'ignore))))
            (goto-char (point-max)) (insert "original")
            (save-window-excursion
              (save-current-buffer (setq editor (zr-erc-multiline-edit)))
              (with-current-buffer editor
                (should zr-erc-media--yank-state)
                (erase-buffer) (insert "before after")
                (goto-char 8)
                (setq job (zr-erc-media-upload-file file))
                (should (eq (zr-erc-media--job-conversation job) source))
                (should-not (zr-erc-media--job-auto-send job))
                (should-error (zr-erc-multiline-compose-finish) :type 'user-error)
                (should-error (zr-erc-multiline-compose-org) :type 'user-error)
                (goto-char (point-max)) (insert " tail"))
              (should (eq backend-buffer source))
              (with-temp-buffer (funcall callback "https://example.test/file" nil))
              (with-current-buffer editor
                (should (equal (buffer-string)
                               (format "before [%s](https://example.test/file) after tail"
                                       (file-name-nondirectory file))))
                (should-not zr-erc-media--jobs)
                (should-not (marker-buffer (zr-erc-media--job-position job)))
                (zr-erc-multiline-compose-cancel)))
            (should (equal (erc-user-input) "original"))
            (should-not erc-server-flood-queue)
            (erc-zr-multiline-mode -1)))
      (delete-file file))))

(ert-deftest zr-erc-multiline-compose-cancel-stops-upload-and-late-callback ()
  (let ((file (make-temp-file "erc-compose-cancel-")))
    (unwind-protect
        (zr-erc-multiline-test--with-server
          (let (callback editor job cancelled)
            (erc-zr-multiline-mode 1)
            (setq-local zr-upload-backend-rules '((".*" custom))
                        zr-upload-backends
                        `((custom . ,(lambda (_file done)
                                       (setq callback done)
                                       (lambda () (setq cancelled t))))))
            (goto-char (point-max)) (insert "original")
            (save-window-excursion
              (save-current-buffer (setq editor (zr-erc-multiline-edit)))
              (with-current-buffer editor
                (setq job (zr-erc-media-upload-file file))
                (zr-erc-multiline-compose-cancel)))
            (should cancelled)
            (should (zr-erc-media--job-done job))
            (funcall callback "https://example.test/late" nil)
            (should (equal (erc-user-input) "original"))
            (should-not erc-server-flood-queue)
            (erc-zr-multiline-mode -1)))
      (delete-file file))))

(ert-deftest zr-erc-multiline-compose-markdown-missing-grammar-keeps-draft ()
  (zr-erc-multiline-test--with-server
    (erc-zr-multiline-mode 1)
    (goto-char (point-max)) (insert "**original**")
    (setq-local zr-erc-multiline-compose-method #'zr-erc-multiline-compose-markdown)
    (skip-unless (require 'markdown-ts-mode nil t))
    (cl-letf (((symbol-function 'treesit-ready-p) (lambda (&rest _) nil)))
      (should-error (zr-erc-multiline-edit) :type 'user-error))
    (should (equal (erc-user-input) "**original**"))
    (should-not (buffer-live-p zr-erc-multiline--compose-buffer))
    (erc-zr-multiline-mode -1)))

(ert-deftest zr-erc-multiline-compose-markdown-preserves-upload-and-completion ()
  (let ((treesit-extra-load-path
         (append (when-let* ((directory (getenv "ZR_ERC_COMPOSE_TEST_GRAMMAR_DIRECTORY")))
                   (list directory)) treesit-extra-load-path))
        (file (make-temp-file "erc-compose-markdown-")))
    (unwind-protect
        (progn
          (skip-unless (require 'markdown-ts-mode nil t))
          (skip-unless (treesit-ready-p '(markdown markdown-inline) t))
          (zr-erc-multiline-test--with-server
            (let ((source (current-buffer)) editor)
              (erc-zr-multiline-mode 1)
              (setq-local zr-erc-completion-rules '((:source sender))
                          zr-erc-multiline-compose-method #'zr-erc-multiline-compose-markdown
                          zr-upload-backend-rules '((".*" custom))
                          zr-upload-backends
                          `((custom . ,(lambda (_file done)
                                         (funcall done "https://example.test/file" nil)
                                         #'ignore))))
              (erc-display-message nil nil source
                                   (propertize "<alice> previous"
                                               'zr-erc-completion-context '(:sender "Alice")))
              (goto-char (point-max)) (insert "# Title\n\n@Al")
              (save-window-excursion
                (save-current-buffer (setq editor (zr-erc-multiline-edit)))
                (with-current-buffer editor
                  (should (eq major-mode 'markdown-ts-mode))
                  (zr-erc-multiline-compose-org)
                  (should (eq major-mode 'org-mode))
                  (zr-erc-multiline-compose-markdown)
                  (should (eq major-mode 'markdown-ts-mode))
                  (should (eq zr-erc-input-source source))
                  (should zr-erc-multiline-compose-mode)
                  (should zr-erc-media--yank-state)
                  (goto-char (point-max))
                  (call-interactively (key-binding (kbd "C-M-i")))
                  (should (equal (buffer-string) "# Title\n\n@Alice"))
                  (insert "\n")
                  (zr-erc-media-upload-file file)
                  (should (string-suffix-p "\nhttps://example.test/file" (buffer-string)))
                  (font-lock-ensure)
                  (zr-erc-multiline-compose-finish)))
              (should (equal (erc-user-input) "# Title\n\n@Alice\nhttps://example.test/file"))
              (erc-zr-multiline-mode -1))))
      (delete-file file))))

(defun zr-erc-multiline-test--wait (predicate)
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.03))
    (should (funcall predicate))))

(defun zr-erc-multiline-test--position (buffer text)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (when (search-forward text nil t) (match-beginning 0)))))

(ert-deftest zr-erc-multiline-live-ergo ()
  (skip-unless (getenv "ZR_ERC_MULTILINE_TEST_PORT"))
  (let ((erc-modules '(fill networks zr-multiline))
        (erc-fill-function #'erc-fill-variable)
        (erc-fill-column 1000)
        (erc-server-auto-reconnect nil)
        (erc-accidental-paste-threshold-seconds nil)
        (erc-server-flood-penalty 0)
        (erc-prompt-for-password nil)
        (erc-debug-irc-protocol t)
        (port (string-to-number (getenv "ZR_ERC_MULTILINE_TEST_PORT")))
        (channel (format "#zr-multiline-%x" (random most-positive-fixnum)))
        (old-buffers (buffer-list))
        alice bob ap bp a b)
    (unwind-protect
        (progn
          (erc-zr-reply-mode 1)
          (setq alice (erc :server "127.0.0.1" :port port :nick "ml-alice" :full-name "Multiline test")
                bob (erc :server "127.0.0.1" :port port :nick "ml-bob" :full-name "Multiline test")
                ap (buffer-local-value 'erc-server-process alice)
                bp (buffer-local-value 'erc-server-process bob))
          (zr-erc-multiline-test--wait
           (lambda () (and (with-current-buffer alice (zr-erc-reply--cap-p "echo-message"))
                           (with-current-buffer bob (zr-erc-reply--cap-p "echo-message")))))
          (with-current-buffer alice (erc-cmd-JOIN channel))
          (with-current-buffer bob (erc-cmd-JOIN channel))
          (zr-erc-multiline-test--wait
           (lambda () (and (setq a (erc-get-buffer channel ap))
                           (setq b (erc-get-buffer channel bp)))))
          ;; Enable after login, one conversation per connection.
          (dolist (buffer (list alice bob a b))
            (with-current-buffer buffer (erc-zr-multiline-mode -1)))
          (with-current-buffer a (erc-zr-multiline-mode 1))
          (with-current-buffer b (erc-zr-multiline-mode 1))
          (zr-erc-multiline-test--wait
           (lambda () (and (with-current-buffer a (zr-erc-multiline--active-p))
                           (with-current-buffer b (zr-erc-multiline--active-p)))))
          (with-current-buffer a
            (goto-char (point-max)) (insert "multiline-original") (erc-send-current-line))
          (zr-erc-multiline-test--wait
           (lambda () (zr-erc-multiline-test--position b "multiline-original")))
          (let ((text (concat "multiline-start\n\n" (make-string 300 ?你) "\nmultiline-end\n"))
                parent)
            (with-current-buffer b
              (goto-char (zr-erc-multiline-test--position b "multiline-original"))
              (setq parent (get-text-property (point) 'zr-erc-reply-msgid))
              (save-excursion (goto-char (point-max)) (insert text))
              (zr-erc-reply))
            (zr-erc-multiline-test--wait
             (lambda () (and (zr-erc-multiline-test--position a "multiline-end")
                             (zr-erc-multiline-test--position b "multiline-end"))))
            (dolist (buffer (list a b))
              (with-current-buffer buffer
                (should (= 1 (how-many "multiline-start" (point-min) (point-max))))
                (goto-char (zr-erc-multiline-test--position buffer "multiline-start"))
                (should (equal (get-text-property (point) 'zr-erc-reply-parent) parent))
                (should (get-text-property (point) 'zr-erc-reply-msgid))
                (should (search-forward (make-string 300 ?你) nil t))
                (should (string-match-p "multiline-start\n\n" (buffer-string)))
                (should (string-match-p "multiline-end\n\n" (buffer-string))))))
          ;; Turning off echo restores exactly one local rendering of a prompt batch.
          (with-current-buffer bob (erc-server-send "CAP REQ :-echo-message" t))
          (zr-erc-multiline-test--wait
           (lambda () (not (with-current-buffer bob (zr-erc-reply--cap-p "echo-message")))))
          (with-current-buffer b
            (goto-char (point-max)) (insert "no-echo-start\n\nno-echo-end\n")
            (erc-send-current-line)
            (should (= 1 (how-many "no-echo-start" (point-min) (point-max)))))
          (zr-erc-multiline-test--wait
           (lambda () (zr-erc-multiline-test--position a "no-echo-end")))
          ;; Compose, complete and upload in an editor before sending via ERC.
          (let ((file (make-temp-file "erc-live-compose-")) editor)
            (unwind-protect
                (progn
                  (with-current-buffer b
                    (setq-local zr-erc-multiline-compose-method
                                (if (and (locate-library "markdown-ts-mode")
                                         (treesit-ready-p '(markdown markdown-inline) t))
                                    #'zr-erc-multiline-compose-markdown
                                  #'zr-erc-multiline-compose-org)
                                zr-erc-media-auto-send t
                                zr-upload-backend-rules '((".*" custom))
                                zr-upload-backends
                                `((custom . ,(lambda (_file done)
                                               (funcall done "https://example.test/compose" nil)
                                               #'ignore))))
                    (goto-char (point-max)) (insert "compose-live-start\n\nml-al")
                    (setq editor (zr-erc-multiline-edit)))
                  (with-current-buffer editor
                    (goto-char (point-max))
                    (call-interactively (key-binding (kbd "C-M-i")))
                    (should (string-suffix-p "\nml-alice" (buffer-string)))
                    (insert "\n") (zr-erc-media-upload-file file)
                    (goto-char (point-max)) (insert "\ncompose-live-end\n")
                    (zr-erc-multiline-compose-finish))
                  (with-current-buffer b (erc-send-current-line))
                  (zr-erc-multiline-test--wait
                   (lambda () (zr-erc-multiline-test--position a "compose-live-end")))
                  (with-current-buffer a
                    (should (= 1 (how-many "compose-live-start" (point-min) (point-max))))
                    (should (zr-erc-multiline-test--position a "https://example.test/compose"))))
              (when (buffer-live-p editor) (kill-buffer editor))
              (delete-file file)))
          ;; Reply teardown must preserve multiline's local CAP observer.
          (erc-zr-reply-mode -1)
          (zr-erc-multiline-test--wait (lambda () (not zr-erc-reply--installed)))
          (with-current-buffer a (should (zr-erc-multiline--active-p)))
          ;; Rebuild a connection whose server buffer has this local mode disabled.
          (delete-process ap)
          (with-current-buffer alice
            (erc-server-reconnect)
            (setq ap erc-server-process))
          (zr-erc-multiline-test--wait
           (lambda () (with-current-buffer a (zr-erc-multiline--active-p))))
          (with-current-buffer alice (erc-cmd-JOIN channel))
          (zr-erc-multiline-test--wait
           (lambda () (eq (buffer-local-value 'erc-server-process a) ap)))
          (with-current-buffer a
            (goto-char (point-max)) (insert "reconnected-start\nreconnected-end")
            (erc-send-current-line))
          (zr-erc-multiline-test--wait
           (lambda () (zr-erc-multiline-test--position b "reconnected-end")))
          (with-current-buffer b (erc-zr-multiline-mode -1))
          (zr-erc-multiline-test--wait
           (lambda () (not (with-current-buffer bob
                            (member "draft/multiline" zr-erc-multiline--caps))))))
      (when-let* ((file (getenv "ZR_ERC_MULTILINE_TEST_TRANSCRIPT"))
                  ((buffer-live-p a)))
        (with-current-buffer a (write-region (point-min) (point-max) file nil 'silent)))
      (when-let* ((file (getenv "ZR_ERC_MULTILINE_TEST_PROTOCOL"))
                  (buffer (get-buffer "*erc-protocol*")))
        (with-current-buffer buffer
          (let ((coding-system-for-write 'utf-8-emacs))
            (write-region (point-min) (point-max) file nil 'silent))))
      (dolist (process (list ap bp))
        (when (process-live-p process) (delete-process process)))
      (erc-zr-reply-mode -1)
      (dolist (buffer (cl-set-difference (buffer-list) old-buffers))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'zr-erc-multiline-test)
;;; zr-erc-multiline-test.el ends here
