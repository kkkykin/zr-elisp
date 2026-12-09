;;; zr-erc-multiline-test.el --- Multiline protocol tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Set ZR_ERC_MULTILINE_TEST_PORT to test against an isolated local Ergo.
;;; Code:
(require 'ert)
(require 'zr-erc-multiline)
(require 'zr-erc-reply)
(require 'erc-fill)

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
        ;; The reply transport advice must not add per-fragment reply tags.
        (advice-add 'erc-server-send :around #'zr-erc-reply--send)
        (unwind-protect
            (zr-erc-multiline--send (make-erc-input :string "one\ntwo" :sendp t :insertp t))
          (advice-remove 'erc-server-send #'zr-erc-reply--send)))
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
              (zr-erc-reply text))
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
