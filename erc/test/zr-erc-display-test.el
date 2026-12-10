;;; zr-erc-display-test.el --- Display name tests -*- lexical-binding: t; -*-
;;; Code:
(require 'ert)
(require 'erc-fill)
(require 'erc-stamp)
(require 'zr-erc-display)
(require 'zr-erc-completion)
(require 'zr-erc-reply)

(defconst zr-erc-display-test--rules
  '((:selector (:sender "^nichi_bot$")
     :source rendered :regexp "\\[\\([^]]+\\)\\]" :replace-sender "\\1")))

(defun zr-erc-display-test--message (name)
  "Insert a relay message containing NAME and return its speaker position."
  (insert "<")
  (prog1 (point)
    (insert (propertize "nichi_bot" 'erc--speaker "nichi_bot"
                        'font-lock-face 'erc-nick-default-face)
            "> " (string 3) "11[" name "]" (string 15) " hello\n")))

(ert-deftest zr-erc-display-extraction ()
  (let ((zr-erc-display-rules
         '((:selector (:sender "^bot$") :source body
            :regexp "\\[\\([^]|]+\\)|\\([^]]+\\)\\]" :replace-sender "\\2")
           (:source (:tag "+display-name") :replace-sender "\\&"))))
    (should (equal (plist-get (zr-erc-display--match
                    (list :sender "bot" :body (concat (string 3) "11[Name|123]"))) :sender) "123"))
    (should (equal (plist-get (zr-erc-display--match
                    '(:sender "other" :body "[Name|123]"
                      :tags (("+display-name" . "Sydney Dian")))) :sender) "Sydney Dian"))
    (should (equal (plist-get (zr-erc-display--match '(:tags (("+display-name" . "")))) :sender) ""))
    (dolist (name (list "  " "bad\nname" (concat (string 3) "11Name")))
      (should-not (plist-get (zr-erc-display--match
                   (list :tags (list (cons "+display-name" name)))) :sender)))))

(ert-deftest zr-erc-display-toggle-history-and-completion ()
  (let ((erc-modules nil)
        (zr-erc-display-rules zr-erc-display-test--rules)
        (zr-erc-completion-rules
         '((:source rendered :regexp "^<\\([^>]+\\)>" :groups (1)))))
    (with-temp-buffer
      (erc-mode)
      (let* ((speaker (zr-erc-display-test--message "Sydney Dian"))
             (original (buffer-string)))
        (setq erc-insert-marker (copy-marker (point)))
        (insert "ERC> @ni")
        (setq erc-input-marker (copy-marker (- (point) 3)))
        (let ((candidates (zr-erc-completion--candidates)))
          (should (equal candidates '("nichi_bot")))
          (erc-zr-display-mode 1)
          (should (equal (get-char-property speaker 'display) "Sydney Dian"))
          (should (equal (buffer-substring (point-min) erc-insert-marker) original))
          (should (equal (zr-erc-completion--candidates) candidates))
          (let ((erc-complete-functions '(zr-erc-completion-at-point)))
            (erc-tab 1)
            (should (equal (buffer-substring-no-properties erc-input-marker (point-max))
                           "@nichi_bot")))
          (zr-erc-display-refresh)
          (should (= (length (overlays-at speaker)) 1))
          (with-temp-buffer
            (erc-mode)
            (should-not erc-zr-display-mode)
            (should-not (memq #'zr-erc-display--insert erc-insert-post-hook)))
          (should erc-zr-display-mode)
          (save-restriction
            (narrow-to-region erc-input-marker (point-max))
            (erc-zr-display-mode -1))
          (should-not (get-char-property speaker 'display))
          (should (equal (zr-erc-completion--candidates) candidates))
          (erc-zr-display-mode 1)
          (should (equal (get-char-property speaker 'display) "Sydney Dian")))))))

(defconst zr-erc-display-test--input-rules
  '((:source input :regexp "{[0-9A-Z]+}"
     :replace-text (lambda (context) (plist-get context :label)))))

(defun zr-erc-display-test--complete-mention ()
  "Insert history and complete a mention; return the token's start."
  (insert (propertize "<relay> hello\n" 'zr-erc-completion-context
                      '(:sender "xxxxx-BB1E5A2E42781334X778FB2BCA7354C9/qqofficial")))
  (setq erc-insert-marker (copy-marker (point)))
  (insert "ERC> ")
  (setq erc-input-marker (copy-marker (point)))
  (insert "@bb1e5a2")
  (let ((zr-erc-completion-rules
         '((:source sender :regexp "\\`\\(.+\\)-\\([0-9A-Z]+\\)/qqofficial\\'"
            :groups (1 2) :insert "{\\2}" :label "\\1")))
        (erc-complete-functions '(zr-erc-completion-at-point)))
    (erc-tab 1))
  (1+ (marker-position erc-input-marker)))

(ert-deftest zr-erc-display-input-is-opt-in-and-toggleable ()
  (let ((erc-modules nil)
        ;; A history text rule must never apply to the input area.
        (zr-erc-display-rules '((:source rendered :regexp "{[0-9A-Z]+}" :replace-text "wrong"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let* ((token (zr-erc-display-test--complete-mention))
             (original (erc-user-input))
             (commands post-command-hook))
        (should (equal original "@{BB1E5A2E42781334X778FB2BCA7354C9}"))
        (should-not (get-char-property token 'display))
        (should-not (memq #'zr-erc-display--input-changed after-change-functions))
        (setq zr-erc-display-rules
              (append zr-erc-display-rules zr-erc-display-test--input-rules))
        (zr-erc-display-refresh)
        (should (equal (get-char-property token 'display) "xxxxx"))
        (should-not (get-char-property erc-input-marker 'display))
        (should (equal (erc-user-input) original))
        (should (memq #'zr-erc-display--input-changed after-change-functions))
        (should (equal post-command-hook commands))
        (goto-char (+ token 3))
        (should (equal (get-char-property (point) 'display) "xxxxx"))
        (save-restriction
          (narrow-to-region erc-input-marker (point-max))
          (erc-zr-display-mode -1))
        (should-not (get-char-property token 'display))
        (should-not (memq #'zr-erc-display--input-changed after-change-functions))
        (should (get-text-property token 'zr-erc-mention))
        (should (equal (erc-user-input) original))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property token 'display) "xxxxx"))
        (setq zr-erc-display-rules nil)
        (zr-erc-display-refresh)
        (should-not (get-char-property token 'display))
        (should-not (memq #'zr-erc-display--input-changed after-change-functions))))))

(ert-deftest zr-erc-display-input-completion-refreshes-and-edits-invalidate ()
  (let ((erc-modules nil)
        (zr-erc-display-rules zr-erc-display-test--input-rules))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let ((token (zr-erc-display-test--complete-mention)))
        ;; Completion renders immediately, with no explicit refresh.
        (should (equal (get-char-property token 'display) "xxxxx"))
        (goto-char (point-max))
        (insert " tail")
        (should (equal (get-char-property token 'display) "xxxxx"))
        (should-not (get-text-property (- (point) 4) 'zr-erc-mention))
        (goto-char (1+ token))
        (delete-char 1)
        (insert "C")
        (should-not (get-char-property token 'display))
        (should (equal (erc-user-input) "@{CB1E5A2E42781334X778FB2BCA7354C9} tail"))
        (delete-region erc-input-marker (point-max))
        (should-not (cl-some (lambda (overlay) (overlay-get overlay 'zr-erc-display))
                            (overlays-in erc-input-marker (point-max))))))))

(ert-deftest zr-erc-display-input-labels-stay-with-their-own-tokens ()
  (let ((erc-modules nil)
        (zr-erc-display-rules zr-erc-display-test--input-rules))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let ((first (zr-erc-display-test--complete-mention)))
        (goto-char (point-max))
        (insert " @")
        (let ((second (point)))
          (insert (propertize "{AA2}" 'zr-erc-mention '(:text "{AA2}" :label "另一个昵称")
                              'rear-nonsticky '(zr-erc-mention)))
          (insert " @{AA2}")
          (should (equal (get-char-property first 'display) "xxxxx"))
          (should (equal (get-char-property second 'display) "另一个昵称"))
          ;; Manually typed text without metadata stays literal, even with the same ID.
          (should-not (get-char-property (- (point) 4) 'display))
          (should (= (length (overlays-in erc-input-marker (point-max))) 2)))))))

(ert-deftest zr-erc-display-input-string-rules-and-isolation ()
  (let ((erc-modules nil)
        (zr-erc-display-rules
         '((:source input :regexp "@\\([[:alpha:]]+\\)" :replace-text "<\\1>"))))
    (with-temp-buffer
      (erc-mode)
      (insert "<bot> @Alice\n")
      (put-text-property 2 5 'erc--speaker "bot")
      (setq erc-insert-marker (copy-marker (point)))
      (insert "ERC> ")
      (setq erc-input-marker (copy-marker (point)))
      (insert "@Alice @Bob")
      (erc-zr-display-mode 1)
      (should (equal (get-char-property erc-input-marker 'display) "<Alice>"))
      (should (equal (get-char-property (- (point-max) 4) 'display) "<Bob>"))
      (should-not (get-char-property 7 'display))
      (should (equal (erc-user-input) "@Alice @Bob"))
      (with-temp-buffer
        (erc-mode)
        (should-not (memq #'zr-erc-display--input-changed after-change-functions))))))

(ert-deftest zr-erc-display-multiple-sources-match-independently ()
  (let* (calls
         (zr-erc-display-rules
          (list (list :source '((:tag "+missing") sender body rendered (:tag "+name"))
                      :regexp "\\[\\([^]]+\\)\\]" :replace-sender "\\1"
                      :replace-text
                      (lambda (context)
                        (push (list (plist-get context :source)
                                    (aref (plist-get context :groups) 1)) calls)
                        (string-match "other" "other")
                        (concat "<" (aref (plist-get context :groups) 1) ">"))
                      :break t)
                '(:source sender :replace-sender "later"))))
    (string-match "\\(outer\\)" "outer")
    (let* ((before (match-data))
           (result (zr-erc-display--match
                    '(:sender "[Alice]" :body "[Bob] [Bill]" :rendered "prefix [Carol]"
                      :tags (("+name" . "[Dave]")))))
           (texts (plist-get result :texts)))
      (should (equal (plist-get result :sender) "Alice"))
      (should (equal (nreverse calls)
                     '((sender "Alice") (body "Bob") (body "Bill")
                       (rendered "Carol") ((:tag "+name") "Dave"))))
      (should (equal (mapcar (lambda (item) (plist-get item :begin)) texts)
                     '(0 0 6 7 0)))
      (should (equal (mapcar (lambda (item) (plist-get item :source)) texts)
                     '(sender body body rendered (:tag "+name"))))
      (should (equal (match-data) before)))))

(ert-deftest zr-erc-display-multiple-sources-invalid-matches-do-not-break ()
  (let ((zr-erc-display-rules
         '((:source (body (:tag "+missing")) :regexp "absent"
            :replace-text "unused" :break t)
           (:source sender :replace-sender "fallback"))))
    (should (equal (plist-get (zr-erc-display--match '(:sender "bot" :body "hello")) :sender)
                   "fallback")))
  (let ((zr-erc-display-rules
         '((:source (body rendered) :selector (:sender "^other$")
            :replace-text "unused" :break t)
           (:source sender :replace-sender "fallback"))))
    (should (equal (plist-get (zr-erc-display--match
                              '(:sender "bot" :body "hello" :rendered "hello")) :sender)
                   "fallback"))))

(ert-deftest zr-erc-display-multiple-sources-map-overlaps-in-source-order ()
  (let ((erc-modules nil))
    (dolist (sources '((body rendered) (rendered body)))
      (let ((zr-erc-display-rules
             (list (list :source sources :regexp "\\[Same\\]"
                         :replace-text
                         (lambda (context) (symbol-name (plist-get context :source)))))))
        (with-temp-buffer
          (erc-mode)
          (erc-zr-display-mode 1)
          (zr-erc-display-test--formatted "[Same] [Same]" "[Same] [Same]")
          (setq erc-insert-marker (copy-marker (point-max)))
          (goto-char (point-min))
          (dotimes (_ 2)
            (search-forward "[Same]")
            (should (equal (get-char-property (- (point) 6) 'display)
                           (symbol-name (car sources)))))
          (should (= (length (overlays-in (point-min) (point-max))) 2)))))))

(ert-deftest zr-erc-display-multiple-sources-input-opt-in-and-isolation ()
  (let ((erc-modules nil)
        (zr-erc-display-rules
         '((:source (body rendered) :regexp "\\[\\([^]]+\\)\\]" :replace-text "<\\1>"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--formatted "[Alice]" "[Alice]")
      (setq erc-insert-marker (copy-marker (point-max)))
      (insert "ERC> ")
      (setq erc-input-marker (copy-marker (point)))
      (insert "[Bob]")
      (zr-erc-display-refresh)
      (should-not (get-char-property erc-input-marker 'display))
      (should-not (memq #'zr-erc-display--input-changed after-change-functions))
      (setq zr-erc-display-rules
            '((:source (body input) :regexp "\\[\\([^]]+\\)\\]" :replace-text "<\\1>")))
      (zr-erc-display-refresh)
      (should (memq #'zr-erc-display--input-changed after-change-functions))
      (should (equal (get-char-property erc-input-marker 'display) "<Bob>"))
      (goto-char (point-min))
      (search-forward "[Alice]")
      (should (equal (get-char-property (- (point) 7) 'display) "<Alice>"))
      (goto-char (point-max))
      (insert " [Carol]")
      (should (equal (get-char-property (- (point) 7) 'display) "<Carol>"))
      (should (equal (erc-user-input) "[Bob] [Carol]"))
      (setq zr-erc-display-rules '((:source ((:tag "input") body) :replace-text "literal")))
      (zr-erc-display-refresh)
      (should-not (memq #'zr-erc-display--input-changed after-change-functions))
      (should-not (get-char-property erc-input-marker 'display)))))

(ert-deftest zr-erc-display-incoming-metadata ()
  (let ((erc-modules nil)
        (zr-erc-display-rules
         '((:selector (:sender "^nichi_bot$") :source body
            :regexp "\\[\\([^]]+\\)\\]" :replace-sender "\\1"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let* ((body (concat (string 3) "11[Sydney Dian]" (string 15) " hello"))
             (erc-message-parsed
              (make-erc-response :sender "nichi_bot!u@h" :command "PRIVMSG"
                                 :contents body :unparsed ":nichi_bot PRIVMSG #c :hello"))
             (speaker (zr-erc-display-test--message "Rendered differently"))
             (before (zr-erc-context erc-message-parsed
                                      (buffer-substring-no-properties (point-min) (point-max)))))
        (run-hooks 'erc-insert-post-hook)
        (setq erc-insert-marker (copy-marker (point-max)))
        (should (equal (get-char-property speaker 'display) "Sydney Dian"))
        (should (equal (zr-erc-context erc-message-parsed
                                       (buffer-substring-no-properties (point-min) (point-max)))
                       before))
        (should (equal (erc-response.contents erc-message-parsed) body))
        (should (equal (get-text-property speaker 'erc--speaker) "nichi_bot"))
        (should-not (get-text-property speaker 'tags))
        (erc-zr-display-mode -1)
        (erc-zr-display-mode 1)
        (should (equal (get-char-property speaker 'display) "Sydney Dian"))))))

(defun zr-erc-display-test--relay (id name &optional parent)
  "Insert relay message ID from NAME, optionally replying to PARENT."
  (goto-char (point-max))
  (let* ((start (point))
         (erc-message-parsed
          (make-erc-response
           :command "PRIVMSG" :sender "nichi_bot!u@h"
           :contents (concat (string 3) "11[" name "]" (string 15) " hello")
           :unparsed (concat "@msgid=" id
                             (and parent (concat ";+reply=" parent))
                             " :nichi_bot PRIVMSG #c :hello"))))
    (zr-erc-display-test--message name)
    (save-restriction
      (narrow-to-region start (point-max))
      (zr-erc-reply--insert)
      (run-hooks 'erc-insert-post-hook)
      (zr-erc-reply--remember))
    (setq erc-insert-marker (copy-marker (point-max)))
    start))

(ert-deftest zr-erc-display-reply-history-chain-and-navigation ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules zr-erc-display-test--rules))
    (with-temp-buffer
      (erc-mode)
      ;; Receive history before enabling display names.
      (zr-erc-display-test--relay "a" "Sydney Dian")
      (let* ((child (zr-erc-display-test--relay "b" "Other Name" "a"))
             (quoted (+ child (length "[↪ ")))
             (original (buffer-substring-no-properties (point-min) (point-max)))
             (summary (get-text-property child 'zr-erc-reply-summary)))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property quoted 'display) "Sydney Dian"))
        (goto-char child)
        (search-forward "<")
        (should (equal (get-char-property (point) 'display) "Other Name"))
        (should (equal (get-text-property child 'zr-erc-reply-summary) summary))
        (should (equal (buffer-substring-no-properties (point-min) (point-max)) original))
        (button-activate (button-at child))
        (should (= (point) (point-min)))
        ;; The next quote uses b's name, never the name in b's quoted prefix.
        (let* ((grandchild (zr-erc-display-test--relay "c" "Third Name" "b"))
               (third-quote (+ grandchild (length "[↪ "))))
          (should (equal (get-char-property third-quote 'display) "Other Name"))
          (goto-char grandchild)
          (search-forward "<")
          (should (equal (get-char-property (point) 'display) "Third Name")))
        (erc-zr-display-mode -1)
        (should-not (get-char-property quoted 'display))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property quoted 'display) "Sydney Dian"))
        ;; Retained reference context survives removal of the original message.
        (delete-region (point-min) child)
        (zr-erc-display-refresh)
        (should (equal (get-char-property (+ (point-min) (length "[↪ ")) 'display)
                       "Sydney Dian"))
        (should-error (button-activate (button-at (point-min))) :type 'user-error)))))

(ert-deftest zr-erc-display-local-reply-and-tag-rules ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules '((:source (:tag "+display-name") :replace-sender "\\&"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let ((erc-message-parsed
             (make-erc-response :sender "nichi_bot!u@h" :command "PRIVMSG"
                                :contents "[body name] hello"
                                :unparsed "@msgid=a;+display-name=Tag\\sName :nichi_bot PRIVMSG #c :hello")))
        (zr-erc-display-test--message "body name")
        (zr-erc-reply--remember))
      (goto-char (point-max))
      (let ((start (point))
            (zr-erc-reply--outgoing '("#c" . "a")))
        (insert "<me> reply\n")
        (save-restriction
          (narrow-to-region start (point-max))
          (zr-erc-reply--outgoing-insert)
          (run-hooks 'erc-send-post-hook))
        (setq erc-insert-marker (copy-marker (point-max)))
        (let ((quoted (+ start (length "[↪ "))))
          (should (equal (get-char-property quoted 'display) "Tag Name"))
          (should (equal (buffer-substring-no-properties quoted (+ quoted 9)) "nichi_bot"))
          (setq-local zr-erc-display-rules
                      '((:source body :regexp "\\[\\([^]]+\\)\\]" :replace-sender "\\1")))
          (zr-erc-display-refresh)
          (should (equal (get-char-property quoted 'display) "body name"))
          (erc-zr-display-mode -1)
          (should-not (get-char-property quoted 'display))
          (should-not (memq #'zr-erc-display--render-replies erc-send-post-hook)))))))

(ert-deftest zr-erc-display-configured-tags-and-nil-rules ()
  (should-not zr-erc-display-rules)
  (let ((erc-modules nil)
        (zr-erc-display-rules '((:source (:tag "+display-name") :replace-sender "\\&"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (dolist (case '(("+display-name=Primary;+draft/display-name=Draft" . "Primary")
                      ("+draft/display-name=Draft" . "Draft")
                      ("+display-name=;+draft/display-name=Draft" . nil)
                      ("unrelated=value" . nil)))
        (erase-buffer)
        (let* ((erc-message-parsed
                (make-erc-response :sender "nichi_bot!u@h" :command "PRIVMSG"
                                   :contents "hello"
                                   :unparsed (concat "@" (car case)
                                                     " :nichi_bot PRIVMSG #c :hello")))
               (speaker (zr-erc-display-test--message "Body name")))
          (run-hooks 'erc-insert-post-hook)
          (should (equal (get-char-property speaker 'display) (cdr case)))
          (let ((zr-erc-display-rules nil))
            (run-hooks 'erc-insert-post-hook)
            (should-not (get-char-property speaker 'display))))))))

(ert-deftest zr-erc-display-remap-before-rules ()
  (let* ((zr-erc-display-rules '((:source (:tag "+display-name") :replace-sender "\\&")))
         (parsed (make-erc-response
                  :sender "bot!u@h" :command "PRIVMSG" :contents "hello"
                  :unparsed "@+draft/display-name=Sydney\\sDian :bot PRIVMSG #c :hello"))
         (raw (erc-response.unparsed parsed))
         (context (zr-erc-context parsed)))
    (should (equal (plist-get (zr-erc-display--match context) :sender) "Sydney Dian"))
    (should (zr-erc-selector-match-p
             '(:tags (("+display-name" . "^Sydney Dian$"))) context))
    (should-not (assoc "+draft/display-name" (plist-get context :tags)))
    (should (equal (erc-response.unparsed parsed) raw))
    (let ((zr-erc-message-tag-receive-remap nil))
      (should-not (plist-get (zr-erc-display--match (zr-erc-context parsed)) :sender)))))

(ert-deftest zr-erc-display-load-does-not-enable ()
  (let ((erc-modules nil)
        (file (symbol-file 'zr-erc-display--match 'defun)))
    (with-temp-buffer
      (erc-mode)
      (should-not erc-zr-display-mode)
      (load file nil t)
      (should-not erc-zr-display-mode)
      (should-not (memq #'zr-erc-display--insert erc-insert-post-hook))
      (with-temp-buffer
        (erc-mode)
        (should-not erc-zr-display-mode)))))

(ert-deftest zr-erc-display-hide-body-prefix-and-restore ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source body :regexp "\\(\\[\\([^]]+\\)\\]\\)" :replace-sender "\\2"
            :replace-text "")))
        (zr-erc-completion-rules
         '((:source rendered :regexp "\\[\\([^]]+\\)\\]" :groups (1)))))
    (with-temp-buffer
      (erc-mode)
      (zr-erc-display-test--relay "a" "nami.yti")
      (goto-char (point-min))
      (search-forward "[")
      (let ((prefix (1- (point)))
            (raw (buffer-substring-no-properties (point-min) (point-max)))
            (summary (get-text-property (point-min) 'zr-erc-reply-summary)))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property 2 'display) "nami.yti"))
        (should (equal (get-char-property prefix 'display) ""))
        (search-forward "]")
        (should-not (get-char-property (point) 'display))
        (should (equal (buffer-substring-no-properties (point-min) (point-max)) raw))
        (should (equal (get-text-property (point-min) 'zr-erc-reply-summary) summary))
        (should (equal (zr-erc-completion--candidates) '("nami.yti")))
        (zr-erc-display-refresh)
        (should (= (length (overlays-at prefix)) 1))
        (erc-zr-display-mode -1)
        (should-not (get-char-property prefix 'display))
        (should-not (get-char-property 2 'display))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property prefix 'display) ""))))))

(ert-deftest zr-erc-display-hide-reference-and-current-body ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source body :regexp "\\[\\([^]]+\\)\\]" :replace-text "" :replace-sender "\\1"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--relay "a" "nami.yti")
      (let ((child (zr-erc-display-test--relay "b" "Other Name" "a")))
        (goto-char child)
        (search-forward "[nami.yti]")
        (let ((quoted (- (point) (length "[nami.yti]"))))
          (should (equal (get-char-property quoted 'display) ""))
          (search-forward "[Other Name]")
          (let ((own (- (point) (length "[Other Name]"))))
            (should (equal (get-char-property own 'display) ""))
            (should (equal (get-char-property (+ child (length "[↪ ")) 'display)
                           "nami.yti"))
            (button-activate (button-at quoted))
            (should (= (point) (point-min)))
            (erc-zr-display-mode -1)
            (should-not (get-char-property quoted 'display))
            (should-not (get-char-property own 'display))))))))

(ert-deftest zr-erc-display-hide-is-optional-and-bounded ()
  (let ((erc-modules nil)
        (zr-erc-display-rules
         '((:source rendered :regexp "\\[\\([^]]+\\)\\]" :replace-text "" :replace-sender "\\1"))))
    (with-temp-buffer
      (erc-mode)
      (let ((speaker (zr-erc-display-test--message "First")))
        (goto-char (1- (point-max)))
        (insert " [Second]")
        (goto-char (point-max))
        (insert "[Next line]\n")
        (setq erc-insert-marker (copy-marker (point-max)))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property speaker 'display) "First"))
        (goto-char speaker)
        (search-forward "[First]")
        (should (equal (get-char-property (- (point) 7) 'display) ""))
        (search-forward "[Second]")
        (should (equal (get-char-property (- (point) 8) 'display) ""))
        (search-forward "[Next line]")
        (should-not (get-char-property (- (point) 11) 'display))
        ;; No successful extraction means no body hiding.
        (setq-local zr-erc-display-rules
                    '((:source (:tag "+missing") :replace-text "" :replace-sender "\\&")))
        (zr-erc-display-refresh)
        (should-not (overlays-in (point-min) (point-max)))
        ;; Without :replace-text only the nickname is replaced.
        (setq-local zr-erc-display-rules
                    '((:source rendered :regexp "\\[\\([^]]+\\)\\]" :replace-sender "\\1")))
        (zr-erc-display-refresh)
        (should (= (length (overlays-in (point-min) (point-max))) 1))))))

(ert-deftest zr-erc-display-hide-without-renaming ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source body :regexp "\\[[^]]+\\]" :replace-text ""))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--relay "a" "Hidden")
      (should-not (get-char-property 2 'display))
      (let ((child (zr-erc-display-test--relay "b" "Other" "a")))
        (should-not (get-char-property (+ child (length "[↪ ")) 'display))
        (goto-char child)
        (search-forward "[Hidden]")
        (let ((quoted (- (point) 8)))
          (should (equal (get-char-property quoted 'display) ""))
          (search-forward "<nichi_bot>")
          (should-not (get-char-property (- (point) 10) 'display))
          (search-forward "[Other]")
          (should (equal (get-char-property (- (point) 7) 'display) ""))
          (button-activate (button-at quoted))
          (should (= (point) (point-min)))
          (erc-zr-display-mode -1)
          (should-not (overlays-in (point-min) (point-max))))))))

(ert-deftest zr-erc-display-independent-name-and-hide-actions ()
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\(\\[[^]]+\\]\\)" :replace-sender nil :replace-text "" :break t)
           (:source sender :replace-sender "\\&"))))
    (should (equal (zr-erc-display--match '(:body "[Hidden]" :sender "bot"))
                   '(:sender nil :text "" :source body :value "[Hidden]" :begin 0 :end 8))))
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\(\\[[^]]+\\]\\)" :replace-sender nil :replace-text "")
           (:source sender :replace-sender "\\&"))))
    ;; Without :break, subsequent rules continue and can replace sender.
    (should (equal (zr-erc-display--match '(:body "[Hidden]" :sender "bot"))
                   '(:sender "bot" :text "" :source body :value "[Hidden]" :begin 0 :end 8))))
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\(\\[[^]]+\\]\\) \\(.*\\)"
            :replace-sender "\\2" :replace-text ""))))
    ;; A whitespace-only name does not prevent text replacement.
    (should (equal (zr-erc-display--match '(:body "[Hidden]   "))
                   '(:sender nil :text "" :source body :value "[Hidden]   " :begin 0 :end 11))))
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\[[^]]+\\]")
           (:source sender :replace-sender "\\&"))))
    ;; Matching without either action does not shadow later effective rules.
    (should (equal (zr-erc-display--match '(:body "[Hidden]" :sender "bot"))
                   '(:sender "bot" :text nil :source sender :value "bot" :begin 0 :end 3)))))

(ert-deftest zr-erc-display-replace-body-and-reply-references ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source body :regexp "\\[[^]]+\\]"
            :replace-text "<relay>"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--relay "a" "Original")
      (goto-char (point-min))
      (search-forward "[Original]")
      (should (equal (get-char-property (- (point) 10) 'display) "<relay>"))
      (should-not (get-char-property 2 'display))
      (let ((child (zr-erc-display-test--relay "b" "Child" "a")))
        (goto-char child)
        (search-forward "[Original]")
        (should (equal (get-char-property (- (point) 10) 'display) "<relay>"))
        (search-forward "[Child]")
        (should (equal (get-char-property (- (point) 7) 'display) "<relay>"))
        (should (equal (buffer-substring-no-properties (- (point) 7) (point))
                       "[Child]")))
      (goto-char (point-max))
      (let ((start (point))
            (zr-erc-reply--outgoing '("#c" . "a")))
        (insert "<me> reply\n")
        (save-restriction
          (narrow-to-region start (point-max))
          (zr-erc-reply--outgoing-insert)
          (run-hooks 'erc-send-post-hook))
        (setq erc-insert-marker (copy-marker (point-max)))
        (goto-char start)
        (search-forward "[Original]")
        (let ((quoted (- (point) 10)))
          (should (equal (get-char-property quoted 'display) "<relay>"))
          ;; Escape a backslash to produce a literal backreference.
          (setq-local zr-erc-display-rules
                      '((:source body :regexp "\\[[^]]+\\]"
                         :replace-text "\\\\1")))
          (zr-erc-display-refresh)
          (should (equal (get-char-property quoted 'display) "\\1"))
          (button-activate (button-at quoted))
          (should (= (point) (point-min)))
          (erc-zr-display-mode -1)
          (should-not (overlays-in (point-min) (point-max))))))))

(ert-deftest zr-erc-display-replacement-templates ()
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\[\\([^]]+\\)\\] *\\(.*\\)"
            :replace-sender "user: \\1" :replace-text "\\2"))))
    (should (equal (zr-erc-display--match '(:body "[nami.yti] 强大v5"))
                   '(:sender "user: nami.yti" :text "强大v5" :source body :value "[nami.yti] 强大v5" :begin 0 :end 15))))
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\(NAME\\)\\(?:-\\(ID\\)\\)?"
            :replace-sender "\\1/\\2" :replace-text "literal [\\&]"))))
    (should (equal (zr-erc-display--match '(:body "NAME"))
                   '(:sender "NAME/" :text "literal [NAME]" :source body :value "NAME" :begin 0 :end 4))))
  (let ((zr-erc-display-rules
         '((:source sender :replace-sender ""))))
    (should (equal (zr-erc-display--match '(:sender "bot")) '(:sender "" :text nil :source sender :value "bot" :begin 0 :end 3))))
  (let ((zr-erc-display-rules
         '((:source body :regexp "" :replace-text "insert"))))
    (should-not (zr-erc-display--match '(:body "hello")))))

(ert-deftest zr-erc-display-replacement-functions-and-match-data ()
  (let* ((context '(:sender "bot" :body "[Name] body" :tags (("+x" . "tag"))))
         (zr-erc-display-rules
          (list (list
                 :source 'body :regexp "\\[\\([^]]+\\)\\] \\(.*\\)"
                 :replace-sender
                 (lambda (data)
                   (should (eq (plist-get data :source) 'body))
                   (should (equal (plist-get data :value) "[Name] body"))
                   (should (equal (plist-get data :groups) ["[Name] body" "Name" "body"]))
                   ;; Modifying this callback's copy cannot affect the other action.
                   (setf (alist-get "+x" (plist-get data :tags) nil nil #'equal) "changed")
                   (string-match "different" "different")
                   (concat (plist-get data :sender) "/" (aref (plist-get data :groups) 1)))
                 :replace-text
                 (lambda (data)
                   (should (equal (cdr (assoc "+x" (plist-get data :tags))) "tag"))
                   ;; Returned strings are literal, including backslashes.
                   (concat "\\1/" (aref (plist-get data :groups) 2)))))))
    (string-match "\\(outer\\)" "outer")
    (let ((before (match-data)))
      (should (equal (zr-erc-display--match context)
                     '(:sender "bot/Name" :text "\\1/body" :source body :value "[Name] body" :begin 0 :end 11)))
      (should (equal (match-data) before)))
    (should (equal context '(:sender "bot" :body "[Name] body" :tags (("+x" . "tag"))))))
  (let ((zr-erc-display-rules
         (list (list :source 'body :regexp "\\[\\([^]]+\\)\\]"
                     :replace-sender (lambda (_data) (string-match "x" "x") nil)
                     :replace-text "<\\1>"))))
    (should (equal (zr-erc-display--match '(:body "[Name]"))
                   '(:sender nil :text "<Name>" :source body :value "[Name]" :begin 0 :end 6))))
  (let ((zr-erc-display-rules
         (list (list :source 'sender :replace-sender #'ignore :replace-text #'ignore)
               '(:source sender :replace-sender "fallback"))))
    (should (equal (zr-erc-display--match '(:sender "bot")) '(:sender "fallback" :text nil :source sender :value "bot" :begin 0 :end 3)))))

(ert-deftest zr-erc-display-full-match-replacement-and-truncated-reference ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source body :regexp "\\[\\([^]]+\\)\\] \\(.*\\)"
            :replace-sender "\\1" :replace-text "\\2"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      ;; Use a long original body: its full match is absent from the short quote.
      (let* ((body (concat "[Name] " (make-string 100 ?x)))
             (erc-message-parsed
              (make-erc-response :sender "nichi_bot!u@h" :command "PRIVMSG"
                                 :contents body
                                 :unparsed "@msgid=a :nichi_bot PRIVMSG #c :hello")))
        (insert "<" (propertize "nichi_bot" 'erc--speaker "nichi_bot") "> " body "\n")
        (run-hooks 'erc-insert-post-hook)
        (zr-erc-reply--remember)
        (should (equal (get-char-property 13 'display) (make-string 100 ?x))))
      (let ((child (zr-erc-display-test--relay "b" "Other" "a")))
        (should (equal (get-char-property (+ child (length "[↪ ")) 'display) "Name"))
        (goto-char child)
        (search-forward "[Name]")
        (should-not (get-char-property (- (point) 6) 'display))
        (button-activate (button-at child))
        (should (= (point) (point-min)))))))

(defun zr-erc-display-test--formatted (body rendered &optional id)
  "Insert BODY as RENDERED, retaining optional reply ID, and return its start."
  (goto-char (point-max))
  (let ((start (point))
        (erc-message-parsed
         (make-erc-response
          :sender "bot!u@h" :command "PRIVMSG" :contents body
          :unparsed (concat (and id (concat "@msgid=" id " "))
                            ":bot PRIVMSG #c :" body))))
    (insert "<" (propertize "bot" 'erc--speaker "bot") "> " rendered "\n")
    (save-restriction
      (narrow-to-region start (point-max))
      (run-hooks 'erc-insert-post-hook)
      (when id (zr-erc-reply--remember)))
    (setq erc-insert-marker (copy-marker (point-max)))
    start))

(ert-deftest zr-erc-display-offsets-disambiguate-repeated-text-and-replies ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source body :regexp "\\[Same\\]\\'" :replace-text "LAST"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--formatted "[Same] then [Same]" "[Same] then [Same]" "a")
      (goto-char (point-min))
      (search-forward "[Same]")
      (should-not (get-char-property (- (point) 6) 'display))
      (search-forward "[Same]")
      (should (equal (get-char-property (- (point) 6) 'display) "LAST"))
      (let ((child (zr-erc-display-test--relay "b" "Reply" "a")))
        (goto-char child)
        (search-forward "[Same]")
        (should-not (get-char-property (- (point) 6) 'display))
        (search-forward "[Same]")
        (let ((last (- (point) 6)))
          (should (equal (get-char-property last 'display) "LAST"))
          (erc-zr-display-mode -1)
          (erc-zr-display-mode 1)
          (should (equal (get-char-property last 'display) "LAST")))))))

(ert-deftest zr-erc-display-control-mapping-and-unrelated-fragments ()
  (let ((erc-modules nil)
        (zr-erc-display-rules
         '((:source body :regexp "\\[Name\\]" :replace-text ""))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let ((body (concat (string 3) "11[Name]" (string 15) " literal 11")))
        (zr-erc-display-test--formatted body (erc-controls-strip body))
        (goto-char (point-min))
        (search-forward "[Name]")
        (should (equal (get-char-property (- (point) 6) 'display) ""))
        ;; Skip the match inside color syntax, but replace the literal digits.
        (setq-local zr-erc-display-rules
                    '((:source body :regexp "11" :replace-text "LITERAL")))
        (zr-erc-display-refresh)
        (should-not (get-char-property (- (point) 6) 'display))
        (search-forward "11")
        (should (equal (get-char-property (- (point) 2) 'display) "LITERAL"))
        (should (= (length (overlays-in (point-min) (point-max))) 1)))
      (setq-local zr-erc-display-rules
                  '((:source body :regexp "\\[Same\\]" :replace-text "wrong")))
      (let ((start (zr-erc-display-test--formatted
                    "original [Same] tail" "different [Same] tail")))
        (should-not (overlays-in start (point-max)))))))

(ert-deftest zr-erc-display-formatted-text-spans-wrapped-message ()
  (let ((erc-modules nil)
        (zr-erc-display-rules
         '((:source rendered :regexp "first\n +second" :replace-text "joined"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--formatted "first second" "first\n    second")
      (goto-char (point-min))
      (search-forward "first")
      (let ((pos (- (point) 5)))
        (should (equal (get-char-property pos 'display) "joined"))
        (erc-zr-display-mode -1)
        (erc-zr-display-mode 1)
        (should (equal (get-char-property pos 'display) "joined")))
      ;; Raw offsets are mapped through verified whitespace changes.
      (setq-local zr-erc-display-rules
                  '((:source body :regexp "second" :replace-text "SECOND")))
      (zr-erc-display-refresh)
      (goto-char (point-min))
      (search-forward "second")
      (should (equal (get-char-property (- (point) 6) 'display) "SECOND")))))

(ert-deftest zr-erc-display-reference-text-offsets ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         '((:source rendered :regexp "\\[Same\\]\n\\'" :replace-text "unused"))))
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (zr-erc-display-test--formatted "[Same] then [Same]" "[Same] then [Same]" "a")
      (let ((child (zr-erc-display-test--relay "b" "Reply" "a")))
        ;; A source-rendered match including ERC's final newline is outside the body.
        (should-not (overlays-in child (point-max)))
        (setq-local zr-erc-display-rules
                    '((:source rendered :regexp "\\[Same\\]$" :replace-text "LAST")))
        (zr-erc-display-refresh)
        (goto-char child)
        (search-forward "[Same]")
        (should-not (get-char-property (- (point) 6) 'display))
        (search-forward "[Same]")
        (should (equal (get-char-property (- (point) 6) 'display) "LAST"))))))

(ert-deftest zr-erc-display-filled-relay-body-and-reference ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t)
        (zr-erc-display-rules
         `((:source body :regexp ,(rx "[" (group (+ (not "]"))) "] ")
            :replace-sender "\\1" :replace-text ""))))
    (dolist (controls '(nil t))
      (with-temp-buffer
        (erc-mode)
        (erc-zr-display-mode 1)
        (let* ((body (concat (and controls (string 3))
                             (and controls "11")
                             "[nami.yti] first second third fourth fifth sixth seventh"))
               (rendered (with-temp-buffer
                           (erc-mode)
                           (insert "<bot> " (erc-controls-strip body) "\n")
                           (let ((erc-fill-column 30)) (erc-fill-static))
                           (buffer-substring-no-properties 7 (1- (point-max))))))
          (should (string-match-p "\n" rendered))
          (zr-erc-display-test--formatted body rendered "filled")
          (goto-char (point-min))
          (search-forward "[nami.yti]")
          (let ((pos (- (point) 10)))
            (should (equal (get-char-property pos 'display) ""))
            (erc-zr-display-mode -1)
            (should-not (get-char-property pos 'display))
            (erc-zr-display-mode 1)
            (should (equal (get-char-property pos 'display) "")))
          (let ((child (zr-erc-display-test--relay "child" "Reply" "filled")))
            (goto-char child)
            (search-forward "[nami.yti]")
            (should (equal (get-char-property (- (point) 10) 'display) ""))))))))

(ert-deftest zr-erc-display-filled-mapping-rejects-changed-content ()
  (should-not (zr-erc-display--locate-filled "[Name] first second" 0 7
                                            "<bot> [Name] first\n SECOND\n" 5))
  (should-not (zr-erc-display--locate-filled "[Name]  first second" 0 7
                                            "<bot> [Name]\n first second\n" 5))
  (should (equal (zr-erc-display--locate-filled "[Same] then [Same]" 12 18
                                              "<bot> [Same]\n  then [Same]\n" 5)
                 '(20 . 26))))

(ert-deftest zr-erc-display-body-with-intermittent-right-timestamps ()
  (let ((erc-modules nil)
        (erc-timestamp-only-if-changed-flag t)
        (erc-timestamp-right-column 10)
        (zr-erc-display-rules
         `((:source body :regexp ,(rx "[" (group (+ (not "]"))) "] ")
            :replace-sender "\\1" :replace-text ""))))
    (dolist (erc-timestamp-use-align-to '(t nil 0))
      (with-temp-buffer
        (erc-mode)
        (erc-zr-display-mode 1)
        (let ((stamp "[00:00]"))
          (add-hook 'erc-insert-post-hook
                    (lambda () (erc-insert-timestamp-right (copy-sequence stamp))) 70 t)
          (dolist (entry '(("[00:00]" "我觉得cloudnative-pg最厉害🥹" t)
                           ("[00:00]" "虽然之前看到过有人弄出来了脑裂的bug" nil)
                           ("[00:01]" "下一分钟" t)))
            (setq stamp (car entry))
            (let* ((body (concat (string 3) "09[終🍥] " (cadr entry)))
                   (start (zr-erc-display-test--formatted body (erc-controls-strip body))))
              (goto-char start)
              (search-forward "[終🍥] ")
              (let ((pos (- (point) 5))
                    (original (buffer-substring-no-properties start (point-max))))
                (should (equal (get-char-property (1+ start) 'display) "終🍥"))
                (should (equal (get-char-property pos 'display) ""))
                (erc-zr-display-mode -1)
                (should-not (get-char-property pos 'display))
                (erc-zr-display-mode 1)
                (should (equal (get-char-property pos 'display) ""))
                (should (equal (buffer-substring-no-properties start (point-max)) original))
                (let ((field (text-property-any start (point-max) 'field 'erc-timestamp)))
                  (should (eq (and field t) (nth 2 entry)))
                  (when field
                    (should-not (cl-some (lambda (ov) (overlay-get ov 'zr-erc-display))
                                         (overlays-at field)))))))))))))

(defmacro zr-erc-display-test--with-wrap (&rest body)
  "Run BODY with real ERC wrapping and isolated insertion hooks."
  (declare (indent 0) (debug t))
  `(let ((erc-modules nil)
         (erc-fill-mode t)
         (erc--fill-wrap-scrolltobottom-exempt-p t)
         (erc-fill-wrap-merge nil)
         (erc-insert-modify-hook '(erc-fill))
         (erc-insert-post-hook nil)
         (erc-send-post-hook nil))
     (unwind-protect
         (with-temp-buffer
           (erc-mode)
           (erc-fill-wrap-mode 1)
           (erc-zr-reply-mode 1)
           ,@body)
       (erc-zr-reply-mode -1))))

(defun zr-erc-display-test--wrapped (name &optional id parent outgoing text)
  "Insert a relay from NAME with optional ID and PARENT through ERC hooks.
OUTGOING inserts a locally sent reply instead.  TEXT overrides the relay body.
Retain ERC's message metadata
after the post hook, as `erc-insert-line' does."
  (goto-char (point-max))
  (let* ((start (point))
         (sender (if outgoing "me" "bot"))
         (body (or text (concat "[" name "] hello")))
         (erc--msg-props (make-hash-table))
         (erc-message-parsed
          (make-erc-response
           :sender (concat sender "!u@h") :command "PRIVMSG" :contents body
           :unparsed (concat "@msgid=" (or id "test")
                             (and parent (concat ";+reply=" parent))
                             " :" sender " PRIVMSG #c :" body))))
    (puthash 'erc--msg 'PRIVMSG erc--msg-props)
    (puthash 'erc--spkr sender erc--msg-props)
    (puthash 'erc--pfx #'erc--pfx-skip-spkr-fwd erc--msg-props)
    (puthash 'erc--ts (current-time) erc--msg-props)
    (insert "<" (propertize sender 'erc--speaker sender) "> " body "\n")
    (save-restriction
      (narrow-to-region start (point-max))
      (if outgoing
          (let ((zr-erc-reply--outgoing (cons "#c" parent)))
            (zr-erc-reply--outgoing-insert)
            (erc-fill)
            (run-hooks 'erc-send-post-hook))
        (run-hooks 'erc-insert-modify-hook 'erc-insert-post-hook))
      (add-text-properties start (1+ start)
                           (map-into erc--msg-props 'plist)))
    (setq erc-insert-marker (copy-marker (point-max)))
    start))

(defun zr-erc-display-test--wrap-prefix (text)
  "Return the expected first-line prefix for visible prefix TEXT.
Measure a separate buffer containing the literal rendered text."
  (let ((width (with-temp-buffer
                 (insert text)
                 (erc-fill--wrap-measure (point-min) (point-max)))))
    `(space :width (- erc-fill--wrap-value ,width))))

(ert-deftest zr-erc-display-wrap-multiline-refresh-and-native-refill ()
  (dolist (erc-fill-wrap-use-pixels '(nil t))
    (dolist (stamp-function '(nil erc-insert-timestamp-left erc-insert-timestamp-right))
      (zr-erc-display-test--with-wrap
        (let ((erc-timestamp-only-if-changed-flag nil)
              (zr-erc-display-rules
               '((:source body :regexp "\\[\\([^]]+\\)\\] "
                  :replace-sender "\\1" :replace-text ""))))
          (when stamp-function
            (add-hook 'erc-insert-post-hook
                      (lambda () (funcall stamp-function (copy-sequence "[00:00]"))) 70 t))
          (erc-zr-display-mode 1)
          (let* ((start (zr-erc-display-test--wrapped
                         "Alias" "multiline" nil nil "[Alias] first\n\n  second\nlast\n"))
                 (end (marker-position erc-insert-marker))
                 (original (buffer-substring-no-properties start end)))
            (zr-erc-display-test--wrapped "Next")
            (dolist (action '(refresh refill repair nudge disable enable))
              (pcase action
                ('refresh (dotimes (_ 2) (zr-erc-display-refresh)))
                ('refill (erc-fill-wrap-refill-buffer nil))
                ('repair (erc-fill-wrap-refill-buffer t))
                ('nudge (erc-fill--wrap-nudge 3))
                ('disable (erc-zr-display-mode -1))
                ('enable (erc-zr-display-mode 1)))
              (should (equal (get-char-property start 'line-prefix)
                             (zr-erc-display-test--wrap-prefix
                              (if erc-zr-display-mode "<Alias> " "<bot> "))))
              ;; Uniform text properties keep native refilling on message boundaries.
              (should-not (text-property-not-all start (1- end) 'line-prefix
                                                (get-text-property start 'line-prefix)))
              (save-excursion
                (goto-char start)
                (search-forward "first\n" end)
                (while (< (point) (1- end))
                  (should (equal (get-char-property (point) 'line-prefix)
                                 '(space :width erc-fill--wrap-value)))
                  (should (equal (get-char-property (point) 'wrap-prefix)
                                 '(space :width erc-fill--wrap-value)))
                  (forward-line)))
              (should (equal (buffer-substring-no-properties start end) original)))))))))

(ert-deftest zr-erc-display-wrap-multiline-replies ()
  (dolist (outgoing '(nil t))
    (zr-erc-display-test--with-wrap
      (let ((zr-erc-display-rules
             '((:source body :regexp "\\[\\([^]]+\\)\\] "
                :replace-sender "\\1" :replace-text ""))))
        (erc-zr-display-mode 1)
        (zr-erc-display-test--wrapped "Parent" "parent")
        (let* ((start (zr-erc-display-test--wrapped
                       "Child" "child" "parent" outgoing "[Child] first\n  second\nlast"))
               (body (1+ (button-end (button-at start))))
               (original (buffer-substring-no-properties start (point-max))))
          (dotimes (_ 2)
            (should (equal (get-char-property start 'line-prefix)
                           '(space :width erc-fill--wrap-value)))
            (should (equal (get-char-property body 'line-prefix)
                           (zr-erc-display-test--wrap-prefix
                            (if outgoing "<me> " "<Child> "))))
            (save-excursion
              (goto-char body)
              (search-forward "\n")
              (should (equal (get-char-property (point) 'line-prefix)
                             '(space :width erc-fill--wrap-value))))
            (erc-fill-wrap-refill-buffer nil)
            (zr-erc-display-refresh))
          (should (equal (buffer-substring-no-properties start (point-max)) original)))))))

(ert-deftest zr-erc-display-wrap-width-refresh-and-restore ()
  (dolist (erc-fill-wrap-use-pixels '(nil t))
    (zr-erc-display-test--with-wrap
      (let ((erc-fill-column 12)
            (zr-erc-display-rules
             '((:source body :regexp "\\[\\([^]]+\\)\\] "
                :replace-sender "\\1" :replace-text ""))))
        (erc-zr-display-mode 1)
        (let* ((first (zr-erc-display-test--wrapped "終🍥"))
               (second (zr-erc-display-test--wrapped "A much longer name"))
               (original (buffer-substring-no-properties (point-min) (point-max))))
          (should visual-line-mode)
          (should (= (cl-count ?\n original) 2))
          (dolist (entry `((,first . "<終🍥> ") (,second . "<A much longer name> ")))
            (should (equal (get-text-property (car entry) 'line-prefix)
                           (zr-erc-display-test--wrap-prefix (cdr entry))))
            (should (equal (get-text-property (car entry) 'wrap-prefix)
                           '(space :width erc-fill--wrap-value))))
          ;; Two different relay names from the same IRC sender stay visible.
          (should-not (text-property-not-all first (point-max) 'erc-fill--wrap-merge nil))
          (goto-char (point-max))
          (insert (propertize "ERC> input\n" 'line-prefix "prompt" 'wrap-prefix "input"))
          (let ((prompt (buffer-substring erc-insert-marker (point-max))))
            ;; Refreshing while narrowed must leave the input area's properties alone.
            (save-restriction
              (narrow-to-region erc-insert-marker (point-max))
              (erc-zr-display-mode -1))
            (dolist (pos (list first second))
              (should (equal (get-text-property pos 'line-prefix)
                             (zr-erc-display-test--wrap-prefix "<bot> "))))
            (should (equal (buffer-substring erc-insert-marker (point-max)) prompt)))
          (erc-zr-display-mode 1)
          (setq zr-erc-display-rules '((:source sender :replace-sender "")))
          (zr-erc-display-refresh)
          (dolist (pos (list first second))
            (should (equal (get-text-property pos 'line-prefix)
                           (zr-erc-display-test--wrap-prefix "<> "))))
          (should (equal (buffer-substring-no-properties (point-min) erc-insert-marker)
                         original))
          (setq zr-erc-display-rules nil)
          (zr-erc-display-refresh)
          (should (equal (get-text-property first 'line-prefix)
                         (zr-erc-display-test--wrap-prefix "<bot> "))))))))

(ert-deftest zr-erc-display-wrap-history-replies-and-native-refill ()
  (zr-erc-display-test--with-wrap
    (let ((erc-zr-reply-mode t)
          (zr-erc-display-rules
           '((:source body :regexp "\\[\\([^]]+\\)\\] "
              :replace-sender "\\1" :replace-text ""))))
      ;; Enable display after receiving wrapped history.
      (zr-erc-display-test--wrapped "終🍥" "parent")
      (let ((child (zr-erc-display-test--wrapped "Other" "child" "parent")))
        (erc-zr-display-mode 1)
        (should (equal (get-char-property child 'line-prefix)
                       '(space :width erc-fill--wrap-value)))
        (should (equal (get-char-property (1+ (button-end (button-at child))) 'line-prefix)
                       (zr-erc-display-test--wrap-prefix "<Other> ")))
        (let ((outgoing (zr-erc-display-test--wrapped "Local" nil "parent" t)))
          (should (equal (get-char-property outgoing 'line-prefix)
                         '(space :width erc-fill--wrap-value)))
          (should (equal (get-char-property
                          (1+ (button-end (button-at outgoing))) 'line-prefix)
                         (zr-erc-display-test--wrap-prefix "<me> ")))
          (let ((before (buffer-string)))
            (erc-fill-wrap-refill-buffer nil)
            (should (equal (buffer-string) before))
            (zr-erc-display-refresh)
            (zr-erc-display-refresh)
            (should (equal (buffer-string) before)))
          (erc-fill--wrap-nudge 3)
          (should (equal (get-text-property child 'wrap-prefix)
                         '(space :width erc-fill--wrap-value)))
          (erc-zr-display-mode -1)
          (should (equal (get-char-property child 'line-prefix)
                         '(space :width erc-fill--wrap-value)))
          (should (equal (get-char-property
                          (1+ (button-end (button-at child))) 'line-prefix)
                         (zr-erc-display-test--wrap-prefix "<bot> ")))
          (should (equal (get-char-property
                          (1+ (button-end (button-at outgoing))) 'line-prefix)
                         (zr-erc-display-test--wrap-prefix "<me> "))))))))

(ert-deftest zr-erc-display-wrap-reply-keeps-annotation-when-merging ()
  (dolist (erc-fill-wrap-use-pixels '(nil t))
    (zr-erc-display-test--with-wrap
      (setq-local erc-fill-wrap-merge t)
      (zr-erc-display-test--wrapped "Original" "parent")
      (let* ((child (zr-erc-display-test--wrapped "Reply" "child" "parent"))
             (body (1+ (button-end (button-at child)))))
        (dolist (repair '(nil t))
          (erc-fill-wrap-refill-buffer repair)
          (should-not (get-char-property child 'display))
          (should-not (text-property-not-all child body 'erc-fill--wrap-merge nil))
          (should (equal (get-char-property child 'line-prefix)
                         '(space :width erc-fill--wrap-value)))
          (should (equal (get-char-property body 'display) ""))
          (should (equal (marker-position erc-fill--wrap-last-msg) child))
          (should (= (length (cl-remove-if-not
                             (lambda (ov) (overlay-get ov 'zr-erc-reply-wrap))
                             (overlays-in child body)))
                     1)))
        ;; The next message must still merge against the reply's metadata.
        (let ((next (zr-erc-display-test--wrapped "Next" "next")))
          (should (equal (get-char-property next 'display) "")))
        (goto-char body)
        (zr-erc-reply-jump)
        (should (= (point) (zr-erc-reply--find "parent")))))))

(ert-deftest zr-erc-display-wrap-reply-margin-timestamps ()
  (dolist (stamp-function '(erc-insert-timestamp-left erc-insert-timestamp-right))
    (zr-erc-display-test--with-wrap
      (let ((erc-timestamp-only-if-changed-flag nil)
            (zr-erc-display-rules
             '((:source body :regexp "\\[\\([^]]+\\)\\] "
                :replace-sender "\\1" :replace-text ""))))
        (add-hook 'erc-insert-post-hook
                  (lambda () (funcall stamp-function (copy-sequence "[00:00]"))) 70)
        (zr-erc-display-test--wrapped "Original" "parent")
        (let* ((child (zr-erc-display-test--wrapped "Other" "child" "parent"))
               (button (next-button child t))
               (body (1+ (button-end button)))
               (original (buffer-substring-no-properties child (point-max))))
          (dotimes (_ 2)
            (should (equal (get-char-property child 'line-prefix)
                           '(space :width erc-fill--wrap-value)))
            (should (equal (get-char-property body 'line-prefix)
                           (zr-erc-display-test--wrap-prefix "<bot> ")))
            (erc-fill-wrap-refill-buffer nil))
          (erc-zr-display-mode 1)
          (should (equal (get-char-property body 'line-prefix)
                         (zr-erc-display-test--wrap-prefix "<Other> ")))
          (should (equal (buffer-substring-no-properties child (point-max)) original)))))))

(ert-deftest zr-erc-display-wrap-margin-timestamps ()
  (dolist (stamp-function '(erc-insert-timestamp-left erc-insert-timestamp-right))
    (zr-erc-display-test--with-wrap
      (let ((erc-timestamp-only-if-changed-flag t)
            (zr-erc-display-rules
             '((:source body :regexp "\\[\\([^]]+\\)\\] "
                :replace-sender "\\1" :replace-text ""))))
        (erc-zr-display-mode 1)
        (add-hook 'erc-insert-post-hook
                  (lambda () (funcall stamp-function (copy-sequence "[00:00]"))) 70 t)
        (dotimes (_ 2)
          (let* ((start (zr-erc-display-test--wrapped "終🍥"))
                 (original (buffer-substring-no-properties start (point-max))))
            (should (equal (get-text-property start 'line-prefix)
                           (zr-erc-display-test--wrap-prefix "<終🍥> ")))
            (goto-char start)
            (search-forward "[終🍥] ")
            (should (equal (get-char-property (- (point) 5) 'display) ""))
            (erc-zr-display-mode -1)
            (should (equal (get-text-property start 'line-prefix)
                           (zr-erc-display-test--wrap-prefix "<bot> ")))
            (erc-zr-display-mode 1)
            (should (equal (get-text-property start 'line-prefix)
                           (zr-erc-display-test--wrap-prefix "<終🍥> ")))
            (should (equal (buffer-substring-no-properties start (point-max)) original))))))))

(ert-deftest zr-erc-display-break-and-multiple-replacements ()
  ;; Multiple rules without :break all apply (sender + multiple texts).
  (let ((zr-erc-display-rules
         '((:source sender :regexp "\\`\\(.+\\)-[0-9]+/onebot\\'" :replace-sender "\\1")
           (:selector (:body "\\[图片\\] ")
            :source body :regexp "https?://[^[:space:]]+" :replace-text "[看看]")
           (:selector (:body "\\`\\[合并转发\\] ")
            :source body :regexp "\\[查看合并转发：\\(/join #[^]\n]+\\)\\]" :replace-text "[查看合并转发]"))))
    (let ((res (zr-erc-display--match
                '(:sender "Alice-12345/onebot"
                  :body "[合并转发] 记录\n[查看合并转发：/join #test]"))))
      (should (equal (plist-get res :sender) "Alice"))
      (should (equal (plist-get res :text) "[查看合并转发]"))
      (should (equal (plist-get res :source) 'body)))

    ;; With :break t, matching stops after the effective rule.
    (let ((zr-erc-display-rules
           '((:source sender :regexp "\\`\\(.+\\)-[0-9]+/onebot\\'" :replace-sender "\\1" :break t)
             (:source body :regexp "https?://[^[:space:]]+" :replace-text "[看看]"))))
      (let ((res (zr-erc-display--match
                  '(:sender "Alice-12345/onebot"
                    :body "[图片] https://example.com/a.png"))))
        (should (equal (plist-get res :sender) "Alice"))
        (should-not (plist-get res :text))
        (should-not (plist-get res :texts))))

    ;; Overlapping text ranges: earlier rule wins.
    (let ((zr-erc-display-rules
           '((:source body :regexp "hello world" :replace-text "HI")
             (:source body :regexp "world" :replace-text "EARTH"))))
      (let ((res (zr-erc-display--match '(:body "hello world"))))
        (should (equal (plist-get res :text) "HI"))
        (should (= (length (or (plist-get res :texts) (list res))) 2))))

    ;; Buffer test: both sender and body overlay are applied in live ERC buffer.
    (with-temp-buffer
      (erc-mode)
      (erc-zr-display-mode 1)
      (let* ((body "[图片] https://example.com/pic.png")
             (erc-message-parsed
              (make-erc-response :sender "Alice-12345/onebot!u@h" :command "PRIVMSG"
                                 :contents body
                                 :unparsed ":Alice-12345/onebot PRIVMSG #c :[图片] https://example.com/pic.png")))
        (insert "<Alice-12345/onebot> [图片] https://example.com/pic.png\n")
        (put-text-property (point-min) (point-max) 'erc-parsed erc-message-parsed)
        (put-text-property 2 20 'erc--speaker "Alice-12345/onebot")
        (run-hooks 'erc-insert-post-hook)
        (should (equal (get-char-property 2 'display) "Alice"))
        (search-backward "https")
        (should (equal (get-char-property (point) 'display) "[看看]"))))))

(ert-deftest zr-erc-display-repeated-rule-matches ()
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\[\\([^]]+\\)\\]"
            :replace-sender "\\1" :replace-text "<\\1>"))))
    (let* ((body "[First][Second] [First]")
           (result (zr-erc-display--match (list :body body)))
           (texts (plist-get result :texts)))
      (should (equal (plist-get result :sender) "First"))
      (should (equal (mapcar (lambda (item) (plist-get item :text)) texts)
                     '("<First>" "<Second>" "<First>")))
      (should (equal (mapcar (lambda (item)
                              (list (plist-get item :begin) (plist-get item :end)))
                            texts)
                     '((0 7) (7 15) (16 23))))
      (should (cl-every (lambda (item) (equal (plist-get item :value) body)) texts)))))

(ert-deftest zr-erc-display-repeated-matches-break-after-rule ()
  (let ((zr-erc-display-rules
         '((:source body :regexp "\\[[^]]+\\]" :replace-text "" :break t)
           (:source sender :replace-sender "fallback"))))
    (let ((result (zr-erc-display--match '(:sender "bot" :body "[One] [Two]"))))
      (should-not (plist-get result :sender))
      (should (equal (mapcar (lambda (item) (plist-get item :text))
                            (plist-get result :texts))
                     '("" ""))))))

(ert-deftest zr-erc-display-repeated-match-callbacks ()
  (let* ((context '(:sender "bot" :body "[skip] [Name] [Other]"))
         (calls nil)
         (zr-erc-display-rules
          (list (list :source 'body :regexp "\\[\\([^]]+\\)\\]" :break t
                      :replace-sender
                      (lambda (data)
                        (let ((name (aref (plist-get data :groups) 1)))
                          (push name calls)
                          ;; A callback's searches must not disturb the next match.
                          (string-match "unrelated" "unrelated")
                          (unless (equal name "skip") name)))
                      :replace-text "<\\1>")
                '(:source sender :replace-sender "fallback"))))
    (let ((result (zr-erc-display--match context)))
      (should (equal (nreverse calls) '("skip" "Name" "Other")))
      (should (equal (plist-get result :sender) "Name"))
      (should (equal (mapcar (lambda (item) (plist-get item :text))
                            (plist-get result :texts))
                     '("<skip>" "<Name>" "<Other>"))))))

(ert-deftest zr-erc-display-repeated-matches-empty-and-whole-source ()
  (let ((zr-erc-display-rules
         '((:source body :regexp "x*" :replace-text "X"))))
    (let ((result (zr-erc-display--match '(:body "axbxx"))))
      (should (equal (mapcar (lambda (item)
                              (list (plist-get item :begin) (plist-get item :end)))
                            (plist-get result :texts))
                     '((1 2) (3 5)))))
    (should-not (zr-erc-display--match '(:body ""))))
  (let ((zr-erc-display-rules
         '((:source body :replace-text "whole"))))
    (should (equal (zr-erc-display--match '(:body "one two"))
                   '(:sender nil :text "whole" :source body :value "one two" :begin 0 :end 7)))
    (should-not (zr-erc-display--match '(:body "")))))

(ert-deftest zr-erc-display-repeated-text-overlays-and-replies ()
  (let ((erc-modules nil)
        (erc-zr-reply-mode t))
    (dolist (source '(body rendered))
      (let ((zr-erc-display-rules
             (list (list :source source :regexp "\\[Same\\]" :replace-text "ALL")
                   ;; Later overlapping candidates must not override this rule.
                   (list :source source :regexp "Same" :replace-text "LATER"))))
        (with-temp-buffer
          (erc-mode)
          (erc-zr-display-mode 1)
          (zr-erc-display-test--formatted "[Same] then [Same]" "[Same] then [Same]" "a")
          (let ((child (zr-erc-display-test--relay "b" "Reply" "a"))
                (original (buffer-string)))
            (dotimes (_ 2)
              (goto-char (point-min))
              (dotimes (_ 4)
                (search-forward "[Same]")
                (should (equal (get-char-property (- (point) 6) 'display) "ALL"))
                (should (equal (get-char-property (- (point) 5) 'display) "ALL")))
              (should (equal (buffer-string) original))
              (button-activate (button-at child))
              (should (= (point) (point-min)))
              (erc-zr-display-mode -1)
              (should-not (overlays-in (point-min) (point-max)))
              (erc-zr-display-mode 1))))))))

(provide 'zr-erc-display-test)
;;; zr-erc-display-test.el ends here
