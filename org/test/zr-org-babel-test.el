;;; zr-org-babel-test.el --- Tests for zr-org-babel -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'zr-org-babel)
(require 'zr-test-helpers)

(ert-deftest zr-org-babel-test-nearby-ssh-links-open-once ()
  (dolist (mode '(org-mode fundamental-mode))
    (dolist (hook '(nil (zr-org-link-open-at-point)))
      (dolist (position '(before inside after start))
        (with-temp-buffer
          (insert "Before\n\n[[https://example.com/path][Example]]\n\nAfter\n")
          (funcall mode)
          (pcase position
            ('before (goto-char (point-min)))
            ('inside (goto-char (point-min)) (search-forward "example"))
            (_ (goto-char (point-max))))
          (let ((origin (point))
                (org-open-at-point-functions hook)
                (argument (pcase position ('after '-) ('start '(4))))
                sent)
            (cl-letf (((symbol-function 'getenv)
                       (lambda (variable &optional _frame)
                         (when (equal variable "SSH_CONNECTION") "ssh-session")))
                      ((symbol-function 'zr-wezterm-send-json)
                       (lambda (payload) (push payload sent) nil))
                      ((symbol-function 'browse-url)
                       (lambda (&rest _) (ert-fail "Unexpected browser fallback"))))
              (zr-org-babel-execute-nearby argument)
              (should (equal sent '(((type . "open_uri")
                                    (uri . "https://example.com/path")))))
              (should (= (point) origin)))))))))

(ert-deftest zr-org-babel-test-nearby-local-links-use-browser ()
  (dolist (mode '(org-mode fundamental-mode))
    (with-temp-buffer
      (insert "Before\n\nhttps://example.com/path\n")
      (funcall mode)
      (goto-char (point-min))
      (let ((org-open-at-point-functions nil)
            opened)
        (cl-letf (((symbol-function 'getenv) (lambda (&rest _) nil))
                  ((symbol-function 'zr-wezterm-send-json)
                   (lambda (&rest _) (ert-fail "Unexpected WezTerm request")))
                  ((symbol-function 'browse-url)
                   (lambda (url &rest _) (push url opened))))
          (zr-org-babel-execute-nearby)
          (should (equal opened '("https://example.com/path"))))))))

(ert-deftest zr-org-babel-test-named-block-and-call-discovery ()
  (zr-test-with-org-buffer
      "#+name: source\n#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n#+name: caller\n#+call: source()\n"
    (should (equal (mapcar #'car (zr-org-babel-blocks)) '("source" "caller")))))

(ert-deftest zr-org-babel-test-babel-respects-confirmation ()
  (zr-test-with-org-buffer "#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n"
    (let ((org-confirm-babel-evaluate t)
          asked)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _)
                   (setq asked t)
                   nil)))
        (should-not (zr-org-babel-execute)))
      (should asked)
      (should-not (string-match-p "RESULTS" (buffer-string))))))

(ert-deftest zr-org-babel-test-babel-executes-block-and-call ()
  (zr-test-with-org-buffer
      "#+name: source\n#+begin_src emacs-lisp :var x=3 :results silent\n(+ x 2)\n#+end_src\n#+name: caller\n#+call: source(x=5)\n"
    (let ((org-confirm-babel-evaluate nil))
      (should (= (zr-org-babel-execute-named "source") 5))
      (should (= (zr-org-babel-execute-named "caller") 7))
      (should-error (zr-org-babel-execute-named "missing") :type 'user-error))))

(defun zr-org-babel-test--check-preview (text name expected)
  "Check that expanding NAME in TEXT displays EXPECTED without editing TEXT."
  (save-window-excursion
    (zr-test-with-org-buffer text
      (switch-to-buffer (current-buffer))
      (goto-char (cdr (assoc name (zr-org-babel-blocks))))
      (set-buffer-modified-p nil)
      (let ((source (current-buffer))
            (origin (point))
            (org-src-window-setup 'current-window))
        (unwind-protect
            (progn
              (call-interactively #'zr-org-babel-expand)
              (with-current-buffer source
                (should (= (point) origin))
                (should (equal (buffer-string) text))
                (should-not (buffer-modified-p)))
              (with-current-buffer (window-buffer)
                (should (org-src-edit-buffer-p))
                (should buffer-read-only)
                (should (string-prefix-p "*Org-Babel Preview " (buffer-name)))
                (should (equal (buffer-string) expected))
                (org-edit-src-abort)))
          (with-current-buffer (window-buffer)
            (when (org-src-edit-buffer-p)
              (org-edit-src-abort))))))))

(ert-deftest zr-org-babel-test-expand-displays-preview-in-all-compilation-modes ()
  "Expansion must display a preview even when the command is native compiled."
  (dolist (compiler '(identity byte-compile native-compile))
    (when (or (not (eq compiler 'native-compile))
              (and (fboundp 'native-comp-available-p) (native-comp-available-p)))
      (when (eq compiler 'native-compile) (require 'comp))
      (cl-letf (((symbol-function 'zr-org-babel-expand)
                 (funcall compiler (symbol-function 'zr-org-babel-expand))))
        (zr-org-babel-test--check-preview
         "#+name: default-config\n#+begin_src json :tangle no\n{\n  \"enable\": true,\n  \"servers\": []\n}\n#+end_src\n"
         "default-config" "{\n  \"enable\": true,\n  \"servers\": []\n}")))))

(ert-deftest zr-org-babel-test-expand-call-resolves-arguments-and-noweb ()
  (zr-org-babel-test--check-preview
   "#+name: source\n#+begin_src emacs-lisp :var x=3 :noweb yes\n<<fragment>>\n#+end_src\n#+name: fragment\n#+begin_src emacs-lisp\n(+ x 2)\n#+end_src\n#+name: caller\n#+call: source(x=5)\n"
   "caller" "(let ((x '5))\n(+ x 2)\n)"))

(ert-deftest zr-org-babel-test-display-result-refreshes-only-result-link ()
  "Refresh the result preview without moving point or touching nearby links."
  (let* (seen
         (org-link-parameters
          (cons (list "file" :preview
                      (lambda (overlay path _link)
                        (push path seen)
                        (overlay-put overlay 'display path)
                        t))
                org-link-parameters)))
    (zr-test-with-org-buffer
        "[[file:before.png]]\n\n#+begin_src emacs-lisp :results file\n\"result.png\"\n#+end_src\n\n#+RESULTS:\n[[file:result.png]]\n\n[[file:after.png]]\n"
      (unwind-protect
          (progn
            (org-link-preview-region)
            (should (= (length org-link-preview-overlays) 3))
            (let ((neighbors
                   (cl-remove-if
                    (lambda (overlay)
                      (equal (overlay-get overlay 'display) "result.png"))
                    org-link-preview-overlays))
                  (result
                   (cl-find "result.png" org-link-preview-overlays
                            :key (lambda (overlay) (overlay-get overlay 'display))
                            :test #'equal)))
              (search-forward "#+begin_src")
              (let ((origin (point)))
                (setq seen nil)
                (zr-org-babel-display-result)
                (should (= (point) origin)))
              (should (equal seen '("result.png")))
              (should-not (overlay-buffer result))
              (should (= (length org-link-preview-overlays) 3))
              (dolist (overlay neighbors)
                (should (eq (overlay-buffer overlay) (current-buffer)))
                (should (memq overlay org-link-preview-overlays)))))
        (org-link-preview-clear)))))

(ert-deftest zr-org-babel-test-json-format-is-contained-in-block ()
  (zr-test-with-org-buffer
      "* Heading\n#+begin_src json\n{\"a\":1,\"b\":2}\n#+end_src\nAfter\n"
    (forward-line 2)
    (zr-org-babel-format-json)
    (should (string-prefix-p "* Heading\n#+begin_src json\n" (buffer-string)))
    (should (string-suffix-p "#+end_src\nAfter\n" (buffer-string)))
    (should (string-match-p "\n.*\"b\"" (buffer-string)))))

(ert-deftest zr-org-babel-test-invalid-json-does-not-edit ()
  (zr-test-with-org-buffer "#+begin_src json\n{\"broken\":}\n#+end_src\n"
    (let ((original (buffer-string)))
      (should-error (zr-org-babel-format-json))
      (should (equal original (buffer-string))))))

(ert-deftest zr-org-babel-test-completion-bounds-are-org-buffer-positions ()
  (zr-test-with-org-buffer "* Heading\n#+begin_src emacs-lisp\n(messa)\n#+end_src\n"
    (search-forward "messa")
    (let ((position (point)))
      (unwind-protect
          (let ((result (zr-org-babel-completion-at-point)))
            (should result)
            (should (= (nth 1 result) position))
            (should (equal (buffer-substring (car result) (cadr result)) "messa"))
            (should (member "message" (all-completions "messa" (nth 2 result)))))
        (zr-org-babel--clear-completion)))))

(ert-deftest zr-org-babel-test-bat-handler-restores-original ()
  (let ((old (and (fboundp 'org-babel-variable-assignments:bat)
                  (symbol-function 'org-babel-variable-assignments:bat))))
    (unwind-protect
        (progn
          (zr-org-babel-bat-mode 1)
          (zr-org-babel-bat-mode 1)
          (should
           (equal (org-babel-variable-assignments:bat '((:var . (name . "a b")) ))
                  '("set \"name=a b\"")))
          (zr-org-babel-bat-mode -1)
          (should (equal old (and (fboundp 'org-babel-variable-assignments:bat)
                                  (symbol-function 'org-babel-variable-assignments:bat)))))
      (zr-org-babel-bat-mode -1))))

(provide 'zr-org-babel-test)
;;; zr-org-babel-test.el ends here
