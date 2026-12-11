;;; zr-erc-media-test.el --- Tests for ERC file insertion -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'zr-test-helpers)
(require 'zr-tramp-webdav)
(require 'zr-erc-multiline)
(eval-and-compile
  (load (expand-file-name "../zr-erc-media.el"
                          (file-name-directory
                           (or load-file-name
                               (bound-and-true-p byte-compile-current-file)
                               buffer-file-name)))
        nil 'nomessage))

(defmacro zr-erc-media-test--conversation (&rest body)
  "Run BODY in an ERC input buffer without connecting or enabling modules."
  (declare (indent 0) (debug t))
  `(let ((erc-modules nil))
     (with-temp-buffer
       (erc-mode)
       (insert "history\nERC> ")
       (setq erc-input-marker (copy-marker (point)))
       ,@body)))

(ert-deftest zr-erc-media-select-file-preserves-full-path-and-draft ()
  (zr-test-with-temp-directory
    (make-directory "相册")
    (let ((file (expand-file-name "相册/猫 (1) %?#.png")))
      (write-region "image" nil file nil 'silent)
      (zr-erc-media-test--conversation
        (should-not zr-erc-media-directory)
        (should-not zr-erc-media-link-format)
        (insert "before after")
        (goto-char (+ erc-input-marker 6))
        (cl-letf (((symbol-function 'insert-file-contents)
                   (lambda (&rest _) (ert-fail "Read file content")))
                  ((symbol-function 'erc-send-input)
                   (lambda (&rest _) (ert-fail "Sent the draft"))))
          (should (equal (zr-erc-media-insert-file file) file)))
        (should (equal (erc-user-input) (concat "before " file " after")))
        (should (equal (buffer-substring-no-properties (point-min) erc-input-marker)
                       "history\nERC> "))))))

(ert-deftest zr-erc-media-select-file-rejects-unusable-input ()
  (zr-test-with-temp-directory
    (write-region "file" nil "valid.txt" nil 'silent)
    (make-directory "folder")
    (zr-erc-media-test--conversation
      (dolist (file '("missing.txt" "folder"))
        (should-error (zr-erc-media-insert-file file) :type 'user-error)
        (should (equal (erc-user-input) "")))
      (let ((erc-input-marker nil))
        (should-error (zr-erc-media-insert-file "valid.txt") :type 'user-error))
      (goto-char (point-min))
      (zr-erc-media-insert-file "valid.txt")
      (should (equal (erc-user-input) (expand-file-name "valid.txt"))))
    (with-temp-buffer
      (should-error (zr-erc-media-insert-file "valid.txt") :type 'user-error))))

(ert-deftest zr-erc-media-directory-is-only-selection-start ()
  (zr-test-with-temp-directory
    (make-directory "initial")
    (write-region "file" nil "outside.txt" nil 'silent)
    (zr-erc-media-test--conversation
      (setq-local zr-erc-media-directory (expand-file-name "initial"))
      (should (equal (zr-erc-media-insert-file "../outside.txt")
                     (expand-file-name "outside.txt")))
      (delete-region erc-input-marker (point-max))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (_prompt directory _default mustmatch _initial predicate)
                   (should (equal directory (expand-file-name "initial/")))
                   (should mustmatch)
                   (should (eq predicate #'file-regular-p))
                   (expand-file-name "outside.txt"))))
        (call-interactively #'zr-erc-media-insert-file))
      (should (equal (erc-user-input) (expand-file-name "outside.txt"))))))

(ert-deftest zr-erc-media-compose-uses-conversation-directory-and-format ()
  (zr-test-with-temp-directory
    (make-directory "photos")
    (write-region "image" nil "photos/cat.png" nil 'silent)
    (zr-erc-media-test--conversation
      (setq-local zr-erc-media-directory (expand-file-name "photos/")
                  zr-erc-media-link-format '("[](%s)" url))
      (let ((source (current-buffer))
            (file (expand-file-name "photos/cat.png")))
        (with-temp-buffer
          (text-mode)
          (zr-erc-multiline--compose-init
           (make-zr-erc-multiline--compose :source source :target "#test"))
          (setq-local zr-erc-media-directory "/incorrect/"
                      zr-erc-media-link-format '("wrong:%s" url))
          (should (equal (zr-erc-media-insert-file "cat.png") (format "[](%s)" file)))
          (should (equal (buffer-string) (format "[](%s)" file)))
          (erase-buffer)
          (with-current-buffer source (setq-local zr-erc-media-link-format nil))
          (should (equal (zr-erc-media-insert-file "cat.png") file))
          (should (equal (buffer-string) file)))))))

(ert-deftest zr-erc-media-formatter-handles-file-paths-and-upload-urls ()
  (zr-test-with-temp-directory
    (write-region "image" nil "cat.png" nil 'silent)
    (zr-erc-media-test--conversation
      (setq-local zr-erc-media-link-format
                  (lambda (url file)
                    (if (equal url file)
                        (format "https://example.test/%s" (file-name-nondirectory file))
                      (format "[%s](%s)" (file-name-nondirectory file) url))))
      (should (equal (zr-erc-media-insert-file "cat.png")
                     "https://example.test/cat.png"))
      (delete-region erc-input-marker (point-max))
      (let ((zr-upload-backends
             '((custom . (lambda (_file done)
                           (funcall done "https://example.test/cat.png" nil) #'ignore)))))
        (cl-letf (((symbol-function 'erc-server-process-alive) (lambda () t))
                  ((symbol-function 'erc-default-target) (lambda () "#media")))
          (zr-erc-media-upload-file (expand-file-name "cat.png") 'custom)))
      (should (equal (erc-user-input) "[cat.png](https://example.test/cat.png)")))))

(defconst zr-erc-media-test--server-file
  (expand-file-name "../../test/webdav-server.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest zr-erc-media-webdav-selection-preserves-tramp-path-and-reads-only-metadata ()
  (unless (and (executable-find "python3") (executable-find "curl"))
    (ert-skip "Python 3 and curl are required"))
  (let ((output (generate-new-buffer " *erc-media-webdav*"))
        (auth-sources nil)
        (zr-http-default-options '(:proxy nil :timeout 3))
        (tramp-cache-data (make-hash-table :test #'equal))
        (tramp-verbose 0)
        (zr-tramp-webdav--passwords (make-hash-table :test #'equal))
        (zr-tramp-webdav--connected (make-hash-table :test #'equal))
        (zr-tramp-webdav-http-options nil)
        process port)
    (unwind-protect
        (progn
          (setq process (make-process
                         :name "erc-media-webdav" :buffer output
                         :command (list "python3" "-u" zr-erc-media-test--server-file)
                         :connection-type 'pipe :noquery t))
          (let ((deadline (+ (float-time) 5)))
            (while (and (not port) (< (float-time) deadline))
              (accept-process-output process 0.05)
              (with-current-buffer output
                (goto-char (point-min))
                (when (re-search-forward "PORT \\([0-9]+\\)" nil t)
                  (setq port (match-string 1)))))
            (should port))
          (let* ((default-directory (format "/webdav:127.0.0.1#%s:/dav/media/" port))
                 (file (concat default-directory "猫 (1).png")))
            (make-directory default-directory)
            (write-region "image" nil file nil 'silent)
            (zr-tramp-webdav-clear-cache)
            (zr-erc-media-test--conversation
              (let ((original (symbol-function 'zr-tramp-webdav--http-request)) requests)
                (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                           (lambda (&rest args)
                             (push (nth 1 args) requests)
                             (apply original args))))
                  (should (equal (zr-erc-media-insert-file "猫 (1).png") file))
                  (should (equal (erc-user-input) file))
                  (delete-region erc-input-marker (point-max))
                  (setq-local zr-erc-media-link-format
                              (lambda (url original)
                                (should (equal url file))
                                (should (equal original file))
                                (concat "https://example.test"
                                        (file-remote-p url 'localname))))
                  (zr-erc-media-insert-file file)
                  (should (equal (erc-user-input)
                                 "https://example.test/dav/media/猫 (1).png")))
                (should requests)
                (should-not (member "GET" requests))
                (should (cl-every (lambda (method) (member method '("PROPFIND" "HEAD")))
                                  requests))))))
      (when (process-live-p process) (delete-process process))
      (kill-buffer output))))

(provide 'zr-erc-media-test)
;;; zr-erc-media-test.el ends here
