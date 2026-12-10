;;; zr-tramp-webdav-test.el --- WebDAV integration tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise public Emacs file operations through the shared curl transport against
;; a local, in-memory WebDAV server.  No external Python packages are needed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'zr-test-helpers)
(require 'dired)

(load (expand-file-name "../zr-tramp-webdav.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil 'nomessage)

(defconst zr-tramp-webdav-test--server-file
  (expand-file-name "webdav-server.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defvar zr-tramp-webdav-test--process nil)
(defvar zr-tramp-webdav-test--port nil)
(defvar zr-tramp-webdav-test--serial 0)

(defun zr-tramp-webdav-test--stop ()
  "Stop the local test server."
  (when (process-live-p zr-tramp-webdav-test--process)
    (delete-process zr-tramp-webdav-test--process)))

(add-hook 'kill-emacs-hook #'zr-tramp-webdav-test--stop)

(defun zr-tramp-webdav-test--start ()
  "Start the HTTP fixture if needed, and return its port."
  (unless (executable-find "python3") (ert-skip "Python 3 is required"))
  (unless (process-live-p zr-tramp-webdav-test--process)
    (let ((buffer (get-buffer-create " *zr-webdav-test-server*"))
          (deadline (+ (float-time) 5)))
      (with-current-buffer buffer (erase-buffer))
      (setq zr-tramp-webdav-test--port nil
            zr-tramp-webdav-test--process
            (make-process :name "zr-webdav-test-server" :buffer buffer
                          :command (list "python3" "-u" zr-tramp-webdav-test--server-file)
                          :connection-type 'pipe :coding 'utf-8-unix :noquery t))
      (while (and (not zr-tramp-webdav-test--port) (< (float-time) deadline))
        (accept-process-output zr-tramp-webdav-test--process 0.05)
        (with-current-buffer buffer
          (goto-char (point-min))
          (when (re-search-forward "PORT \\([0-9]+\\)" nil t)
            (setq zr-tramp-webdav-test--port (match-string 1)))))
      (unless zr-tramp-webdav-test--port
        (error "WebDAV fixture did not start: %s" (with-current-buffer buffer (buffer-string))))))
  zr-tramp-webdav-test--port)

(defmacro zr-tramp-webdav-test--with-server (&rest body)
  "Run BODY with `root' bound to a fresh WebDAV collection."
  (declare (indent 0) (debug body))
  `(let* ((port (zr-tramp-webdav-test--start))
          (auth-sources nil) (auth-source-do-cache nil)
          (zr-http-default-options '(:proxy nil :timeout 3))
          (tramp-cache-data (make-hash-table :test #'equal))
          (tramp-verbose 0)
          (zr-tramp-webdav--passwords (make-hash-table :test #'equal))
          (zr-tramp-webdav--connected (make-hash-table :test #'equal))
          (zr-tramp-webdav-http-options nil)
          (root (format "/webdav:127.0.0.1#%s:/dav/test-%d/"
                        port (cl-incf zr-tramp-webdav-test--serial))))
     (unless (executable-find "curl") (ert-skip "curl is required"))
     (zr-tramp-webdav-clear-cache)
     (unwind-protect (progn (make-directory root) ,@body)
       (ignore-errors (delete-directory root t)))))

(defun zr-tramp-webdav-test--contents (file)
  "Read FILE as text."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defmacro zr-tramp-webdav-test--with-requests (&rest body)
  "Run BODY recording (METHOD PATH DEPTH) entries in `requests'."
  (declare (indent 0) (debug body))
  `(let ((original (symbol-function 'zr-tramp-webdav--http-request))
         requests)
     (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                (lambda (file method url headers data)
                  (push (list method (url-filename (url-generic-parse-url url))
                              (cdr (assoc "Depth" headers))) requests)
                  (funcall original file method url headers data))))
       ,@body)))

(ert-deftest zr-tramp-webdav-paths-and-registration ()
  (let* ((name "/webdavs:alice@example.org#8443:/dav/中文 %?#&+.txt")
         (vec (tramp-dissect-file-name name)))
    (should (eq (tramp-find-foreign-file-name-handler vec)
                #'zr-tramp-webdav-file-name-handler))
    (should (equal (zr-tramp-webdav--url vec)
                   "https://example.org:8443/dav/%E4%B8%AD%E6%96%87%20%25%3F%23%26%2B.txt"))
    (should (equal (file-remote-p name 'method) "webdavs"))
    (should (equal (expand-file-name "../other.txt" name)
                   "/webdavs:alice@example.org#8443:/dav/other.txt"))
    (should-error (expand-file-name "/ssh:jump|webdavs:host:/dav/"))))

(ert-deftest zr-tramp-webdav-http-requests-for-other-clients ()
  (let* ((file "/webdavs:alice@example.org#8443:/dav/中 文.mkv")
         (auth-sources nil)
         (zr-tramp-webdav--passwords (make-hash-table :test #'equal))
         (zr-tramp-webdav-http-options '(:headers (("X-Client" . "test")))))
    (should (equal (zr-tramp-webdav-http-request file)
                   '("https://example.org:8443/dav/%E4%B8%AD%20%E6%96%87.mkv"
                     ("X-Client" . "test"))))
    ;; Credentials entered in Emacs are shared without prompting.
    (puthash (tramp-make-tramp-file-name (tramp-dissect-file-name file) 'noloc)
             '("alice" . "secret") zr-tramp-webdav--passwords)
    (should (equal (cdr (zr-tramp-webdav-http-request file))
                   `(("X-Client" . "test")
                     ("Authorization"
                      . ,(concat "Basic " (base64-encode-string "alice:secret" t))))))
    ;; An explicit authorization header takes precedence.
    (let ((zr-tramp-webdav-http-options
           (lambda (name)
             (should (equal name file))
             '(:headers (("authorization" . "Bearer token"))))))
      (should (equal (cdr (zr-tramp-webdav-http-request file))
                     '(("Authorization" . "Bearer token")))))))

(ert-deftest zr-tramp-webdav-http-request-resolves-input-redirects ()
  "HEAD resolution preserves custom headers through the shared transport."
  (zr-tramp-webdav-test--with-server
    (let ((zr-tramp-webdav-http-options '(:headers (("X-Client" . "ffmpeg")))))
      (write-region "media" nil (concat root "redirect-target") nil 'silent)
      (should (equal (zr-tramp-webdav-http-request (concat root "redirect-source") t)
                     (zr-tramp-webdav-http-request (concat root "redirect-target"))))
      (should-error (zr-tramp-webdav-http-request (concat root "missing.mkv") t)
                    :type 'file-missing))))

(ert-deftest zr-tramp-webdav-xml-namespaces-and-status ()
  (let* ((response
          '(:url "http://example.org:80/dav/"
            :body "<multistatus xmlns='DAV:' xmlns:x='urn:unrelated'><response><href>/dav/%E4%B8%AD%25.txt</href><propstat><prop><resourcetype/><getcontentlength>5</getcontentlength><x:getetag>wrong</x:getetag><getetag>&quot;right&quot;</getetag></prop><status>HTTP/1.1 200 OK</status></propstat><propstat><prop><resourcetype><collection/></resourcetype></prop><status>HTTP/1.1 404 Not Found</status></propstat></response><response><href>http://elsewhere.invalid/dav/foreign</href><status>HTTP/1.1 200 OK</status></response></multistatus>"))
         (entries (zr-tramp-webdav--entries response)))
    (should (= (length entries) 1))
    (should (equal (plist-get (car entries) :path) "/dav/中%.txt"))
    (should (equal (plist-get (car entries) :etag) "\"right\""))
    (should (= (plist-get (car entries) :size) 5))
    (should-not (plist-get (car entries) :directory))
    (should-not (zr-tramp-webdav--href-path "/dav/a%2fb" "http://example.org/dav/"))))

(ert-deftest zr-tramp-webdav-requests-keep-the-callers-point ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "point.txt")))
      (write-region "ok" nil file nil 'silent)
      (with-temp-buffer
        (insert "Find file")
        (let ((timer (run-at-time 0 nil (lambda () (goto-char (point-min))))))
          (unwind-protect
              (progn
                (should (equal "ok" (plist-get (zr-tramp-webdav--request file "GET") :body)))
                (should (= (point) (point-max))))
            (cancel-timer timer)))))))

(ert-deftest zr-tramp-webdav-text-and-binary-roundtrip ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "中文 %?#&+[].txt"))
          (binary (concat root "raw.bin"))
          (bytes (unibyte-string 0 255 128 13 10 1 254)))
      (let ((coding-system-for-write 'utf-8-dos))
        (write-region "第一行\nsecond\n" nil file nil 'silent))
      (should (equal (zr-tramp-webdav-test--contents file) "第一行\nsecond\n"))
      (with-temp-buffer
        (insert "old contents")
        (let ((result (insert-file-contents file nil nil nil t)))
          (should (equal (car result) file))
          (should (= (cadr result) (length "第一行\nsecond\n"))))
        (should (equal (buffer-string) "第一行\nsecond\n")))
      (let ((coding-system-for-write 'no-conversion))
        (write-region bytes nil binary nil 'silent))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally binary)
        (should (equal (buffer-string) bytes)))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally binary nil 1 4)
        (should (equal (buffer-string) (substring bytes 1 4))))
      (let ((copy (file-local-copy binary)))
        (unwind-protect
            (should (equal (zr-tramp-webdav--read-bytes copy) bytes))
          (delete-file copy))))))

(ert-deftest zr-tramp-webdav-listing-completion-and-dired ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "中文 note.txt"))
          (directory (concat root "folder/")))
      (write-region "hello" nil file nil 'silent)
      (make-directory directory)
      (should (equal (directory-files root) '("." ".." "folder" "中文 note.txt")))
      (should-not (directory-files root nil nil nil 0))
      (should (equal (directory-files root t "txt$") (list file)))
      (should (equal (file-name-all-completions "f" root) '("folder/")))
      (should (equal (file-name-completion "中文" root) "中文 note.txt"))
      (should (file-directory-p directory))
      (should (file-directory-p (directory-file-name directory)))
      (should (file-equal-p directory (directory-file-name directory)))
      (should (file-regular-p file))
      (should (= (file-attribute-size (file-attributes file)) 5))
      (should (equal (file-attribute-user-id (file-attributes file 'string)) "unknown"))
      (let ((buffer (dired-noselect root)))
        (unwind-protect
            (with-current-buffer buffer
              (should (dired-goto-file file))
              (should (equal (dired-get-filename) file)))
          (kill-buffer buffer)))
      ;; The listing was cached before deletion; mutations must invalidate it.
      (delete-file file)
      (should (equal (directory-files root) '("." ".." "folder")))
      (should-not (file-exists-p file)))))

(ert-deftest zr-tramp-webdav-background-cache-misses-are-quiet ()
  (let* ((root "/webdav:background.example.invalid:/dav/")
         (file (concat root "note.txt"))
         (tramp-cache-data (make-hash-table :test #'equal))
         (tramp-verbose 0)
         (auth-sources nil)
         (non-essential t)
         (requests 0)
         (debug-messages 0)
         results)
    (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
               (lambda (&rest _args)
                 (cl-incf requests)
                 '(:status 404)))
              ((symbol-function 'tramp-debug-message)
               (lambda (&rest _args) (cl-incf debug-messages))))
      (dolist (call `((file-attributes ,file)
                      (file-exists-p ,file)
                      (file-directory-p ,root)
                      (directory-files ,root)
                      (directory-files-and-attributes ,root)
                      (file-name-all-completions "" ,root)
                      (file-name-completion "n" ,root)))
        (push (condition-case err
                  (apply (car call) (cdr call))
                (file-error err))
              results)))
    (should (= requests 0))
    ;; TRAMP used to force level-10 backtraces even with verbosity zero.
    (should (= debug-messages 0))
    (should (cl-every #'null results))
    ;; Skipping a request must not cache a false "missing" result.
    (with-parsed-tramp-file-name file nil
      (should (eq (tramp-get-file-property v localname "zr-webdav-stat"
                                          tramp-cache-undefined)
                  tramp-cache-undefined)))
    (with-parsed-tramp-file-name root nil
      (should (eq (tramp-get-file-property v localname "directory-webdav"
                                          tramp-cache-undefined)
                  tramp-cache-undefined)))))

(ert-deftest zr-tramp-webdav-background-completion-reuses-known-endpoints ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "note.txt"))
          (directory (concat root "folder/")))
      (write-region "hello" nil file nil 'silent)
      (make-directory directory)
      (zr-tramp-webdav-clear-cache)
      (let* ((transport 'zr-tramp-webdav--http-request)
             (original (symbol-function transport))
             (requests 0))
        (cl-letf (((symbol-function transport)
                   (lambda (&rest args)
                     (cl-incf requests)
                     (apply original args))))
          (let ((non-essential t))
            (should-not (file-exists-p file))
            (should-not (directory-files root))
            (should-not (file-name-all-completions "" root)))
          (should (= requests 0))
          (should (file-exists-p file))
          (should (= requests 1))
          (let ((non-essential t))
            (should-not (directory-files root))
            (should (equal (file-name-all-completions "f" root) '("folder/")))
            (should (equal (directory-files root) '("." ".." "folder" "note.txt"))))
          (should (= requests 2))
          (let ((non-essential t))
            (dotimes (_ 3)
              (should (file-directory-p directory))
              (should (file-directory-p root))
              (should (= (file-attribute-size (file-attributes file)) 5))
              (should (equal (file-name-all-completions "f" root) '("folder/")))
              (should (equal (directory-files root t "txt$") (list file)))))
          (should (= requests 2))
          ;; Automatic completion also reuses expired or bypassed metadata.
          (let ((non-essential t)
                (remote-file-name-inhibit-cache t))
            (should (file-attributes file))
            (should (equal (directory-files root) '("." ".." "folder" "note.txt"))))
          (should (= requests 2))
          (let ((non-essential t)
                (remote-file-name-inhibit-cache t))
            (should (equal (file-name-completion "f" root) "folder/")))
          (should (= requests 2))
          (let ((non-essential t))
            (should (file-exists-p file))
            (should (equal (directory-files root) '("." ".." "folder" "note.txt"))))
          (let ((remote-file-name-inhibit-cache t))
            (should (equal (directory-files root) '("." ".." "folder" "note.txt"))))
          (should (= requests 3)))))))

(ert-deftest zr-tramp-webdav-fido-reuses-dired-listing-and-skips-parent ()
  "Typing a new name must not refresh Dired's listing or probe ../."
  (require 'icomplete)
  (zr-tramp-webdav-test--with-server
    (make-directory (concat root "test/"))
    ;; With multiple entries, TRAMP retains ./ and ../ as candidates for
    ;; file-name-completion.  Fido's fallback then tests their existence.
    (write-region "text" nil (concat root "note.txt") nil 'silent)
    (zr-tramp-webdav-clear-cache)
    (let* ((buffer (dired-noselect root))
           (original (symbol-function 'zr-tramp-webdav--http-request))
           (requests 0))
      (unwind-protect
          (with-current-buffer buffer
            (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                       (lambda (&rest args)
                         (cl-incf requests)
                         (apply original args))))
              (let ((non-essential t)
                    (minibuffer-completing-file-name t)
                    (completion-styles '(initials partial-completion flex))
                    (completion-category-defaults (icomplete--fido-ccd))
                    (completion-category-overrides nil)
                    (completion-ignore-case t)
                    (read-file-name-completion-ignore-case t))
                (dolist (remote-file-name-inhibit-cache '(0 t))
                  (dolist (name '("" "t" "te" "tes" "test" "test3"))
                    (let* ((input (concat root name))
                           (candidates (completion-all-completions
                                        input #'read-file-name-internal #'file-exists-p
                                        (length input))))
                      (if (equal name "test3")
                          (should-not candidates)
                        (should (member "test/" candidates))))))
                (should (= requests 0))
                ;; Navigating into an uncached subdirectory still lists it.
                (should (file-name-all-completions "" (concat root "test/")))
                (should (= requests 1)))
              ;; An explicit refresh rereads server metadata.
              (revert-buffer nil t)
              (should (> requests 1))
              (setq requests 0)
              (let ((non-essential t)
                    (remote-file-name-inhibit-cache 0))
                (should (equal (file-name-all-completions "test" root) '("test/"))))
              (should (= requests 0))))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-dired-background-checks-do-not-refresh ()
  "Expired metadata and missing ancestors must not block Dired redisplay."
  (require 'project)
  (zr-tramp-webdav-test--with-server
    (let* ((file (concat root "note.txt"))
           (new-file (concat root "external.txt"))
           (parent (file-name-directory (directory-file-name root)))
           (parent-url (zr-tramp-webdav--url (tramp-dissect-file-name parent)))
           (original (symbol-function 'zr-tramp-webdav--http-request))
           (vc-file-prop-obarray (obarray-make))
           (requests 0)
           buffer)
      (write-region "hello" nil file nil 'silent)
      (zr-tramp-webdav-clear-cache)
      (setq buffer (dired-noselect root))
      (unwind-protect
          (with-current-buffer buffer
            ;; Simulate another client, without invalidating Emacs's cache.
            (should (= (plist-get (zr-tramp-webdav--request new-file "PUT" nil "text")
                                  :status)
                       201))
            (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                       (lambda (&rest args)
                         (cl-incf requests)
                         ;; Nextcloud's DAV endpoint need not expose its parent.
                         (if (equal (nth 2 args) parent-url)
                             (list :status 403 :url parent-url)
                           (apply original args)))))
              (dolist (remote-file-name-inhibit-cache '(0 t))
                (dotimes (_ 3)
                  (should-not (project-mode-line-format))
                  (let ((non-essential t))
                    (should (file-directory-p root))
                    (should (= (file-attribute-size (file-attributes file)) 5))
                    (should (equal (directory-files root) '("." ".." "note.txt")))
                    (should-not (file-attributes parent))
                    (should-not (file-exists-p new-file)))))
              (should (= requests 0))
              ;; A skipped request must not poison a later explicit lookup.
              (should-error (file-attributes parent) :type 'file-error)
              (should (= requests 1))
              (should (file-exists-p new-file))
              (revert-buffer nil t)
              (should (dired-goto-file new-file))
              (should (> requests 1))))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-background-completion-after-dired ()
  (zr-tramp-webdav-test--with-server
    (make-directory (concat root "alpha/nested/") t)
    (write-region "text" nil (concat root "note.txt") nil 'silent)
    (write-region "text" nil (concat root "alpha/nested/leaf.txt") nil 'silent)
    (zr-tramp-webdav-clear-cache)
    (let ((buffer (dired-noselect root)))
      (unwind-protect
          (with-current-buffer buffer
            (let ((non-essential t)
                  (completion-styles '(flex))
                  (completion-category-defaults nil)
                  (completion-category-overrides nil))
              (dolist (case '(("al" . "alpha/") ("nt" . "note.txt")
                              ("alpha/ne" . "nested/")
                              ("alpha/nested/lf" . "leaf.txt")))
                (let ((input (concat default-directory (car case))))
                  (should (equal (car (completion-all-completions
                                       input #'read-file-name-internal nil
                                       (length input)))
                                 (cdr case)))))
              (let ((completion-regexp-list '("txt\\'")))
                (should (equal (file-name-all-completions "" default-directory)
                               '("note.txt"))))))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-background-transport-failure-needs-explicit-retry ()
  (zr-tramp-webdav-test--with-server
    (let* ((directory (concat root "folder/"))
           (transport 'zr-tramp-webdav--http-request)
           (requests 0))
      (make-directory (concat directory "nested/leaf/") t)
      (zr-tramp-webdav-clear-cache)
      (directory-files root)
      (cl-letf (((symbol-function transport)
                 (lambda (&rest _args)
                   (cl-incf requests)
                   (signal 'file-error '("Connection lost")))))
        (let ((non-essential t))
          (should-error (file-name-all-completions "" directory) :type 'file-error)
          (should-not (file-name-all-completions "" directory)))
        (should (= requests 1)))
      ;; An explicit retry restores background access to uncached directories.
      (should (equal (directory-files directory) '("." ".." "nested")))
      (let ((non-essential t))
        (should (equal (file-name-all-completions "l" (concat directory "nested/"))
                       '("leaf/")))))))

(ert-deftest zr-tramp-webdav-background-authentication-never-prompts ()
  (zr-tramp-webdav-test--with-server
    (let* ((protected (format "/webdav:127.0.0.1#%s:/auth/" port))
           (prompts 0)
           (noninteractive nil))
      ;; The public fixture collection has already made this endpoint known.
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _args) (cl-incf prompts) "alice"))
                ((symbol-function 'read-passwd)
                 (lambda (&rest _args) (cl-incf prompts) "app-password")))
        (let ((non-essential t))
          (should-error (file-name-all-completions "" protected) :type 'file-error)
          ;; A 401 suspends background requests until an explicit retry.
          (should-not (file-name-all-completions "" protected)))
        (should (= prompts 0)))
      ;; Foreground access can authenticate again, then completion can resume.
      (let ((zr-tramp-webdav-http-options
             (list :headers (list (cons "Authorization"
                         (concat "Basic "
                                 (base64-encode-string "alice:app-password" t)))))))
        (should (equal (directory-files protected) '("." ".." "secret.txt")))
        (let ((non-essential t)
              (remote-file-name-inhibit-cache t))
          (should (equal (file-name-all-completions "s" protected)
                         '("secret.txt"))))))))

(ert-deftest zr-tramp-webdav-visiting-saving-and-backups ()
  (zr-tramp-webdav-test--with-server
    (let* ((file (concat root "visited.txt"))
           (buffer (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buffer
            (insert "first version\n")
            (save-buffer)
            (should-not (buffer-modified-p))
            (should (equal buffer-file-name file))
            (should (verify-visited-file-modtime buffer))
            (insert "second version\n")
            (save-buffer)
            (should-not (buffer-modified-p))
            (should (equal (zr-tramp-webdav-test--contents file)
                           "first version\nsecond version\n")))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))
    ;; Visiting an already existing file exercises backup creation on save.
    (let* ((file (concat root "backup.txt")) buffer)
      (write-region "old\n" nil file nil 'silent)
      (setq buffer (find-file-noselect file))
      (unwind-protect
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert "new\n")
            (save-buffer)
            (should (equal (zr-tramp-webdav-test--contents file) "old\nnew\n")))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-save-request-count-and-response-validators ()
  "Saves reuse metadata without downloading backups more than once."
  (dolist (validators '(all etag modified none))
    (zr-tramp-webdav-test--with-server
      (let* ((file (concat root "readme.md"))
             (backup-dir (make-temp-file "zr-webdav-backups-" t))
             (backup-directory-alist (list (cons ".*" backup-dir)))
             (make-backup-files t)
             (version-control t)
             (original (symbol-function 'zr-tramp-webdav--http-request))
             (extra (if (eq validators 'none) '("PROPFIND") nil))
             (puts 0)
             requests buffer)
        (unwind-protect
            (progn
              (write-region "old\n" nil file nil 'silent)
              (setq buffer (find-file-noselect file))
              (with-current-buffer buffer
                (setq-local backup-inhibited nil
                            buffer-file-coding-system 'utf-8-dos)
                (zr-tramp-webdav-clear-cache)
                (goto-char (point-max))
                (insert "中文\n")
                (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                           (lambda (&rest args)
                             (push (nth 1 args) requests)
                             (when (equal (nth 1 args) "PUT")
                               (cl-incf puts)
                               (should (zr-tramp-webdav--header
                                        (nth 3 args)
                                        (if (and (= puts 2) (eq validators 'modified))
                                            "If-Unmodified-Since" "If-Match"))))
                             (let ((response (apply original args)))
                               ;; Nextcloud can return only ETag on PUT;
                               ;; other servers may omit both validators.
                               (when (equal (nth 1 args) "PUT")
                                 (plist-put
                                  response :headers
                                  (cl-remove-if
                                   (lambda (header)
                                     (pcase (downcase (car header))
                                       ("etag" (memq validators '(modified none)))
                                       ("last-modified" (memq validators '(etag none)))))
                                   (plist-get response :headers))))
                               response))))
                  (save-buffer)
                  (should (equal (nreverse requests) (append '("PROPFIND" "GET" "PUT") extra)))
                  (should-not (buffer-modified-p))
                  (let ((backups (directory-files backup-dir t directory-files-no-dot-files-regexp)))
                    (should (= (length backups) 1))
                    (should (equal (zr-tramp-webdav-test--contents (car backups)) "old\n")))
                  ;; Cache size must count the uploaded bytes, including
                  ;; multibyte text and the chosen newline encoding.
                  (setq requests nil)
                  (should (= (file-attribute-size (file-attributes file))
                             (length (encode-coding-string (buffer-string) 'utf-8-dos))))
                  (should-not requests)
                  (if (eq validators 'modified)
                      (progn
                        (should-not (plist-get (cdr zr-tramp-webdav--visited) :etag))
                        (should (plist-get (cdr zr-tramp-webdav--visited) :modified)))
                    (should (plist-get (cdr zr-tramp-webdav--visited) :etag)))
                  (insert "again\n")
                  ;; Last-Modified-only responses must guard the next PUT
                  ;; using the new timestamp rather than an earlier ETag.
                  (save-buffer)
                  (should (equal (nreverse requests) (append '("PROPFIND" "PUT") extra)))
                  (should-not (buffer-modified-p)))))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))
          (delete-directory backup-dir t))))))

(ert-deftest zr-tramp-webdav-save-race-still-preserves-buffer ()
  "A change after the save-time PROPFIND is rejected by conditional PUT."
  (zr-tramp-webdav-test--with-server
    (let* ((file (concat root "save-race.txt"))
           (make-backup-files nil)
           (original (symbol-function 'zr-tramp-webdav--http-request))
           requests buffer)
      (write-region "original\n" nil file nil 'silent)
      (setq buffer (find-file-noselect file))
      (unwind-protect
          (with-current-buffer buffer
            (erase-buffer)
            (insert "unsaved edits\n")
            (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                       (lambda (&rest args)
                         (push (nth 1 args) requests)
                         (when (equal (nth 1 args) "PUT")
                           (funcall original file "PUT" (nth 2 args) nil "external version\n"))
                         (apply original args))))
              (should-error (save-buffer) :type 'file-error))
            (should (equal (nreverse requests) '("PROPFIND" "PUT")))
            (should (buffer-modified-p))
            (should (equal (buffer-string) "unsaved edits\n"))
            (should (equal (zr-tramp-webdav-test--contents file) "external version\n")))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-exclusive-create-needs-only-put ()
  "Exclusive writes rely on the server's atomic create-only precondition."
  (zr-tramp-webdav-test--with-server
    (let* ((file (concat root "exclusive.txt"))
           (race (concat root "put-race.mkv"))
           (original (symbol-function 'zr-tramp-webdav--http-request))
           requests)
      (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                 (lambda (&rest args)
                   (push (nth 1 args) requests)
                   (should (equal (zr-tramp-webdav--header (nth 3 args) "If-None-Match") "*"))
                   (apply original args))))
        (write-region "first" nil file nil 'silent nil 'excl)
        (should (equal requests '("PUT")))
        (setq requests nil)
        (should-error (write-region "second" nil file nil 'silent nil 'excl)
                      :type 'file-already-exists)
        (should (equal requests '("PUT")))
        (setq requests nil)
        (should-error (write-region "ours" nil race nil 'silent nil 'excl)
                      :type 'file-already-exists)
        (should (equal requests '("PUT"))))
      (should (equal (zr-tramp-webdav-test--contents file) "first"))
      (should (equal (zr-tramp-webdav-test--contents race) "created by another writer")))))

(ert-deftest zr-tramp-webdav-conflict-preserves-buffer-and-server ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "conflict.txt")) buffer)
      (write-region "original" nil file nil 'silent)
      (setq buffer (find-file-noselect file))
      (unwind-protect
          (with-current-buffer buffer
            (text-mode)
            (should backup-by-copying)
            (erase-buffer)
            (insert "unsaved edits")
            (let ((zr-tramp-webdav--visited nil))
              (write-region "external version" nil file nil 'silent))
            (should-not (verify-visited-file-modtime (current-buffer)))
            (should-error (write-region (point-min) (point-max) file nil t) :type 'file-error)
            (should (buffer-modified-p))
            (should (equal (buffer-string) "unsaved edits"))
            (should (equal (zr-tramp-webdav-test--contents file) "external version")))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-compressed-file-handlers ()
  (unless (executable-find "gzip") (ert-skip "gzip is required"))
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "compressed.txt.gz"))
          (contents "-*- mode: text; -*-\ncompressed text\n")
          buffer)
      (write-region contents nil file nil 'silent)
      (should (equal (zr-tramp-webdav-test--contents file) contents))
      (let ((raw (plist-get (zr-tramp-webdav--get file) :body)))
        (should (equal (substring raw 0 2) (unibyte-string 31 139)))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (should (equal (buffer-string) raw))))
      (setq buffer (find-file-noselect file))
      (unwind-protect
          (with-current-buffer buffer
            (should (eq major-mode 'text-mode))
            (goto-char (point-max))
            (insert "one\n")
            (save-buffer)
            (insert "two\n")
            (save-buffer)
            (should (equal (zr-tramp-webdav-test--contents file)
                           (concat contents "one\ntwo\n"))))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

(ert-deftest zr-tramp-webdav-append-offset-and-exclusive-create ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "append.txt")))
      (write-region "abc" nil file nil 'silent nil 'excl)
      (should-error (write-region "wrong" nil file nil 'silent nil 'excl)
                    :type 'file-already-exists)
      (write-region "de" nil file t 'silent)
      (should (equal (zr-tramp-webdav-test--contents file) "abcde"))
      (write-region "XY" nil file 1 'silent)
      (should (equal (zr-tramp-webdav-test--contents file) "aXYde"))
      (write-region "new" nil (concat root "new.txt") t 'silent)
      (should (equal (zr-tramp-webdav-test--contents (concat root "new.txt")) "new")))))

(ert-deftest zr-tramp-webdav-copy-move-and-local-transfers ()
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "original.txt"))
          (copy (concat root "copy.txt"))
          (moved (concat root "moved.txt"))
          (local (make-temp-file "zr-webdav-test-")))
      (unwind-protect
          (progn
            (write-region "content" nil file nil 'silent)
            (copy-file file copy)
            (should (equal (zr-tramp-webdav-test--contents copy) "content"))
            (should-error (copy-file file copy) :type 'file-already-exists)
            (rename-file copy moved)
            (should-not (file-exists-p copy))
            (should (equal (zr-tramp-webdav-test--contents moved) "content"))
            (copy-file moved local t t)
            (should (equal (zr-tramp-webdav-test--contents local) "content"))
            (write-region "local bytes" nil local nil 'silent)
            (copy-file local moved t)
            (should (equal (zr-tramp-webdav-test--contents moved) "local bytes"))
            (rename-file moved local t)
            (should-not (file-exists-p moved))
            (should (equal (zr-tramp-webdav-test--contents local) "local bytes"))
            (rename-file local moved)
            (should-not (file-exists-p local))
            (should (equal (zr-tramp-webdav-test--contents moved) "local bytes")))
        (when (file-exists-p local) (delete-file local))))))

(ert-deftest zr-tramp-webdav-directory-operations ()
  (zr-tramp-webdav-test--with-server
    (let ((nested (concat root "a/b/")))
      (make-directory nested t)
      (make-directory nested t)
      (should-error (make-directory nested) :type 'file-already-exists)
      (write-region "child" nil (concat nested "child.txt") nil 'silent)
      (should-error (delete-directory nested) :type 'file-error)
      (should-error (delete-file nested) :type 'file-error)
      (copy-directory (concat root "a") (concat root "copied"))
      (should (equal (zr-tramp-webdav-test--contents (concat root "copied/b/child.txt")) "child"))
      (rename-file (concat root "a") (concat root "renamed"))
      (should-not (file-exists-p (concat root "a")))
      (should (file-exists-p (concat root "renamed/b/child.txt")))
      (delete-directory (concat root "renamed") t)
      (should-not (file-exists-p (concat root "renamed")))
      (make-directory (concat root "empty"))
      (delete-directory (concat root "empty"))
      (should-not (file-exists-p (concat root "empty"))))))

(ert-deftest zr-tramp-webdav-dired-reading-and-creation-request-counts ()
  "Dired should neither redirect known directories nor duplicate mkdir checks."
  (require 'dired-aux)
  (zr-tramp-webdav-test--with-server
    (zr-tramp-webdav-clear-cache)
    (let (buffer)
      (unwind-protect
          (zr-tramp-webdav-test--with-requests
            (setq buffer (dired-noselect root))
            (let ((path (tramp-file-local-name root)))
              (should (equal (reverse requests)
                             `(("PROPFIND" ,path "0") ("PROPFIND" ,path "1"))))
              (setq requests nil)
              (with-current-buffer buffer (revert-buffer nil t))
              (should (equal (reverse requests)
                             `(("PROPFIND" ,path "0") ("PROPFIND" ,path "1")))))
            (setq requests nil)
            (let ((directory (concat root "created/")))
              (with-current-buffer buffer
                (dired-create-directory directory)
                (should (dired-goto-file (directory-file-name directory))))
              (should (equal (mapcar #'car (reverse requests)) '("PROPFIND" "MKCOL" "PROPFIND")))
              ;; Attributes must come from DAV, not guessed creation times.
              (should-not (time-equal-p
                           (file-attribute-modification-time (file-attributes directory))
                           '(0 0)))
              (should (= (length requests) 3))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest zr-tramp-webdav-mkdir-uses-server-checks-and-reuses-created-types ()
  "Recursive creation retries only missing parents and honors existing files."
  (zr-tramp-webdav-test--with-server
    (let ((directory (concat root "a/b/c/")))
      (zr-tramp-webdav-test--with-requests
        (make-directory directory t)
        (should (equal (mapcar #'car requests) '("MKCOL" "MKCOL" "MKCOL" "MKCOL" "MKCOL")))
        (setq requests nil)
        (make-directory directory t)
        (should-not requests)
        ;; Explicitly bypassing the cache still checks the actual type.
        (let ((remote-file-name-inhibit-cache t)) (make-directory directory t))
        (should (equal (mapcar #'car (reverse requests)) '("MKCOL" "PROPFIND")))
        (should-error (make-directory directory) :type 'file-already-exists)
        (let ((file (concat root "file.txt")))
          (write-region "keep" nil file nil 'silent)
          (should-error (make-directory file t) :type 'file-already-exists)
          (should (equal (zr-tramp-webdav-test--contents file) "keep")))))))

(ert-deftest zr-tramp-webdav-mkdir-persistent-conflict-does-not-loop ()
  "A server's persistent 409 gets one retry after checking the parent."
  (zr-tramp-webdav-test--with-server
    (let ((original (symbol-function 'zr-tramp-webdav--http-request))
          (directory (concat root "blocked/"))
          (requests 0))
      (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                 (lambda (file method url headers data)
                   (if (and (equal file directory) (equal method "MKCOL"))
                       (progn (cl-incf requests) '(:status 409))
                     (funcall original file method url headers data)))))
        (should-error (make-directory directory t) :type 'file-error)
        (should (= requests 2))))))

(ert-deftest zr-tramp-webdav-collection-url-hints-do-not-hide-type-changes ()
  "A stale directory URL must not conceal a replacement regular file."
  (zr-tramp-webdav-test--with-server
    (let* ((directory (concat root "changed/"))
           (file (directory-file-name directory))
           (original (symbol-function 'zr-tramp-webdav--http-request))
           (url (zr-tramp-webdav--url (tramp-dissect-file-name file))))
      (make-directory directory)
      (should (file-directory-p directory))
      ;; Simulate another client, leaving this Emacs's metadata untouched.
      (funcall original file "DELETE" url nil nil)
      (funcall original file "PUT" url nil "replacement")
      (zr-tramp-webdav-test--with-requests
        (let* ((remote-file-name-inhibit-cache t)
               (attributes (file-attributes file)))
          (should-not (file-attribute-type attributes))
          (should (= (file-attribute-size attributes) (length "replacement"))))
        (should (equal (mapcar #'cadr (reverse requests))
                       (list (tramp-file-local-name directory) (tramp-file-local-name file))))
        (should-error (make-directory directory t) :type 'file-already-exists))
      ;; A fresh parent listing must also override an older MKCOL hint.
      (funcall original file "DELETE" url nil nil)
      (make-directory directory)
      (funcall original file "DELETE" url nil nil)
      (funcall original file "PUT" url nil "replacement")
      (let ((remote-file-name-inhibit-cache t)) (directory-files root))
      (should-error (make-directory directory t) :type 'file-already-exists))))

(ert-deftest zr-tramp-webdav-copy-move-counts-and-exclusive-race ()
  "New targets use atomic COPY/MOVE guards; overwrites check metadata once."
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "source.txt"))
          (copy (concat root "copy.txt"))
          (moved (concat root "moved.txt"))
          (race (concat root "race.txt")))
      (write-region "source" nil file nil 'silent)
      (zr-tramp-webdav-test--with-requests
        (copy-file file copy)
        (should (equal (mapcar #'car requests) '("COPY")))
        (should (file-attributes file))
        (should (= (length requests) 1))
        (setq requests nil)
        (copy-file file copy t)
        (should (equal (mapcar #'car (reverse requests)) '("PROPFIND" "COPY")))
        (setq requests nil)
        (rename-file file moved)
        (should (equal (mapcar #'car requests) '("MOVE")))
        ;; A destination created just before COPY must survive.
        (let ((transport (symbol-function 'zr-tramp-webdav--http-request)))
          (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                     (lambda (name method url headers data)
                       (when (equal method "COPY")
                         (funcall original race "PUT"
                                  (zr-tramp-webdav--url (tramp-dissect-file-name race))
                                  nil "other writer"))
                       (funcall transport name method url headers data))))
            (should-error (copy-file moved race) :type 'file-already-exists)))
        (should (equal (zr-tramp-webdav-test--contents race) "other writer"))
        (let ((directory (concat root "target/")))
          (make-directory directory)
          (should-error (copy-file moved (directory-file-name directory) t) :type 'file-error))))))

(ert-deftest zr-tramp-webdav-copy-failure-invalidates-source-metadata ()
  "Only successful COPY may retain the source's cached attributes."
  (zr-tramp-webdav-test--with-server
    (let ((file (concat root "source.txt"))
          (copy (concat root "copy.txt"))
          (original (symbol-function 'zr-tramp-webdav--http-request)))
      (write-region "source" nil file nil 'silent)
      (cl-letf (((symbol-function 'zr-tramp-webdav--http-request)
                 (lambda (name method url headers data)
                   (if (equal method "COPY")
                       '(:status 207 :body "<multistatus xmlns='DAV:'><response><href>/failed</href><status>HTTP/1.1 423 Locked</status></response></multistatus>")
                     (funcall original name method url headers data)))))
        (should-error (copy-file file copy) :type 'file-error))
      (with-parsed-tramp-file-name file nil
        (let ((remote-file-name-inhibit-cache nil))
          (should (eq (tramp-get-file-property v localname "zr-webdav-stat" tramp-cache-undefined)
                      tramp-cache-undefined)))))))

(ert-deftest zr-tramp-webdav-upload-uses-one-conditional-put ()
  "Uploads to new names need no PROPFIND and cannot overwrite a racing writer."
  (zr-tramp-webdav-test--with-server
    (let ((local (make-temp-file "zr-webdav-upload-"))
          (file (concat root "uploaded.txt"))
          (race (concat root "put-race.mkv")))
      (unwind-protect
          (progn
            (write-region "upload" nil local nil 'silent)
            (zr-tramp-webdav-test--with-requests
              (copy-file local file)
              (should (equal (mapcar #'car requests) '("PUT")))
              (setq requests nil)
              (should-error (copy-file local race) :type 'file-already-exists)
              (should (equal (mapcar #'car requests) '("PUT"))))
            (should (equal (zr-tramp-webdav-test--contents file) "upload"))
            (should (equal (zr-tramp-webdav-test--contents race) "created by another writer")))
        (delete-file local)))))

(ert-deftest zr-tramp-webdav-delete-directory-counts-and-fresh-emptiness ()
  "Empty-directory deletion checks one fresh listing; recursive deletion checks type."
  (zr-tramp-webdav-test--with-server
    (let* ((directory (concat root "empty/"))
           (child (concat directory "child.txt"))
           (original (symbol-function 'zr-tramp-webdav--http-request)))
      (make-directory directory)
      (directory-files directory)
      ;; Another client fills a directory while our listing still says empty.
      (funcall original child "PUT" (zr-tramp-webdav--url (tramp-dissect-file-name child)) nil "keep")
      (zr-tramp-webdav-test--with-requests
        (should-error (delete-directory directory) :type 'file-error)
        (should (equal (mapcar #'car requests) '("PROPFIND")))
        (should (equal (caddar requests) "1"))
        (setq requests nil)
        (delete-directory directory t)
        (should (equal (mapcar #'car (reverse requests)) '("PROPFIND" "DELETE"))))
      (make-directory directory)
      (zr-tramp-webdav-test--with-requests
        (delete-directory directory)
        (should (equal (mapcar #'car (reverse requests)) '("PROPFIND" "DELETE")))))))

(ert-deftest zr-tramp-webdav-visiting-missing-file-skips-get ()
  "A known missing file needs no failed GET and keeps its create-only guard."
  (zr-tramp-webdav-test--with-server
    (directory-files root)
    (let ((file (concat root "new.txt")) buffer)
      (unwind-protect
          (zr-tramp-webdav-test--with-requests
            (setq buffer (find-file-noselect file))
            (should (equal (mapcar #'car requests) '("PROPFIND")))
            (with-current-buffer buffer
              (should (plist-get (cdr zr-tramp-webdav--visited) :missing))
              (insert "ours")
              (funcall original file "PUT" (zr-tramp-webdav--url (tramp-dissect-file-name file))
                       nil "other writer")
              (should-error (write-region (point-min) (point-max) file nil t) :type 'file-error)
              (should (buffer-modified-p)))
            (should (equal (zr-tramp-webdav-test--contents file) "other writer")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest zr-tramp-webdav-auth-source-and-custom-headers ()
  (zr-tramp-webdav-test--with-server
    (let ((file (format "/webdav:alice@127.0.0.1#%s:/auth/secret.txt" port))
          (auth (make-temp-file "zr-webdav-test-auth-")))
      (unwind-protect
          (progn
            (write-region (format "machine 127.0.0.1 port %s login alice password app-password\n" port)
                          nil auth nil 'silent)
            (let ((auth-sources (list auth)))
              (should (equal (zr-tramp-webdav-test--contents file) "authenticated")))
            (zr-tramp-webdav-clear-cache)
            (let ((zr-tramp-webdav-http-options
                   (lambda (name)
                     (should (equal name file))
                     (list :headers (list (cons "authorization"
                                 (concat "Basic " (base64-encode-string "alice:app-password" t))))))))
              (should (equal (zr-tramp-webdav-test--contents file) "authenticated")))
            (zr-tramp-webdav-clear-cache)
            (should-error (zr-tramp-webdav-test--contents file) :type 'file-error))
        (delete-file auth)))))

(ert-deftest zr-tramp-webdav-redirects-and-http-errors ()
  (zr-tramp-webdav-test--with-server
    (let ((base (format "/webdav:127.0.0.1#%s:" port)))
      (should-not (file-exists-p (concat root "missing")))
      (should-not (file-exists-p (concat base "/__test__/missing-multistatus")))
      (should-error (zr-tramp-webdav-test--contents (concat root "missing")) :type 'file-missing)
      (should-error (file-attributes (concat base "/__test__/forbidden")) :type 'file-error)
      (should-error (file-attributes (concat base "/__test__/broken-xml")) :type 'file-error)
      (should-error (file-attributes (concat base "/__test__/cross-origin")) :type 'file-error)
      (should-error (file-attributes (concat base "/__test__/loop")) :type 'file-error)
      (write-region "redirected body" nil (concat root "redirect-source") nil 'silent)
      (should (equal (zr-tramp-webdav-test--contents (concat root "redirect-target")) "redirected body"))
      (write-region "retained" nil (concat root "partial-delete") nil 'silent)
      (should-error (delete-file (concat root "partial-delete")) :type 'file-error)
      (should (file-exists-p (concat root "partial-delete"))))))

(ert-deftest zr-tramp-webdav-transport-timeouts-and-truncated-data ()
  (zr-tramp-webdav-test--with-server
    (let ((base (format "/webdav:127.0.0.1#%s:" port))
          (zr-tramp-webdav-http-options '(:timeout 0.2)))
      (should-error (zr-tramp-webdav--get (concat base "/__test__/slow")) :type 'file-error)
      (should-error (zr-tramp-webdav--get (concat base "/__test__/truncated")) :type 'file-error))))

(ert-deftest zr-tramp-webdav-unsupported-operations-and-invalid-headers ()
  (let ((default-directory "/webdav:example.invalid:/dav/"))
    (should-error (process-file "echo" nil nil nil "test") :type 'file-error)
    (should-error (make-symbolic-link "a" (concat default-directory "b")) :type 'file-error))
  (should-error (zr-tramp-webdav--check-headers '(("Authorization" . "token\r\nX-Injected: yes")))
                :type 'file-error))

(ert-deftest zr-tramp-webdav-precious-save-and-conflict ()
  (zr-tramp-webdav-test--with-server
    (dolist (name '("precious.txt" "precious-race.txt"))
      (let* ((file (concat root name)) buffer)
        (write-region "original\n" nil file nil 'silent)
        (setq buffer (find-file-noselect file))
        (unwind-protect
            (with-current-buffer buffer
              (should (equal (car zr-tramp-webdav--visited) file))
              (setq-local file-precious-flag t)
              (goto-char (point-max))
              (insert "edited\n")
              (if (equal name "precious-race.txt")
                  (progn
                    (should-error (save-buffer) :type 'file-error)
                    (should (buffer-modified-p))
                    (should (equal (buffer-string) "original\nedited\n"))
                    (should (equal (zr-tramp-webdav-test--contents file) "external winner\n")))
                (save-buffer)
                (should-not (buffer-modified-p))
                (should (verify-visited-file-modtime buffer))
                (should (equal (zr-tramp-webdav-test--contents file) "original\nedited\n"))))
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(defun zr-tramp-webdav-test--wait-until (predicate)
  "Wait for PREDICATE, bounding asynchronous fixture failures."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should (funcall predicate))))

(defun zr-tramp-webdav-test--copy-async (file newname)
  "Copy FILE to NEWNAME, waiting and signaling any transfer error."
  (let* (done success failure
              (cancel (zr-tramp-webdav-copy-file-async
                       file newname (lambda (value error)
                                      (setq done t success value failure error)))))
    (unwind-protect
        (progn
          (zr-tramp-webdav-test--wait-until (lambda () done))
          (when failure (signal (car failure) (cdr failure)))
          success)
      (funcall cancel))))

(ert-deftest zr-tramp-webdav-async-upload-snapshots-bytes-and-invalidates-cache ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let* ((file (expand-file-name "source.bin"))
             (target (concat root "new/中文 %/copy.bin"))
             (bytes (unibyte-string 0 255 128 13 10 1 254))
             (calls 0) success failure cancel)
        (zr-tramp-webdav--write-bytes bytes file)
        (should-not (file-exists-p target))
        (cl-letf (((symbol-function 'zr-tramp-webdav--request)
                   (lambda (&rest _) (ert-fail "Async copying must not use synchronous file requests")))
                  ((symbol-function 'accept-process-output)
                   (lambda (&rest _) (ert-fail "Async startup must not wait"))))
          (setq cancel (zr-tramp-webdav-copy-file-async
                        file target (lambda (value error)
                                      (cl-incf calls) (setq success value failure error)))))
        (unwind-protect
            (progn
              (should (zerop calls))
              (zr-tramp-webdav--write-bytes "Changed" file)
              (zr-tramp-webdav-test--wait-until (lambda () (> calls 0)))
              (should success)
              (should-not failure)
              (should (equal (zr-tramp-webdav--read-bytes target) bytes))
              (funcall cancel)
              (should (= calls 1)))
          (funcall cancel))))))

(ert-deftest zr-tramp-webdav-async-download-copy-and-cross-server-transfer ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let* ((local (expand-file-name "source.bin"))
             (download (expand-file-name "new/download.bin"))
             (source (concat root "source.bin"))
             (copy (concat root "new/copy.bin"))
             (cross (concat (replace-regexp-in-string "127.0.0.1" "localhost" root t t)
                            "new/cross.bin"))
             (bytes (unibyte-string 255 0 13 10 128)))
        (zr-tramp-webdav--write-bytes bytes local)
        (should (zr-tramp-webdav-test--copy-async local source))
        (should (zr-tramp-webdav-test--copy-async source download))
        (should (equal (zr-tramp-webdav--read-bytes download) bytes))
        (should (zr-tramp-webdav-test--copy-async source copy))
        (should (equal (zr-tramp-webdav--read-bytes copy) bytes))
        (should (zr-tramp-webdav-test--copy-async source cross))
        (should (equal (zr-tramp-webdav--read-bytes cross) bytes))))))

(ert-deftest zr-tramp-webdav-async-copy-refuses-directory-replacements ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let ((local (expand-file-name "source.txt"))
            (directory (concat root "collection/"))
            (file (concat root "not-directory")))
        (zr-tramp-webdav--write-bytes "Saved" local)
        (make-directory directory)
        (write-region "Retained" nil file nil 'silent)
        (should-error (zr-tramp-webdav-test--copy-async local (directory-file-name directory))
                      :type 'file-error)
        (should-error (zr-tramp-webdav-test--copy-async local (concat file "/new/copy.txt"))
                      :type 'file-already-exists)
        (should (file-directory-p directory))
        (should (equal (zr-tramp-webdav-test--contents file) "Retained"))))))

(ert-deftest zr-tramp-webdav-async-copy-captures-auth-and-options-without-prompting ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let ((file (expand-file-name "source.txt"))
            (auth (expand-file-name "authinfo"))
            (target (format "/webdav:alice@127.0.0.1#%s:/auth/async-%d/file.txt"
                            port zr-tramp-webdav-test--serial))
            done failure cancel)
        (zr-tramp-webdav--write-bytes "Authenticated" file)
        (write-region (format "machine 127.0.0.1 port %s login alice password app-password\n" port)
                      nil auth nil 'silent)
        (unwind-protect
            (progn
              (cl-letf (((symbol-function 'read-passwd)
                         (lambda (&rest _) (ert-fail "A background transfer must not prompt"))))
                (let ((auth-sources (list auth))
                      (zr-tramp-webdav-http-options '(:timeout 3)))
                  (setq cancel (zr-tramp-webdav-copy-file-async
                                file target (lambda (_success error) (setq done t failure error)))))
                (unwind-protect
                    (let ((zr-http-default-options '(:curl-program "/no-such-curl"))
                          (zr-tramp-webdav-http-options '(:timeout 0)))
                      (zr-tramp-webdav-test--wait-until (lambda () done))
                      (should-not failure))
                  (funcall cancel)))
              (let ((auth-sources (list auth)))
                (should (equal (zr-tramp-webdav-test--contents target) "Authenticated"))))
          (let ((auth-sources (list auth)))
            (ignore-errors (delete-directory (file-name-directory target) t))))))))

(ert-deftest zr-tramp-webdav-async-copy-handles-redirects-and-preserves-failed-downloads ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let ((file (expand-file-name "source.txt"))
            (download (expand-file-name "download.txt")))
        (zr-tramp-webdav--write-bytes "Saved" file)
        (should (zr-tramp-webdav-test--copy-async file (concat root "redirect-source")))
        (should (equal (zr-tramp-webdav-test--contents (concat root "redirect-target")) "Saved"))
        (dolist (name '("put-cross-origin.mkv" "put-loop.mkv" "put-see-other.mkv"))
          (should-error (zr-tramp-webdav-test--copy-async file (concat root name)) :type 'file-error))
        (let ((remote (concat root "get-cross-origin.mkv")))
          (write-region "Remote" nil remote nil 'silent)
          (zr-tramp-webdav--write-bytes "Retained" download)
          (should-error (zr-tramp-webdav-test--copy-async remote download) :type 'file-error)
          (should (equal (zr-tramp-webdav--read-bytes download) "Retained")))))))

(ert-deftest zr-tramp-webdav-url-defaults-follow-redirects ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let* ((source (concat root "redirect-source"))
             (target (concat root "redirect-target"))
             (download (expand-file-name "download.txt"))
             (defaults zr-http-default-options)
             (zr-http-default-options
              (lambda (url)
                (append defaults
                        (when (string-suffix-p "/redirect-source" url)
                          '(:headers (("Authorization" . "Bearer fixture"))))))))
        (write-region "redirected" nil target nil 'silent)
        (should (equal (zr-tramp-webdav-test--contents source) "redirected"))
        (let ((request (zr-tramp-webdav-http-request source t)))
          (should (equal request (zr-tramp-webdav-http-request target)))
          (should-not (cdr request)))
        (should (zr-tramp-webdav-test--copy-async source download))
        (should (equal (zr-tramp-webdav-test--contents download) "redirected"))
        (let* ((response (zr-http-request-sync (format "http://127.0.0.1:%s/__test__/requests" port)))
               (requests (json-parse-string (plist-get response :body)
                                            :object-type 'alist :array-type 'list))
               (source-path (file-local-name source))
               (target-path (file-local-name target))
               (gets (cl-loop for request in requests
                              for path = (alist-get 'path request)
                              when (and (equal (alist-get 'method request) "GET")
                                        (member path (list source-path target-path)))
                              collect (cons path (alist-get 'authorization request)))))
          (should (equal gets (list (cons source-path t) (cons target-path :false)
                                    (cons source-path t) (cons target-path :false)))))))))

(ert-deftest zr-tramp-webdav-async-copy-cancel-timeout-and-startup-errors-finish-once ()
  (zr-tramp-webdav-test--with-server
    (zr-test-with-temp-directory
      (let ((file (expand-file-name "source.txt"))
            (target (format "/webdav:127.0.0.1#%s:/__test__/slow" port)))
        (zr-tramp-webdav--write-bytes "Saved" file)
        (dolist (action '(cancel timeout startup))
          (let* ((calls 0) failure
                 (zr-tramp-webdav-http-options
                  (if (eq action 'startup) '(:curl-program "/no-such-curl") '(:timeout 0.03)))
                 (cancel (zr-tramp-webdav-copy-file-async
                          file target (lambda (_success error) (cl-incf calls) (setq failure error)))))
            (unwind-protect
                (progn
                  (when (eq action 'cancel) (funcall cancel))
                  (zr-tramp-webdav-test--wait-until (lambda () (> calls 0)))
                  (should failure)
                  (funcall cancel)
                  (should (= calls 1)))
              (funcall cancel))))))))

(provide 'zr-tramp-webdav-test)
;;; zr-tramp-webdav-test.el ends here
