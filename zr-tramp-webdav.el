;;; zr-tramp-webdav.el --- Portable WebDAV for TRAMP -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; Keywords: comm, files

;;; Commentary:

;; WebDAV file access without GVFS, FUSE, or a remote shell:
;;
;;   (require 'zr-tramp-webdav)
;;   (setq zr-tramp-webdav-http-options '(:curl-arguments ("--ipv4")))
;;   (find-file "/webdavs:alice@example.org:/dav/notes.txt")
;;   (dired "/webdav:alice@localhost#8080:/dav/")
;;
;; `webdav' uses HTTP; `webdavs' uses HTTPS with certificate verification.
;; Paths are ordinary file names, not URL-encoded strings.  An explicit
;; port uses TRAMP's #PORT syntax.  The server's WebDAV endpoint, including
;; any Nextcloud remote.php/dav/files/USER prefix, belongs in the path.
;; These methods leave the GVFS `dav' and `davs' methods available.
;;
;; HTTP Basic credentials are read from `auth-source', for example:
;;   machine example.org port 443 login alice password APP_PASSWORD
;; A port named webdav/webdavs is also accepted.  If no entry is found,
;; an interactive request prompts after a Basic authentication challenge.
;; `zr-tramp-webdav-http-options' also accepts a function of the remote
;; file name, useful for bearer tokens and per-server configuration.
;; `zr-tramp-webdav-http-request' gives other HTTP clients, such as
;; FFmpeg or curl, the URL and headers of a file.
;;
;; Supports visiting/saving files, completion, Dired, directory creation,
;; deletion, copying and renaming, including transfers to/from local files.
;; Directory listings use PROPFIND; same-server copies/moves use COPY/MOVE.
;; Background metadata checks and completion reuse cached values, including
;; expired ones.  Completion can list an uncached directory on an endpoint
;; that has answered a request, without prompting for credentials.
;; File contents are staged locally to preserve Emacs coding conventions.
;; ETags (or Last-Modified) guard saves and read/modify/write appends when
;; the server supplies them.  Exclusive creation uses If-None-Match.
;; Backups use copying so the original resource keeps its write validator.
;; Normal saves need a version check and PUT, plus GET for the first backup.
;; GET/PUT responses populate the attribute cache; a PUT without validators
;; needs an additional PROPFIND before recording the saved version.
;;
;; WebDAV does not expose a POSIX shell, symlinks, Unix modes or ownership.
;; Modes/IDs are synthetic; permission checks are estimates, with the
;; server enforcing access on each request.  Setting modes/times is a
;; no-op.  DAV LOCK, trash, file notifications, TRAMP multi-hop, and
;; cross-server directory renames are not implemented.  File operations are
;; synchronous; `zr-tramp-webdav-copy-file-async' provides cancellable copies
;; for clients that manage their own queues.  File contents pass through
;; memory.  Requests use `zr-http' and support Basic/custom-header authentication.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'subr-x)
(require 'tramp)
(require 'url-expand)
(require 'url-util)
(require 'zr-http)
(require 'xml)

(defgroup zr-tramp-webdav nil
  "Portable WebDAV file access through TRAMP."
  :group 'tramp)

(defcustom zr-tramp-webdav-http-options nil
  "HTTP options overriding `zr-http-default-options'.
An option plist, or a function of the remote file name returning one.
Use :headers for additional fields, including per-server bearer tokens."
  :type '(choice sexp function))

(defvar zr-tramp-webdav--passwords (make-hash-table :test #'equal)
  "Credentials entered interactively, keyed by remote identity.")

(defvar zr-tramp-webdav--connected (make-hash-table :test #'equal)
  "Remote identities that can serve background file-name completion.
An endpoint is connected after it answers a request, until a transport
error, an authentication failure, or `zr-tramp-webdav-clear-cache'.")

(defvar zr-tramp-webdav--completing nil
  "Non-nil while handling WebDAV file-name completion.
Only uncached completion listings may make synchronous `non-essential'
requests to known endpoints.  Candidate predicates, mode-line checks and
project discovery must use cached metadata.")

(defvar-local zr-tramp-webdav--visited nil
  "File name and HTTP validators recorded when visiting or saving a file.")

(defvar-local zr-tramp-webdav--pending-move nil
  "Original and staged metadata during a `file-precious-flag' save.")

;; `find-file' chooses a major mode after insert-file-contents has run.
;; Changing modes must not discard the version that was actually read.
(put 'zr-tramp-webdav--visited 'permanent-local t)
(put 'zr-tramp-webdav--pending-move 'permanent-local t)

(defconst zr-tramp-webdav--propfind-body
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n<D:propfind xmlns:D=\"DAV:\"><D:prop><D:resourcetype/><D:getcontentlength/><D:getlastmodified/><D:creationdate/><D:getetag/></D:prop></D:propfind>"
  "Properties needed for file attributes and conditional writes.")

(defun zr-tramp-webdav-file-name-p (file)
  "Whether FILE, a TRAMP vector or file name, uses this backend."
  (when-let* ((vec (tramp-ensure-dissected-file-name file)))
    (member (tramp-file-name-method vec) '("webdav" "webdavs"))))

(defun zr-tramp-webdav--expand-file-name (name &optional directory)
  "Expand NAME relative to DIRECTORY without using a remote shell."
  (let ((file (if (file-name-absolute-p name)
                  name
                (concat (file-name-as-directory
                         (or directory default-directory)) name))))
    (when (and (tramp-tramp-file-p file)
               (tramp-file-name-hop (tramp-dissect-file-name file)))
      (signal 'file-error (list "WebDAV does not support TRAMP multi-hop" file)))
    (tramp-handle-expand-file-name name directory)))

(defun zr-tramp-webdav--url (vec)
  "Return the HTTP URL for TRAMP vector VEC, without credentials."
  (let* ((secure (equal (tramp-file-name-method vec) "webdavs"))
         (host (tramp-file-name-host vec))
         (port (or (tramp-file-name-port vec) (if secure "443" "80")))
         (path (tramp-file-name-unquote-localname vec)))
    (when (tramp-file-name-hop vec)
      (signal 'file-error '("WebDAV does not support TRAMP multi-hop")))
    (concat (if secure "https://" "http://")
            (if (string-search ":" host) (concat "[" host "]") host)
            ":" port
            (mapconcat #'url-hexify-string (split-string path "/") "/"))))

(defun zr-tramp-webdav--origin (url)
  "Return the scheme, host and effective port of URL."
  (let ((parsed (url-generic-parse-url url)))
    (list (downcase (or (url-type parsed) ""))
          (downcase (or (url-host parsed) "")) (url-port parsed))))

(defun zr-tramp-webdav--header (headers name)
  "Return the value of NAME in HEADERS, ignoring case."
  (cdr (assoc-string name headers t)))

(defun zr-tramp-webdav--check-headers (headers)
  "Validate request HEADERS and return them."
  (dolist (header headers)
    (unless (and (consp header) (stringp (car header)) (stringp (cdr header))
                 (string-match-p "\\`[!#$%&'*+.^_`|~A-Za-z0-9-]+\\'" (car header))
                 (not (string-match-p "[\r\n\0]" (cdr header))))
      (signal 'file-error '("Invalid WebDAV HTTP header"))))
  headers)

(defun zr-tramp-webdav--merge-headers (&rest lists)
  "Merge header LISTS, keeping the first value for each name."
  (let (result)
    (dolist (header (zr-tramp-webdav--check-headers (apply #'append lists)))
      (unless (assoc-string (car header) result t)
        ;; url-http recognizes this spelling when suppressing its own auth.
        (push (if (string-equal (downcase (car header)) "authorization")
                  (cons "Authorization" (cdr header)) header) result)))
    (nreverse result)))

(defun zr-tramp-webdav--authorization (vec &optional prompt)
  "Return Basic authorization for VEC, optionally allowing PROMPT."
  (let* ((key (tramp-make-tramp-file-name vec 'noloc))
         (host (tramp-file-name-host vec))
         (port (number-to-string (nth 2 (zr-tramp-webdav--origin
                                        (zr-tramp-webdav--url vec)))))
         (user (tramp-file-name-user-domain vec))
         (entry (car (auth-source-search
                      :host host :port (list port (tramp-file-name-method vec))
                      :user (if (string-empty-p (or user "")) t user)
                      :require '(:user :secret) :max 1)))
         (secret (plist-get entry :secret))
         (credentials (or (gethash key zr-tramp-webdav--passwords)
                          (when entry
                            (cons (plist-get entry :user)
                                  (if (functionp secret) (funcall secret) secret))))))
    (when (and (not credentials) prompt (not noninteractive) (not non-essential))
      (setq credentials
            (cons (if (string-empty-p (or user ""))
                      (read-string (format "WebDAV user for %s: " host))
                    user)
                  (read-passwd (format "WebDAV password for %s: " host))))
      (puthash key credentials zr-tramp-webdav--passwords))
    (when credentials
      (concat "Basic "
              (base64-encode-string
               (encode-coding-string
                (concat (car credentials) ":" (cdr credentials)) 'utf-8) t)))))

(defun zr-tramp-webdav--read-bytes (file)
  "Read FILE as an unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun zr-tramp-webdav--write-bytes (data file)
  "Write byte string DATA to local FILE without conversion."
  (let ((coding-system-for-write 'no-conversion)
        (file-name-handler-alist nil)
        (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil)
        (create-lockfiles nil))
    (write-region data nil file nil 'silent)))

(defun zr-tramp-webdav--request (file method &optional headers data)
  "Send a WebDAV METHOD request for FILE with HEADERS and DATA.
Return a plist containing :status, :headers, :body and the final :url.
HTTP error codes are left to the caller; transport errors are signaled.
Background requests are limited to file-name completion on endpoints
that have already answered."
  (let* ((vec (tramp-dissect-file-name (expand-file-name file)))
         (key (tramp-make-tramp-file-name vec 'noloc)))
    (when (and non-essential
               (not (and zr-tramp-webdav--completing
                         (gethash key zr-tramp-webdav--connected))))
      (throw 'zr-tramp-webdav--non-essential nil))
    (condition-case err
        (let ((response (zr-tramp-webdav--retrieve file method headers data)))
          (if (= (plist-get response :status) 401)
              (remhash key zr-tramp-webdav--connected)
            (puthash key t zr-tramp-webdav--connected))
          response)
      ;; Quits and input interrupting completion leave the endpoint usable.
      (error (remhash key zr-tramp-webdav--connected)
             (signal (car err) (cdr err))))))

(defun zr-tramp-webdav--http-options (file)
  "Return HTTP option overrides for FILE."
  (if (functionp zr-tramp-webdav-http-options)
      (funcall zr-tramp-webdav-http-options file)
    zr-tramp-webdav-http-options))

(defun zr-tramp-webdav--request-headers (vec headers options &optional authorization-function)
  "Merge HEADERS with configured OPTIONS and known credentials for VEC.
AUTHORIZATION-FUNCTION, if supplied, looks up credentials for a TRAMP vector."
  (let* ((headers (zr-tramp-webdav--merge-headers
                   headers (zr-http--check-headers (plist-get options :headers))
                   '(("Accept-Encoding" . "identity"))))
         (authorization (unless (assoc-string "Authorization" headers t)
                          (funcall (or authorization-function #'zr-tramp-webdav--authorization) vec))))
    (if authorization (cons (cons "Authorization" authorization) headers) headers)))

(defun zr-tramp-webdav--http-request (file method url headers data)
  "Send METHOD for FILE to URL with HEADERS and byte DATA.
Retry with Basic credentials if the server requests them."
  (let* ((vec (tramp-dissect-file-name (expand-file-name file)))
         (options (zr-http-request-options url (zr-tramp-webdav--http-options file)
                                           (list :method method :body data :callback nil)))
         (headers (zr-tramp-webdav--request-headers vec headers options)))
    (condition-case err
        (cl-labels ((send (request-headers)
                      (zr-http--wait
                       (zr-http--request url (plist-put options :headers request-headers)))))
          (let ((response (send headers)))
            (if-let* (((= (plist-get response :status) 401))
                      ((not (zr-tramp-webdav--header headers "Authorization")))
                      ((let ((case-fold-search t))
                         (string-match-p
                          "\\bbasic\\b" (or (zr-tramp-webdav--header
                                            (plist-get response :headers) "www-authenticate") ""))))
                      (authorization (zr-tramp-webdav--authorization vec t)))
                (send (cons (cons "Authorization" authorization) headers))
              response)))
      (zr-http-error (signal 'file-error (cdr err))))))

(defun zr-tramp-webdav--same-origin-url-p (url origin)
  "Whether URL addresses ORIGIN without embedded credentials."
  (when url
    (let ((parsed (url-generic-parse-url url)))
      (and (equal origin (zr-tramp-webdav--origin url))
           (not (url-user parsed)) (not (url-password parsed))))))

(defun zr-tramp-webdav--redirect-url (response origin redirects file)
  "Validate RESPONSE's redirect against ORIGIN and REDIRECTS for FILE."
  (let* ((location (zr-tramp-webdav--header (plist-get response :headers) "location"))
         (next (and location (url-expand-file-name location (plist-get response :url)))))
    (unless (and (< redirects 5) (zr-tramp-webdav--same-origin-url-p next origin))
      (signal 'file-error (list "Unsafe or excessive WebDAV redirect" file)))
    next))

(defun zr-tramp-webdav--retrieve (file method headers data)
  "Send METHOD for FILE with HEADERS and DATA, handling auth and redirects."
  (let* ((vec (tramp-dissect-file-name (expand-file-name file)))
         (url (zr-tramp-webdav--url vec))
         (origin (zr-tramp-webdav--origin url))
         (redirects 0)
         response)
    (while (progn
             (setq response (zr-tramp-webdav--http-request file method url headers data))
             (memq (plist-get response :status) '(301 302 307 308)))
      (setq url (zr-tramp-webdav--redirect-url
                 (plist-put response :url url) origin redirects file)
            redirects (1+ redirects)))
    (when (= (plist-get response :status) 401)
      (remhash (tramp-make-tramp-file-name vec 'noloc) zr-tramp-webdav--passwords))
    (plist-put response :url url)))

(defun zr-tramp-webdav--request-async
    (file method callback &optional headers data authorization-function)
  "Send METHOD for FILE, calling CALLBACK with (RESPONSE ERROR).
ERROR is an Emacs condition, or nil.  Return a cancellation function.
Reuse known credentials without prompting from a process callback."
  (let* ((vec (tramp-dissect-file-name file))
         (key (tramp-make-tramp-file-name vec 'noloc))
         (url (zr-tramp-webdav--url vec))
         (origin (zr-tramp-webdav--origin url))
         (http-defaults zr-http-default-options)
         (http-options (zr-tramp-webdav--http-options file))
         (redirects 0)
         request done)
    (cl-labels
        ((finish (response error)
           (unless done
             (setq done t)
             (if (or error (= (plist-get response :status) 401))
                 (remhash key zr-tramp-webdav--connected)
               (puthash key t zr-tramp-webdav--connected))
             (when (and response (= (plist-get response :status) 401))
               (remhash key zr-tramp-webdav--passwords))
             (funcall callback response error)))
         (receive (response error)
           (unless done
             (if error
                 (finish nil (list 'file-error error file))
               (condition-case err
                   (if (memq (plist-get response :status) '(301 302 307 308))
                       (progn
                         (setq url (zr-tramp-webdav--redirect-url response origin redirects file)
                               redirects (1+ redirects))
                         (send))
                     (finish response nil))
                 (error (finish nil err))))))
         (send ()
           (let* ((options (let ((zr-http-default-options http-defaults))
                             (zr-http-request-options
                              url http-options (list :method method :body data :callback #'receive))))
                  (headers (zr-tramp-webdav--request-headers vec headers options authorization-function)))
             (setq request (zr-http--request url (plist-put options :headers headers))))))
      (send)
      (lambda ()
        (unless done
          (finish nil '(quit "WebDAV request cancelled"))
          (zr-http-cancel request))))))

(defun zr-tramp-webdav-http-request (file &optional resolve redirect)
  "Return (URL . HEADERS) for another HTTP client to access WebDAV FILE.
A GET of URL reads FILE and a PUT replaces it.  HEADERS holds configured
HTTP headers for URL and known Basic credentials.
With RESOLVE, send a HEAD request first, following same-origin redirects
and allowing authentication.  Otherwise nothing prompts.  With REDIRECT,
use this same-origin URL for the headers and returned URL when RESOLVE is
nil.  Clients must still check redirects before sending the headers."
  (let ((response (when resolve (zr-tramp-webdav--request file "HEAD"))))
    (when (and response (not (<= 200 (plist-get response :status) 299)))
      (zr-tramp-webdav--http-error response file))
    (let* ((vec (tramp-dissect-file-name (expand-file-name file)))
           (original (zr-tramp-webdav--url vec))
           (url (or (plist-get response :url) redirect original)))
      (when (and redirect (not resolve)
                 (not (zr-tramp-webdav--same-origin-url-p url (zr-tramp-webdav--origin original))))
        (signal 'file-error (list "Unsafe WebDAV redirect" file)))
      (let* ((options (zr-http-request-options url (zr-tramp-webdav--http-options file)))
             (headers (zr-tramp-webdav--merge-headers
                       (zr-http--check-headers (plist-get options :headers))))
             (authorization (unless (assoc-string "Authorization" headers t)
                              (zr-tramp-webdav--authorization vec))))
        (cons url (if authorization
                      (append headers (list (cons "Authorization" authorization)))
                    headers))))))

(defun zr-tramp-webdav--http-error (response file &optional exclusive)
  "Signal an appropriate file error for RESPONSE concerning FILE.
EXCLUSIVE makes HTTP 412 a `file-already-exists' error."
  (let ((status (plist-get response :status)))
    (signal (cond ((memq status '(404 410)) 'file-missing)
                  ((and exclusive (= status 412)) 'file-already-exists)
                  (t 'file-error))
            (list (if (= status 412)
                      "WebDAV precondition failed; file already exists or changed on server"
                    (format "WebDAV request failed: HTTP %s" status)) file))))

(defun zr-tramp-webdav--xml (response)
  "Parse the XML body of RESPONSE with namespace expansion."
  (condition-case err
      (with-temp-buffer
        (insert (decode-coding-string (plist-get response :body) 'utf-8))
        (let ((root (car (xml-parse-region (point-min) (point-max) nil nil t))))
          (unless (equal (car-safe root) '("DAV:" . "multistatus"))
            (error "Expected DAV:multistatus"))
          root))
    (error (signal 'file-error
                   (list "Invalid WebDAV XML response" (error-message-string err))))))

(defun zr-tramp-webdav--children (node name)
  "Return the DAV children of NODE with local NAME."
  (cl-remove-if-not (lambda (child) (equal (car-safe child) (cons "DAV:" name)))
                    (cddr node)))

(defun zr-tramp-webdav--text (node)
  "Return direct text children of XML NODE, with outer whitespace removed."
  (string-trim (mapconcat #'identity (cl-remove-if-not #'stringp (cddr node)) "")))

(defun zr-tramp-webdav--child-text (node name)
  "Return text from the first DAV child of NODE with NAME."
  (zr-tramp-webdav--text (car (zr-tramp-webdav--children node name))))

(defun zr-tramp-webdav--status (node)
  "Return the HTTP status in DAV NODE, or nil if it is absent."
  (let ((text (zr-tramp-webdav--child-text node "status")))
    (when (string-match "HTTP/[0-9.]+ +\\([0-9][0-9][0-9]\\)" text)
      (string-to-number (match-string 1 text)))))

(defun zr-tramp-webdav--time (text)
  "Parse HTTP or ISO date TEXT, returning nil for an unknown date."
  (unless (string-empty-p (or text ""))
    ;; `set-visited-file-modtime' interprets integers as flags.
    (ignore-errors (time-convert (date-to-time text) t))))

(defun zr-tramp-webdav--href-path (href base)
  "Decode an HTTP HREF relative to BASE, or nil for another origin.
Encoded slashes and dot components are rejected to preserve hierarchy."
  (unless (string-empty-p href)
    (let* ((url (url-expand-file-name href base))
           (parsed (url-generic-parse-url url))
           (path (car (url-path-and-query parsed))))
      (when (and (equal (zr-tramp-webdav--origin url)
                        (zr-tramp-webdav--origin base))
                 (not (url-user parsed)) (not (url-password parsed))
                 (not (let ((case-fold-search t))
                        (string-match-p "%2f\\|%00" path))))
        (setq path (decode-coding-string
                    (url-unhex-string (encode-coding-string path 'utf-8)) 'utf-8))
        (unless (cl-intersection '("." "..") (split-string path "/") :test #'equal)
          (directory-file-name path))))))

(defun zr-tramp-webdav--entries (response)
  "Return metadata entries parsed from a PROPFIND RESPONSE."
  (let (entries)
    (dolist (node (zr-tramp-webdav--children (zr-tramp-webdav--xml response) "response"))
      (when-let* ((path (zr-tramp-webdav--href-path
                        (zr-tramp-webdav--child-text node "href")
                        (plist-get response :url))))
        (let (properties success)
          (dolist (propstat (zr-tramp-webdav--children node "propstat"))
            (when (equal (zr-tramp-webdav--status propstat) 200)
              (setq success t
                    properties
                    (append properties
                            (cddr (car (zr-tramp-webdav--children propstat "prop")))))))
          (let* ((prop (cons '("DAV:" . "prop") (cons nil properties)))
                 (modified (zr-tramp-webdav--child-text prop "getlastmodified"))
                 (etag (zr-tramp-webdav--child-text prop "getetag")))
            (push (list :path path
                        :status (or (zr-tramp-webdav--status node) (if success 200 403))
                        :directory (and (zr-tramp-webdav--children
                                         (car (zr-tramp-webdav--children prop "resourcetype"))
                                         "collection") t)
                        :size (string-to-number (zr-tramp-webdav--child-text prop "getcontentlength"))
                        :mtime (zr-tramp-webdav--time modified)
                        :modified (unless (string-empty-p modified) modified)
                        :ctime (zr-tramp-webdav--time (zr-tramp-webdav--child-text prop "creationdate"))
                        :etag (unless (string-empty-p etag) etag)) entries)))))
    (nreverse entries)))

(defun zr-tramp-webdav--propfind (file depth)
  "Retrieve WebDAV metadata for FILE at DEPTH, returning the response."
  (zr-tramp-webdav--request
   file "PROPFIND" `(("Depth" . ,depth) ("Content-Type" . "application/xml; charset=utf-8"))
   zr-tramp-webdav--propfind-body))

(defun zr-tramp-webdav--cached-collection-p (vec localname)
  "Whether cached metadata identifies VEC's LOCALNAME as a collection.
Actual attributes take precedence over hints recorded after MKCOL."
  (let ((entry (tramp-get-file-property vec localname "zr-webdav-stat" tramp-cache-undefined)))
    (if (eq entry tramp-cache-undefined)
        (tramp-get-file-property vec localname "zr-webdav-collection")
      (plist-get entry :directory))))

(defun zr-tramp-webdav--stat-response (response file)
  "Return FILE's metadata in PROPFIND RESPONSE, or nil when missing."
  (pcase (plist-get response :status)
    ((or 404 410) nil)
    (207
     (let* ((path (zr-tramp-webdav--href-path
                   (plist-get response :url) (plist-get response :url)))
            (entry (cl-find path (zr-tramp-webdav--entries response)
                            :key (lambda (e) (plist-get e :path)) :test #'equal)))
       (unless entry
         (signal 'file-error (list "WebDAV response omitted requested resource" file)))
       (pcase (plist-get entry :status)
         ((or 404 410) nil)
         (200 entry)
         (_ (zr-tramp-webdav--http-error entry file)))))
    (_ (zr-tramp-webdav--http-error response file))))

(defun zr-tramp-webdav--stat (file &optional fresh)
  "Return metadata for FILE, or nil if missing; FRESH bypasses the cache.
Non-essential metadata checks always reuse cached values."
  (setq file (expand-file-name file))
  (with-parsed-tramp-file-name file nil
    (let ((remote-file-name-inhibit-cache
           (unless non-essential (or fresh remote-file-name-inhibit-cache))))
      (with-tramp-file-property v localname "zr-webdav-stat"
        ;; Completion also calls predicates on "../" and speculative
        ;; names.  Listing a directory is enough to cache its children;
        ;; checking those candidates must not start additional requests.
        (when non-essential (throw 'zr-tramp-webdav--non-essential nil))
        (let* ((collection
                (let ((remote-file-name-inhibit-cache nil))
                  (zr-tramp-webdav--cached-collection-p v localname)))
               ;; Emacs removes trailing slashes before file predicates.
               ;; Reuse known directory types only to select the URL;
               ;; the response still supplies fresh metadata.
               (target (if (or collection
                               (equal (file-name-as-directory file) default-directory))
                           (file-name-as-directory file) file))
               (response (zr-tramp-webdav--propfind target "0"))
               (status (plist-get response :status)))
          ;; A collection may have become a regular file, or the caller
          ;; may be testing a file using directory syntax.
          (when (and (not (equal target (directory-file-name target)))
                     (memq status '(404 410)))
            (setq response (zr-tramp-webdav--propfind (directory-file-name target) "0")
                  status (plist-get response :status)))
          (let ((entry (zr-tramp-webdav--stat-response response file)))
            (tramp-set-file-property v localname "zr-webdav-collection" (plist-get entry :directory))
            entry))))))

(defun zr-tramp-webdav--attributes (entry file id-format)
  "Convert metadata ENTRY for FILE to file attributes in ID-FORMAT."
  (when entry
    (let ((directory (plist-get entry :directory))
          (unknown (if (eq id-format 'string) "unknown" -1)))
      (list directory 1 unknown unknown '(0 0)
            (or (plist-get entry :mtime) '(0 0))
            (or (plist-get entry :ctime) '(0 0)) (plist-get entry :size)
            (if directory "drwx------" "-rw-------") nil
            (abs (sxhash-equal (directory-file-name (expand-file-name file))))
            (cons -1 (abs (sxhash-equal (file-remote-p file))))))))

(defun zr-tramp-webdav--file-attributes (file &optional id-format)
  "Implement `file-attributes' for FILE and ID-FORMAT."
  (zr-tramp-webdav--attributes (zr-tramp-webdav--stat file) file id-format))

(defun zr-tramp-webdav--directory-entries (directory)
  "Return (NAME . METADATA) pairs for immediate children of DIRECTORY."
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (with-parsed-tramp-file-name directory nil
    (with-tramp-file-property v localname "directory-webdav"
      (let ((response (zr-tramp-webdav--propfind directory "1")))
        (unless (= (plist-get response :status) 207)
          (zr-tramp-webdav--http-error response directory))
        (let* ((path (zr-tramp-webdav--href-path
                      (plist-get response :url) (plist-get response :url)))
               (prefix (file-name-as-directory path))
               (entries (zr-tramp-webdav--entries response))
               (self (cl-find path entries :key (lambda (e) (plist-get e :path)) :test #'equal))
               result)
          (unless (and self (= (plist-get self :status) 200) (plist-get self :directory))
            (signal 'file-error (list "Not an accessible WebDAV directory" directory)))
          ;; Do not query the parent: the DAV endpoint itself may be the
          ;; highest accessible collection on this server.
          (push (cons "." self) result)
          (push (cons ".." self) result)
          (dolist (entry entries)
            (let ((child (plist-get entry :path)))
              (when (and (string-prefix-p prefix child)
                         (not (equal child path))
                         (not (string-search "/" (substring child (length prefix)))))
                (unless (= (plist-get entry :status) 200)
                  (zr-tramp-webdav--http-error entry directory))
                (let ((name (substring child (length prefix))))
                  (push (cons name entry) result)
                  (tramp-set-file-property
                   v (concat (file-name-as-directory localname) name) "zr-webdav-stat" entry)))))
          (tramp-set-file-property v localname "zr-webdav-stat" self)
          (nreverse result))))))

(defun zr-tramp-webdav--directory-files-and-attributes
    (directory &optional full match nosort id-format count)
  "Implement `directory-files-and-attributes' with its usual arguments."
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (let ((entries (zr-tramp-webdav--directory-entries directory)) result)
    (dolist (entry entries)
      (when (or (not match) (string-match-p match (car entry)))
        (let ((file (concat directory (car entry))))
          (push (cons (if full file (car entry))
                      (zr-tramp-webdav--attributes (cdr entry) file id-format)) result))))
    (setq result (if nosort (nreverse result)
                   (sort result (lambda (a b) (string< (car a) (car b))))))
    (if (natnump count) (seq-take result count) result)))

(defun zr-tramp-webdav--directory-files (directory &optional full match nosort count)
  "Implement `directory-files' with its usual arguments."
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (let (result)
    ;; Callers such as project discovery only need names.  Constructing
    ;; attributes would expand and dissect every child's remote path.
    (dolist (entry (zr-tramp-webdav--directory-entries directory))
      (when (or (not match) (string-match-p match (car entry)))
        (push (if full (concat directory (car entry)) (car entry)) result)))
    (setq result (if nosort (nreverse result) (sort result #'string<)))
    (if (natnump count) (seq-take result count) result)))

(defun zr-tramp-webdav--all-completions (file directory)
  "Return completions for FILE in DIRECTORY."
  ;; Newer TRAMP completion skeletons require a persistent TRAMP process.
  ;; Cached HTTP listings are usable without one.
  (ignore-error file-missing
    (let ((completion-ignore-case read-file-name-completion-ignore-case))
      (all-completions
       file (mapcar (lambda (entry)
                      (if (plist-get (cdr entry) :directory)
                          (file-name-as-directory (car entry)) (car entry)))
                    (zr-tramp-webdav--directory-entries directory))))))

(defun zr-tramp-webdav--file-exists-p (file)
  "Whether FILE exists.  Preserve transport and permission errors."
  (and (zr-tramp-webdav--stat file) t))

(defun zr-tramp-webdav--file-writable-p (file)
  "Estimate whether FILE can be written; the server has the final say."
  (setq file (expand-file-name file))
  (or ;; A visited file establishes its containing directory.  Emacs
      ;; checks that directory on every save, even without a precious save.
      (and zr-tramp-webdav--visited
           (not (plist-get (cdr zr-tramp-webdav--visited) :missing))
           (equal (file-name-as-directory file)
                  (file-name-directory (car zr-tramp-webdav--visited))))
      (zr-tramp-webdav--file-exists-p file)
      (file-directory-p (file-name-directory (directory-file-name file)))))

(defun zr-tramp-webdav--flush (file)
  "Invalidate FILE, its descendants and its parent's directory listing."
  (with-parsed-tramp-file-name (expand-file-name file) nil
    (tramp-flush-directory-properties v localname)))

(defun zr-tramp-webdav--flush-response (file response)
  "Invalidate FILE and a redirected resource named by RESPONSE."
  (zr-tramp-webdav--flush file)
  (when-let* ((url (plist-get response :url))
              (path (zr-tramp-webdav--href-path url url)))
    (with-parsed-tramp-file-name file nil
      (unless (equal path (directory-file-name localname))
        (tramp-flush-directory-properties v path)))))

(defun zr-tramp-webdav--get (file)
  "Retrieve FILE, returning a successful GET response."
  (let ((response (zr-tramp-webdav--request file "GET")))
    (unless (= (plist-get response :status) 200)
      (zr-tramp-webdav--http-error response file))
    (zr-tramp-webdav--cache-response file response (length (plist-get response :body)))
    response))

(defun zr-tramp-webdav--response-entry (response)
  "Extract file validators and modification time from HTTP RESPONSE."
  (let* ((headers (plist-get response :headers))
         (modified (zr-tramp-webdav--header headers "last-modified")))
    (list :etag (zr-tramp-webdav--header headers "etag") :modified modified
          :mtime (zr-tramp-webdav--time modified))))

(defun zr-tramp-webdav--cache-response (file response size &optional previous)
  "Cache regular FILE's HTTP RESPONSE and byte SIZE, returning its metadata.
Preserve the creation time from PREVIOUS or cached attributes, but replace
old validators and modification times with those from RESPONSE."
  (with-parsed-tramp-file-name (expand-file-name file) nil
    (let* ((remote-file-name-inhibit-cache nil)
           (previous (or previous (tramp-get-file-property v localname "zr-webdav-stat")))
           (entry (append (zr-tramp-webdav--response-entry response)
                          (list :path (zr-tramp-webdav--href-path
                                       (plist-get response :url) (plist-get response :url))
                                :status 200 :directory nil :size size
                                :ctime (plist-get previous :ctime)))))
      (tramp-set-file-property v localname "zr-webdav-stat" entry))))

(defun zr-tramp-webdav--setup-buffer ()
  "Keep the original WebDAV resource in place when making a backup."
  (when (and buffer-file-name (zr-tramp-webdav-file-name-p buffer-file-name))
    (setq-local backup-by-copying t)))

(put 'zr-tramp-webdav--setup-buffer 'permanent-local-hook t)

(defun zr-tramp-webdav--remember (file entry)
  "Record FILE and ENTRY as the current buffer's visited state."
  (setq zr-tramp-webdav--visited (cons (expand-file-name file) entry))
  ;; Renaming the original to a backup would invalidate its If-Match guard.
  (zr-tramp-webdav--setup-buffer)
  (add-hook 'after-change-major-mode-hook #'zr-tramp-webdav--setup-buffer nil t)
  (tramp-run-real-handler #'set-visited-file-modtime
                         (list (or (plist-get entry :mtime) '(0 0)))))

(defun zr-tramp-webdav--file-local-copy (file)
  "Download FILE to a private local temporary file and return its name."
  (when (file-directory-p file)
    (signal 'file-error (list "Cannot read a WebDAV directory as a file" file)))
  (let ((temp (tramp-compat-make-temp-file file)) success)
    (unwind-protect
        (progn
          (zr-tramp-webdav--write-bytes (plist-get (zr-tramp-webdav--get file) :body) temp)
          (run-hooks 'tramp-handle-file-local-copy-hook)
          (setq success t)
          temp)
      (unless success (delete-file temp)))))

(defun zr-tramp-webdav--insert-file-contents (file &optional visit beg end replace)
  "Implement `insert-file-contents' with its usual arguments."
  (barf-if-buffer-read-only)
  (when (and visit (or beg end))
    (error "Cannot visit a partial file"))
  (setq file (expand-file-name file))
  (let ((temp (tramp-compat-make-temp-file file)) response result coding)
    (unwind-protect
        (condition-case err
            (progn
              (let ((entry (zr-tramp-webdav--stat file)))
                (unless entry
                  (signal 'file-missing (list "No such WebDAV file" file)))
                (when (plist-get entry :directory)
                  (signal 'file-error (list "Cannot read a WebDAV directory as a file" file))))
              (setq response (zr-tramp-webdav--get file))
              (zr-tramp-webdav--write-bytes (plist-get response :body) temp)
              (let ((file-coding-system-alist
                     (tramp-find-file-name-coding-system-alist file temp)))
                (setq result (insert-file-contents temp nil beg end replace)
                      coding last-coding-system-used))
              (when visit
                (setq buffer-file-name file)
                (zr-tramp-webdav--remember file (zr-tramp-webdav--response-entry response))
                (set-buffer-modified-p nil))
              (list file (cadr result)))
          (file-missing
           (when visit
             (setq buffer-file-name file)
             (zr-tramp-webdav--remember file '(:missing t))
             (tramp-run-real-handler #'set-visited-file-modtime '(-1))
             (set-buffer-modified-p nil))
           (signal (car err) (cdr err))))
      (delete-file temp)
      (when coding (setq last-coding-system-used coding)))))

(defun zr-tramp-webdav--conditions (entry)
  "Return conditional write headers for metadata ENTRY."
  (let ((etag (plist-get entry :etag)) (modified (plist-get entry :modified)))
    (cond ((plist-get entry :missing) '(("If-None-Match" . "*")))
          ((and etag (not (string-prefix-p "W/" etag))) (list (cons "If-Match" etag)))
          (modified (list (cons "If-Unmodified-Since" modified))))))

(defun zr-tramp-webdav--mutate
    (file method &optional headers data exclusive accepted-statuses)
  "Run METHOD on FILE using HEADERS and DATA, invalidating changed metadata.
EXCLUSIVE controls the error for a failed create-only precondition.
ACCEPTED-STATUSES are HTTP errors the caller handles itself."
  (let (copied)
    (unwind-protect
        (let ((response (zr-tramp-webdav--request file method headers data)))
          (zr-tramp-webdav--check-mutation-response response file exclusive accepted-statuses)
          ;; A successful COPY changes only the destination.  Keep source
          ;; attributes for subsequent copies and local downloads.
          (setq copied (equal method "COPY"))
          response)
      (unless copied (zr-tramp-webdav--flush file)))))

(defun zr-tramp-webdav--check-mutation-response
    (response file &optional exclusive accepted-statuses)
  "Check mutation RESPONSE for FILE, including per-resource failures.
EXCLUSIVE and ACCEPTED-STATUSES have the meaning used by
`zr-tramp-webdav--mutate'."
  (let ((status (plist-get response :status)))
    (unless (or (<= 200 status 299) (memq status accepted-statuses))
      (zr-tramp-webdav--http-error response file exclusive))
    (when (= status 207)
      (let ((nodes (zr-tramp-webdav--children (zr-tramp-webdav--xml response) "response")))
        (unless nodes
          (signal 'file-error (list "Empty WebDAV mutation response" file)))
        (dolist (node nodes)
          (unless (let ((code (zr-tramp-webdav--status node)))
                    (and code (<= 200 code 299)))
            (zr-tramp-webdav--http-error
             (list :status (or (zr-tramp-webdav--status node) 500)) file)))))))

(defun zr-tramp-webdav--write-region (start end file &optional append visit _lockname mustbenew)
  "Implement `write-region' using a conditional WebDAV PUT."
  (setq file (expand-file-name file))
  (let* ((entry (when (equal file (car zr-tramp-webdav--visited))
                  (cdr zr-tramp-webdav--visited)))
         (existing
          (cond
           ;; If-None-Match performs exclusive creation atomically.
           ((eq mustbenew 'excl) nil)
           ;; The visited validator guards the actual PUT, even if the
           ;; file changes after Emacs's save-time version check.
           ((and (not append) (not mustbenew) (zr-tramp-webdav--conditions entry))
            (unless (plist-get entry :missing)
              (with-parsed-tramp-file-name file nil
                (let ((remote-file-name-inhibit-cache nil))
                  (tramp-get-file-property v localname "zr-webdav-stat" entry)))))
           (t (zr-tramp-webdav--stat file t))))
         (exclusive (or (eq mustbenew 'excl) (and mustbenew (not existing))))
         (temp (tramp-compat-make-temp-file file))
         response saved coding data)
    (unwind-protect
        (progn
          (when (plist-get existing :directory)
            (signal 'file-error (list "Cannot overwrite a WebDAV directory" file)))
          (when (and mustbenew existing
                     (or (eq mustbenew 'excl)
                         (not (y-or-n-p (format "File %s exists; overwrite? " file)))))
            (signal 'file-already-exists (list "File exists" file)))
          (when append
            (if existing
                (let ((download (zr-tramp-webdav--get file)))
                  (zr-tramp-webdav--write-bytes (plist-get download :body) temp)
                  (setq entry (zr-tramp-webdav--response-entry download)))
              (setq entry '(:missing t))))
          (let ((create-lockfiles nil)
                (file-coding-system-alist (tramp-find-file-name-coding-system-alist file temp)))
            (write-region start end temp append 'silent)
            (setq coding last-coding-system-used))
          (setq data (zr-tramp-webdav--read-bytes temp)
                response
                (zr-tramp-webdav--mutate
                 file "PUT"
                 (append '(("Content-Type" . "application/octet-stream"))
                         (if exclusive '(("If-None-Match" . "*"))
                           (zr-tramp-webdav--conditions entry)))
                 data exclusive)
                saved (zr-tramp-webdav--cache-response file response (length data) existing))
          (when (or (eq visit t) (stringp visit))
            (setq buffer-file-name (if (stringp visit) (expand-file-name visit) file))
            (unless (or (plist-get saved :etag) (plist-get saved :mtime))
              (setq saved (zr-tramp-webdav--stat file t)))
            (if (and file-precious-flag (not (equal file buffer-file-name))
                     (equal buffer-file-name (car zr-tramp-webdav--visited)))
                ;; write-region VISIT names the real file, but this PUT
                ;; only wrote its temporary replacement.  Keep the old
                ;; destination validator until the subsequent MOVE.
                (progn
                  (setq zr-tramp-webdav--pending-move
                        (list :from file :to buffer-file-name
                              :old (cdr zr-tramp-webdav--visited)))
                  (tramp-run-real-handler #'set-visited-file-modtime
                                          (list (or (plist-get saved :mtime) '(0 0)))))
              (zr-tramp-webdav--remember buffer-file-name saved))
            (set-buffer-modified-p nil))
          (run-hooks 'tramp-handle-write-region-hook)
          (when (and (not noninteractive) (or (null visit) (eq visit t) (stringp visit)))
            (message "Wrote %s" file))
          nil)
      (delete-file temp)
      (when coding (setq last-coding-system-used coding)))))

(defun zr-tramp-webdav--set-visited-file-modtime (&optional time)
  "Record TIME or freshly retrieved metadata for the visited WebDAV file."
  (if time
      (tramp-run-real-handler #'set-visited-file-modtime (list time))
    (let ((entry (zr-tramp-webdav--stat buffer-file-name t)))
      (zr-tramp-webdav--remember buffer-file-name (or entry '(:missing t)))
      (unless entry (tramp-run-real-handler #'set-visited-file-modtime '(-1))))))

(defun zr-tramp-webdav--verify-visited-file-modtime (&optional buffer)
  "Check BUFFER's recorded HTTP validators against current server metadata."
  (with-current-buffer (or buffer (current-buffer))
    (if (not buffer-file-name) t
      (let* ((current (zr-tramp-webdav--stat buffer-file-name t))
             (old (cdr zr-tramp-webdav--visited))
             (etag (plist-get old :etag)))
        (cond ((not current) (or (plist-get old :missing)
                                (equal (visited-file-modtime) -1)))
              ((plist-get old :missing) nil)
              ((and etag (plist-get current :etag))
               (equal etag (plist-get current :etag)))
              ((and (plist-get current :mtime) (not (equal (visited-file-modtime) 0)))
               (time-equal-p (plist-get current :mtime) (visited-file-modtime)))
              (t t))))))

(defun zr-tramp-webdav--make-directory (directory &optional parents)
  "Create DIRECTORY using MKCOL, optionally creating PARENTS."
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (with-parsed-tramp-file-name directory nil
    (unless (and parents (zr-tramp-webdav--cached-collection-p v localname))
      ;; MKCOL checks existence atomically; no preceding PROPFIND is needed.
      (let ((response (zr-tramp-webdav--mutate directory "MKCOL" nil nil nil '(405 409))))
        (when (= (plist-get response :status) 409)
          (let ((parent (file-name-directory (directory-file-name directory))))
            (unless (and parents (not (equal parent directory)))
              (zr-tramp-webdav--http-error response directory))
            (make-directory parent t)
            ;; Retry once: a persistent 409 must not recurse indefinitely.
            (setq response (zr-tramp-webdav--mutate directory "MKCOL" nil nil nil '(405)))))
        (when (and (= (plist-get response :status) 405)
                   (not (and parents
                             (plist-get (zr-tramp-webdav--stat directory t) :directory))))
          (signal 'file-already-exists (list "File exists" directory)))
        ;; Creation establishes the type and URL, but not DAV timestamps
        ;; or validators.  Retrieve actual attributes only when needed.
        (tramp-set-file-property v localname "zr-webdav-collection" t)))
    nil))

(defun zr-tramp-webdav--delete-file (file &optional trash)
  "Delete FILE using WebDAV; refuse an unsupported TRASH request."
  (when (and trash delete-by-moving-to-trash)
    (signal 'file-error '("WebDAV does not support trash")))
  (when (file-directory-p file)
    (signal 'file-error (list "File is a directory" file)))
  (zr-tramp-webdav--mutate file "DELETE")
  nil)

(defun zr-tramp-webdav--delete-directory (directory &optional recursive trash)
  "Delete DIRECTORY, checking emptiness unless RECURSIVE; honor TRASH."
  (when (and trash delete-by-moving-to-trash)
    (signal 'file-error '("WebDAV does not support trash")))
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (let ((remote-file-name-inhibit-cache t))
    (if recursive
        (unless (file-directory-p directory)
          (signal 'file-error (list "Not a WebDAV directory" directory)))
      ;; Depth 1 establishes both the directory's type and its emptiness.
      (when (cl-some (lambda (entry) (not (member (car entry) '("." ".."))))
                     (zr-tramp-webdav--directory-entries directory))
        (signal 'file-error (list "Directory is not empty" directory)))))
  (zr-tramp-webdav--mutate directory "DELETE")
  nil)

(defun zr-tramp-webdav--destination (file newname)
  "Expand NEWNAME, appending the base name of FILE for a directory name."
  (setq newname (expand-file-name newname))
  (if (directory-name-p newname)
      (concat newname (file-name-nondirectory (directory-file-name file)))
    newname))

(defun zr-tramp-webdav--check-destination (file newname okay &optional directory)
  "Check a copy/move from FILE to NEWNAME with overwrite option OKAY.
DIRECTORY permits replacing an empty directory.  Return overwrite consent."
  (when (equal (expand-file-name file) (expand-file-name newname))
    (signal 'file-error (list "Source and destination are the same file" file)))
  (let* ((remote (zr-tramp-webdav-file-name-p newname))
         ;; COPY/MOVE Overwrite:F and PUT If-None-Match:* reject existing
         ;; remote targets atomically.  Only overwrites need a type check.
         (entry (when (and remote okay) (zr-tramp-webdav--stat newname t)))
         (exists (if remote (and entry t) (file-exists-p newname)))
         (target-directory (and exists (if remote (plist-get entry :directory)
                                         (file-directory-p newname)))))
    (when (and exists
               (or (not okay)
                   (and (integerp okay)
                        (not (y-or-n-p (format "File %s exists; overwrite? " newname))))))
      (signal 'file-already-exists (list "File exists" newname)))
    (when (and target-directory
               (or (not directory)
                   (directory-files newname nil directory-files-no-dot-files-regexp)))
      (signal 'file-error (list "Cannot overwrite a directory" newname)))
    (when (and exists directory (not target-directory))
      (signal 'file-error (list "Cannot replace a file with a directory" newname)))
    (if (integerp okay) exists okay)))

(defun zr-tramp-webdav--server-copy-move (file newname method overwrite &optional headers)
  "Use server METHOD from FILE to NEWNAME with OVERWRITE and HEADERS."
  (unwind-protect
      (zr-tramp-webdav--mutate
       file method
       (append `(("Destination" . ,(zr-tramp-webdav--url (tramp-dissect-file-name newname)))
                 ("Overwrite" . ,(if overwrite "T" "F"))) headers)
       nil (not overwrite))
    (zr-tramp-webdav--flush newname)))

(defun zr-tramp-webdav--copy-version (response data)
  "Return validators and the digest of DATA written or read in RESPONSE."
  (let* ((entry (zr-tramp-webdav--response-entry response))
         (etag (plist-get entry :etag)))
    (list :etag (and etag (not (string-prefix-p "W/" etag)) etag)
          :modified (plist-get entry :modified) :sha256 (secure-hash 'sha256 data))))

(defun zr-tramp-webdav--local-copy-target (file)
  "Read local FILE's destination version and bytes, or return `missing'."
  (condition-case nil
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (cons (list :sha256 (secure-hash 'sha256 (current-buffer))) (buffer-string)))
    (file-missing (cons 'missing nil))))

(defun zr-tramp-webdav-copy-file-async (file newname callback &optional options)
  "Copy FILE to NEWNAME asynchronously, overwriting an existing file.
Create destination parent directories.  At least one path must use WebDAV;
the other may be local or WebDAV.  Call CALLBACK once with (SUCCESS ERROR),
where ERROR is an Emacs condition or nil.  Return a cancellation function.
Local uploads snapshot the saved bytes before returning.  Downloads are
published locally after a complete response; same-server copies use COPY.
Use configured or previously entered credentials; authentication never
prompts during completion.
OPTIONS may contain :check-function, called with the destination version
and source digest before writing; it may return `skip' or signal refusal.
:require-validator refuses unguarded remote replacement.  :backup-file
saves existing destination bytes before replacement; :prune-function
selects backup filenames to delete after success.  :result-function receives
the actual written version before CALLBACK reports success.  Protected
remote transfers and backup maintenance remain asynchronous."
  (let* ((file (expand-file-name file))
         (newname (expand-file-name newname))
         (source-remote (zr-tramp-webdav-file-name-p file))
         (target-remote (zr-tramp-webdav-file-name-p newname))
         (same-server (and source-remote target-remote (tramp-equal-remote file newname)))
         (backup-file (plist-get options :backup-file))
         (backup-remote (and backup-file (zr-tramp-webdav-file-name-p backup-file)))
         (http-defaults zr-http-default-options)
         (http-options zr-tramp-webdav-http-options)
         (authorizations
          (mapcar (lambda (name)
                    (let ((vec (tramp-dissect-file-name name)))
                      (cons (tramp-make-tramp-file-name vec 'noloc)
                            (zr-tramp-webdav--authorization vec))))
                  (delq nil (list (and source-remote file) (and target-remote newname)
                                  (and backup-remote backup-file)))))
         request done backed-up published-version source-version)
    (unless (and (or source-remote target-remote)
                 (or source-remote (not (file-remote-p file)))
                 (or target-remote (not (file-remote-p newname)))
                 (not (equal file newname)) (not (directory-name-p newname))
                 (or (not backup-file) backup-remote (not (file-remote-p backup-file))))
      (user-error "Async copies require distinct local/WebDAV file names"))
    (cl-labels
        ((finish (error)
           (unless done
             (setq done t)
             (when request (funcall request))
             (when (and error published-version (not (eq (car error) 'quit)))
               (message "Copy succeeded; backup cleanup failed: %s" (error-message-string error))
               (setq error nil))
             (when (and error source-remote) (zr-tramp-webdav--flush file))
             (when target-remote (zr-tramp-webdav--flush newname))
             (when (and (not error) published-version
                        (plist-get options :result-function))
               (funcall (plist-get options :result-function) published-version))
             (funcall callback (not error) error)))
         (send (name method continuation &optional headers data)
           (let ((zr-http-default-options http-defaults)
                 (zr-tramp-webdav-http-options http-options))
             (condition-case err
                 (setq request
                       (zr-tramp-webdav--request-async
                        name method
                        (lambda (response error)
                          (unless done
                            (when (member method '("PUT" "MKCOL"))
                              (zr-tramp-webdav--flush-response name response))
                            (if error (finish error)
                              (condition-case err
                                  (funcall continuation response)
                                (error (finish err))
                                (quit (finish err))))))
                        headers data
                        (lambda (vec)
                          (cdr (assoc (tramp-make-tramp-file-name vec 'noloc) authorizations)))))
               (error (finish err)))))
         (stat (name continuation)
           (send name "PROPFIND"
                 (lambda (response)
                   (funcall continuation (zr-tramp-webdav--stat-response response name)))
                 '(("Depth" . "0") ("Content-Type" . "application/xml; charset=utf-8"))
                 zr-tramp-webdav--propfind-body))
         (regular-files (directory response)
           (unless (= (plist-get response :status) 207)
             (zr-tramp-webdav--http-error response directory))
           (let* ((prefix (file-name-as-directory
                           (tramp-file-name-localname (tramp-dissect-file-name directory))))
                  result)
             (dolist (entry (zr-tramp-webdav--entries response))
               (let ((path (plist-get entry :path)))
                 (when (and (string-prefix-p prefix path)
                            (not (string-search "/" (substring path (length prefix)))))
                   (unless (= (plist-get entry :status) 200)
                     (zr-tramp-webdav--http-error entry directory))
                   (unless (plist-get entry :directory)
                     (push (concat directory (substring path (length prefix))) result)))))
             result))
         (prune-files (files)
           (if (not files) (finish nil)
             (if backup-remote
                 (send (car files) "DELETE"
                       (lambda (response)
                         (zr-tramp-webdav--check-mutation-response response (car files))
                         (zr-tramp-webdav--flush (car files))
                         (prune-files (cdr files))))
               (dolist (name files) (delete-file name))
               (finish nil))))
         (prune ()
           (let ((select (and backed-up (plist-get options :prune-function))))
             (if (not select) (finish nil)
               (let ((directory (file-name-directory backup-file)))
                 (if backup-remote
                     (send directory "PROPFIND"
                           (lambda (response)
                             (prune-files (funcall select (regular-files directory response))))
                           '(("Depth" . "1") ("Content-Type" . "application/xml; charset=utf-8"))
                           zr-tramp-webdav--propfind-body)
                   (prune-files
                    (funcall select
                             (cl-loop for (name . attributes)
                                      in (directory-files-and-attributes directory t nil t 'integer)
                                      when (null (file-attribute-type attributes)) collect name))))))))
         (backup (data continuation)
           (if (not backup-file) (funcall continuation)
             (if backup-remote
                 (mkdir (file-name-directory backup-file)
                        (lambda ()
                          (send backup-file "PUT"
                                (lambda (response)
                                  (zr-tramp-webdav--check-mutation-response response backup-file t)
                                  (setq backed-up t)
                                  (funcall continuation))
                                '(("Content-Type" . "application/octet-stream")
                                  ("If-None-Match" . "*")) data)))
               (make-directory (file-name-directory backup-file) t)
               (let ((coding-system-for-write 'no-conversion))
                 (write-region data nil backup-file nil 'silent nil 'excl))
               (setq backed-up t)
               (funcall continuation))))
         (mkdir (directory continuation &optional retried)
           (let* ((vec (tramp-dissect-file-name directory))
                  (localname (tramp-file-name-localname vec)))
             (if (zr-tramp-webdav--cached-collection-p vec localname)
                 (funcall continuation)
               (send directory "MKCOL"
                     (lambda (response)
                       (zr-tramp-webdav--check-mutation-response
                        response directory nil '(405 409))
                       (pcase (plist-get response :status)
                         (409
                          (let ((parent (file-name-directory (directory-file-name directory))))
                            (when (or retried (equal directory parent))
                              (zr-tramp-webdav--http-error response directory))
                            (mkdir parent (lambda () (mkdir directory continuation t)))))
                         (405
                          (stat directory
                                (lambda (entry)
                                  (unless (plist-get entry :directory)
                                    (signal 'file-already-exists (list "File exists" directory)))
                                  (tramp-set-file-property vec localname "zr-webdav-collection" t)
                                  (funcall continuation))))
                         (_
                          (tramp-set-file-property vec localname "zr-webdav-collection" t)
                          (funcall continuation))))))))
         (publish (data version)
           (let* ((missing (eq version 'missing))
                  (conditions (when options
                                (zr-tramp-webdav--conditions
                                 (if missing '(:missing t) version))))
                  (copy (and same-server
                             (or (not options)
                                 (and (plist-get source-version :etag)
                                      (or missing (plist-get version :etag))))))
                  (complete (lambda (response)
                              (zr-tramp-webdav--check-mutation-response response newname)
                              (when options
                                (setq published-version
                                      (zr-tramp-webdav--copy-version response data)))
                              (prune))))
             (if copy
                 (send file "COPY" complete
                       (append `(("Destination" . ,(zr-tramp-webdav--url
                                                    (tramp-dissect-file-name newname)))
                                 ("Overwrite" . ,(if (and options missing) "F" "T")))
                               (when options
                                 (append (list (cons "If-Match" (plist-get source-version :etag)))
                                         (unless missing
                                           (list (cons "If" (format "<%s> ([%s])"
                                                                    (zr-tramp-webdav--url
                                                                     (tramp-dissect-file-name newname))
                                                                    (plist-get version :etag)))))))))
               (send newname "PUT" complete
                     (append '(("Content-Type" . "application/octet-stream")) conditions)
                     data))))
         (prepare (data version old-data)
           (let ((decision (when (plist-get options :check-function)
                             (funcall (plist-get options :check-function)
                                      version (and data (secure-hash 'sha256 data))))))
             (if (eq decision 'skip)
                 (progn (setq published-version version) (finish nil))
               (when (and target-remote (not (eq version 'missing))
                          (plist-get options :require-validator)
                          (not (zr-tramp-webdav--conditions version)))
                 (signal 'file-error (list "Destination has no conditional write validator" newname)))
               (if (and backup-file (not (eq version 'missing)))
                   (backup old-data (lambda () (write-version data version)))
                 (write-version data version)))))
         (write-version (data version)
           (if target-remote (publish data version)
             (make-directory (file-name-directory newname) t)
             (let ((temporary (make-temp-file
                               (expand-file-name ".zr-webdav-" (file-name-directory newname)))))
               (unwind-protect
                   (progn
                     (zr-tramp-webdav--write-bytes data temporary)
                     (when (and options
                                (not (equal version
                                            (car (zr-tramp-webdav--local-copy-target newname)))))
                       (signal 'file-error (list "Destination changed during backup" newname)))
                     (rename-file temporary newname (or (not options) (not (eq version 'missing))))
                     (when options (setq published-version (list :sha256 (secure-hash 'sha256 data)))))
                 (when (file-exists-p temporary) (delete-file temporary))))
             (prune)))
         (write-target (data)
           (if target-remote
               (mkdir
                (file-name-directory newname)
                (lambda ()
                  (stat newname
                        (lambda (entry)
                          (when (plist-get entry :directory)
                            (signal 'file-error (list "Cannot overwrite a directory" newname)))
                          (cond
                           ((not options) (publish data nil))
                           ((not entry) (prepare data 'missing nil))
                           (t (send newname "GET"
                                    (lambda (response)
                                      (unless (= (plist-get response :status) 200)
                                        (zr-tramp-webdav--http-error response newname))
                                      (let ((bytes (plist-get response :body)))
                                        (prepare data (zr-tramp-webdav--copy-version response bytes)
                                                 bytes)))
                                    (zr-tramp-webdav--conditions entry))))))))
             (if options
                 (let ((target (zr-tramp-webdav--local-copy-target newname)))
                   (prepare data (car target) (cdr target)))
               (write-version data nil)))))
      (condition-case err
          (if source-remote
              (stat file
                    (lambda (entry)
                      (unless entry (signal 'file-missing (list "Source does not exist" file)))
                      (when (plist-get entry :directory)
                        (signal 'file-error (list "Cannot copy a directory" file)))
                      (if (and same-server (not options)) (write-target nil)
                        (send file "GET"
                              (lambda (response)
                                (unless (= (plist-get response :status) 200)
                                  (zr-tramp-webdav--http-error response file))
                                (when options
                                  (setq source-version (zr-tramp-webdav--copy-version
                                                        response (plist-get response :body))))
                                (write-target (plist-get response :body)))))))
            (write-target (zr-tramp-webdav--read-bytes file)))
        (error (finish err)))
      (lambda () (finish '(quit "WebDAV copy cancelled"))))))

(defun zr-tramp-webdav--copy-file
    (file newname &optional okay keep-time preserve-uid-gid preserve-permissions)
  "Implement `copy-file', using COPY or staging a transfer locally."
  (setq file (expand-file-name file)
        newname (zr-tramp-webdav--destination file newname))
  (when (file-directory-p file)
    (signal 'file-error (list "Cannot copy a directory with copy-file" file)))
  (let ((overwrite (zr-tramp-webdav--check-destination file newname okay)))
    (if (and (zr-tramp-webdav-file-name-p file)
             (zr-tramp-webdav-file-name-p newname) (tramp-equal-remote file newname))
        (zr-tramp-webdav--server-copy-move file newname "COPY" overwrite)
      (let ((temp (file-local-copy file)))
        (unwind-protect
            (if (zr-tramp-webdav-file-name-p newname)
                (zr-tramp-webdav--mutate
                 newname "PUT"
                 (append '(("Content-Type" . "application/octet-stream"))
                         (unless overwrite '(("If-None-Match" . "*"))))
                 (zr-tramp-webdav--read-bytes (or temp file)) (not overwrite))
              (when (and temp keep-time)
                (set-file-times temp (file-attribute-modification-time (file-attributes file))))
              (copy-file (or temp file) newname overwrite keep-time
                         preserve-uid-gid preserve-permissions))
          (when temp (delete-file temp))))))
  nil)

(defun zr-tramp-webdav--rename-file (file newname &optional okay)
  "Rename FILE to NEWNAME, honoring overwrite option OKAY."
  (setq file (expand-file-name file)
        newname (zr-tramp-webdav--destination file newname))
  (let* ((pending (and (equal file (plist-get zr-tramp-webdav--pending-move :from))
                       (equal newname (plist-get zr-tramp-webdav--pending-move :to))
                       zr-tramp-webdav--pending-move))
         (old (plist-get pending :old))
         (etag (plist-get old :etag)))
    (condition-case err
        (let* ((directory (file-directory-p file))
               (overwrite (zr-tramp-webdav--check-destination file newname okay directory)))
          (cond
           ((and (zr-tramp-webdav-file-name-p file)
                 (zr-tramp-webdav-file-name-p newname) (tramp-equal-remote file newname))
            (zr-tramp-webdav--server-copy-move
             (if directory (file-name-as-directory file) file) newname "MOVE"
             (and overwrite (not (plist-get old :missing)))
             ;; If-Match applies to the source URI.  A tagged DAV If
             ;; condition is needed to protect the destination of MOVE.
             (when (and etag (not (string-prefix-p "W/" etag)))
               (list (cons "If" (format "<%s> ([%s])"
                                       (zr-tramp-webdav--url (tramp-dissect-file-name newname))
                                       etag))))))
           (directory
            (signal 'file-error '("WebDAV cannot rename directories across servers")))
           (t (copy-file file newname overwrite t) (delete-file file)))
          (when pending
            (zr-tramp-webdav--remember newname (zr-tramp-webdav--stat newname t))
            (setq zr-tramp-webdav--pending-move nil)
            (set-buffer-modified-p nil)))
      (error
       (when pending
         (zr-tramp-webdav--remember newname old)
         (setq zr-tramp-webdav--pending-move nil)
         (set-buffer-modified-p t)
         (ignore-errors (delete-file file)))
       (signal (car err) (cdr err)))))
  nil)

(defun zr-tramp-webdav--unsupported (&rest _args)
  "Report an operation that WebDAV cannot provide."
  (signal 'file-error '("Operation is not supported by WebDAV")))

(defconst zr-tramp-webdav-file-name-handler-alist
  '((access-file . tramp-handle-access-file)
    (add-name-to-file . zr-tramp-webdav--unsupported)
    (copy-directory . tramp-handle-copy-directory)
    (copy-file . zr-tramp-webdav--copy-file)
    (delete-directory . zr-tramp-webdav--delete-directory)
    (delete-file . zr-tramp-webdav--delete-file)
    (directory-file-name . tramp-handle-directory-file-name)
    (directory-files . zr-tramp-webdav--directory-files)
    (directory-files-and-attributes . zr-tramp-webdav--directory-files-and-attributes)
    (dired-compress-file . zr-tramp-webdav--unsupported)
    (dired-uncache . tramp-handle-dired-uncache)
    (exec-path . ignore)
    (expand-file-name . zr-tramp-webdav--expand-file-name)
    (file-accessible-directory-p . tramp-handle-file-accessible-directory-p)
    (file-acl . ignore)
    (file-attributes . zr-tramp-webdav--file-attributes)
    (file-directory-p . tramp-handle-file-directory-p)
    (file-equal-p . tramp-handle-file-equal-p)
    (file-executable-p . tramp-handle-file-directory-p)
    (file-exists-p . zr-tramp-webdav--file-exists-p)
    (file-in-directory-p . tramp-handle-file-in-directory-p)
    (file-local-copy . zr-tramp-webdav--file-local-copy)
    (file-locked-p . ignore)
    (file-modes . tramp-handle-file-modes)
    (file-name-all-completions . zr-tramp-webdav--all-completions)
    (file-name-as-directory . tramp-handle-file-name-as-directory)
    (file-name-case-insensitive-p . ignore)
    (file-name-completion . tramp-handle-file-name-completion)
    (file-name-directory . tramp-handle-file-name-directory)
    (file-name-nondirectory . tramp-handle-file-name-nondirectory)
    (file-newer-than-file-p . tramp-handle-file-newer-than-file-p)
    (file-notify-add-watch . tramp-handle-file-notify-add-watch)
    (file-notify-rm-watch . ignore)
    (file-notify-valid-p . ignore)
    (file-ownership-preserved-p . ignore)
    (file-readable-p . zr-tramp-webdav--file-exists-p)
    (file-regular-p . tramp-handle-file-regular-p)
    (file-remote-p . tramp-handle-file-remote-p)
    (file-selinux-context . tramp-handle-file-selinux-context)
    (file-symlink-p . ignore)
    (file-system-info . ignore)
    (file-truename . zr-tramp-webdav--expand-file-name)
    (file-writable-p . zr-tramp-webdav--file-writable-p)
    (find-backup-file-name . tramp-handle-find-backup-file-name)
    (insert-directory . tramp-handle-insert-directory)
    (insert-file-contents . zr-tramp-webdav--insert-file-contents)
    (list-system-processes . zr-tramp-webdav--unsupported)
    (load . tramp-handle-load)
    (lock-file . ignore)
    (make-auto-save-file-name . tramp-handle-make-auto-save-file-name)
    (make-directory . zr-tramp-webdav--make-directory)
    (make-directory-internal . zr-tramp-webdav--make-directory)
    (make-lock-file-name . tramp-handle-make-lock-file-name)
    (make-nearby-temp-file . tramp-handle-make-nearby-temp-file)
    (make-process . zr-tramp-webdav--unsupported)
    (make-symbolic-link . zr-tramp-webdav--unsupported)
    (memory-info . zr-tramp-webdav--unsupported)
    (process-attributes . zr-tramp-webdav--unsupported)
    (process-file . zr-tramp-webdav--unsupported)
    (rename-file . zr-tramp-webdav--rename-file)
    (set-file-acl . ignore)
    (set-file-modes . ignore)
    (set-file-selinux-context . ignore)
    (set-file-times . ignore)
    (set-visited-file-modtime . zr-tramp-webdav--set-visited-file-modtime)
    (shell-command . zr-tramp-webdav--unsupported)
    (start-file-process . zr-tramp-webdav--unsupported)
    (substitute-in-file-name . tramp-handle-substitute-in-file-name)
    (temporary-file-directory . tramp-handle-temporary-file-directory)
    (tramp-get-home-directory . ignore)
    (tramp-get-remote-gid . ignore)
    (tramp-get-remote-groups . ignore)
    (tramp-get-remote-uid . ignore)
    (tramp-set-file-uid-gid . ignore)
    (unhandled-file-name-directory . ignore)
    (unlock-file . ignore)
    (vc-registered . ignore)
    (verify-visited-file-modtime . zr-tramp-webdav--verify-visited-file-modtime)
    (write-region . zr-tramp-webdav--write-region))
  "File operations provided by the portable WebDAV backend.")

(defun zr-tramp-webdav-file-name-handler (operation &rest args)
  "Dispatch TRAMP OPERATION with ARGS to the WebDAV implementation."
  (save-match-data
    ;; A background cache miss must unwind past the cache setters without
    ;; storing nil as "missing".  Use a private tag: TRAMP's `non-essential'
    ;; fallback forces a level-10 backtrace, even with `tramp-verbose' zero.
    (catch 'zr-tramp-webdav--non-essential
      (let* ((zr-tramp-webdav--completing
              (or zr-tramp-webdav--completing
                  (memq operation '(file-name-all-completions file-name-completion))))
             ;; Automatic completion must reuse Dired's listing even
             ;; after its usual TTL.  Refresh through an explicit read,
             ;; Dired revert, or mutation invalidation instead of typing.
             (remote-file-name-inhibit-cache
              (unless non-essential remote-file-name-inhibit-cache)))
        (if-let* ((handler (alist-get operation zr-tramp-webdav-file-name-handler-alist)))
            (apply handler args)
          (tramp-run-real-handler operation args))))))

;;;###autoload
(defun zr-tramp-webdav-clear-cache ()
  "Forget WebDAV metadata, entered credentials, and connection state."
  (interactive)
  (clrhash zr-tramp-webdav--passwords)
  (clrhash zr-tramp-webdav--connected)
  (dolist (key (hash-table-keys tramp-cache-data))
    (when (and (tramp-file-name-p key) (zr-tramp-webdav-file-name-p key))
      (remhash key tramp-cache-data))))

(dolist (method '(("webdav" 80) ("webdavs" 443)))
  (add-to-list 'tramp-methods
               `(,(car method) (tramp-default-port ,(cadr method)))))

(tramp-register-foreign-file-name-handler
 #'zr-tramp-webdav-file-name-p #'zr-tramp-webdav-file-name-handler)

(provide 'zr-tramp-webdav)
;;; zr-tramp-webdav.el ends here
