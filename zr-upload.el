;;; zr-upload.el --- Upload files and return shareable URLs -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; Keywords: comm, files

;;; Commentary:

;; `zr-upload-file' uploads a local file asynchronously and returns a job.
;; Use :callback to receive (URL ERROR), or omit it to copy the URL to the
;; kill ring.  :backend selects a service; otherwise MIME rules select a
;; fallback order.  `zr-upload-cancel' stops the whole job.  :temporary takes
;; ownership of a disposable input file and removes it on every terminal path.
;; This library works independently of ERC and does not insert buffer text.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'mailcap)
(require 'image)
(require 'url-parse)
(require 'zr-http)

(defgroup zr-upload nil
  "Upload files and return shareable URLs."
  :group 'comm :prefix "zr-upload-")

(defcustom zr-upload-backends
  '((litterbox . zr-upload-litterbox)
    (tempfile . zr-upload-tempfile)
    (tmp0 . zr-upload-tmp0)
    (beacon . zr-upload-beacon))
  "Alist of backend names and upload functions.
Each function receives a local FILE and a CALLBACK, and returns a
function of no arguments that cancels the upload and releases resources.
Call CALLBACK with (URL nil) on success, or (nil ERROR-STRING) on failure.
URL must accept GET and return file content directly, without an
intermediate page.  Binary files may trigger a browser download.
The callback may run synchronously.  Backend functions run in the
originating buffer, so they can use buffer-local configuration."
  :type '(alist :key-type symbol :value-type function))

(defcustom zr-upload-backend-rules
  '((".*" litterbox tempfile tmp0 beacon))
  "Alist of MIME type regexps and backend orders.
The first matching rule selects backend names from `zr-upload-backends'.
Each backend is tried once, stopping at the first valid URL.  Errors,
timeouts and invalid responses advance to the next backend.  For example:
  ((\"\\\\`image/\" litterbox tempfile tmp0 beacon)
   (\"\\\\`application/zip\\\\'\" tempfile litterbox tmp0 beacon)
   (\".*\" litterbox tempfile tmp0 beacon))
Use a final \".*\" rule to handle all remaining file types.  An upload
without a matching rule fails before contacting any backend.
Image MIME types are detected from content; other types use the filename.
The :backend argument to `zr-upload-file' overrides these rules."
  :type '(alist :key-type regexp :value-type (repeat symbol)))

(defcustom zr-upload-expiry-hours 1
  "Minimum retention time in hours for uploaded files.
Backends round up to their shortest supported duration.  A backend that
cannot meet this duration fails, allowing the next backend to be tried.
Beacon's anonymous uploads always last 24 hours."
  :type 'number)

(defcustom zr-upload-http-options '(:timeout 120)
  "HTTP options overriding `zr-http-default-options' for uploads."
  :type 'sexp)

(defun zr-upload--expiry (durations)
  "Choose a value from ascending DURATIONS meeting the requested lifetime.
DURATIONS is an alist of hours and API values."
  (if-let* ((duration (cl-find-if
                      (lambda (entry)
                        (>= (car entry) zr-upload-expiry-hours))
                      durations)))
      (cdr duration)
    (error "Retention of %s hours is unsupported (maximum %s)"
           zr-upload-expiry-hours (caar (last durations)))))

(defun zr-upload--json (text)
  "Parse a successful upload response from JSON TEXT."
  (let ((data (json-parse-string text :object-type 'alist :array-type 'list
                                 :null-object nil :false-object nil)))
    (unless (eq (alist-get 'success data) t)
      (error "%s" (or (alist-get 'error data) (alist-get 'message data)
                       "Upload rejected")))
    data))

(defun zr-upload--image-type (file)
  "Return the image type detected from FILE's header, or nil."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 8192)
    (image-type-from-data (buffer-string))))

(defun zr-upload--preview-file-p (file)
  "Whether FILE supports an inline image URL on TempFile and tmp0."
  (memq (zr-upload--image-type file) '(png jpeg gif webp svg)))

(defun zr-upload--order-for-file (file)
  "Choose FILE's backend order using `zr-upload-backend-rules'."
  (let ((mime (or (cdr (assq (zr-upload--image-type file)
                            '((png . "image/png") (jpeg . "image/jpeg")
                              (gif . "image/gif") (webp . "image/webp")
                              (svg . "image/svg+xml"))))
                 (mailcap-file-name-to-mime-type file)
                 "application/octet-stream")))
    (if-let* ((rule (cl-find-if (lambda (entry) (string-match-p (car entry) mime))
                               zr-upload-backend-rules)))
        (cdr rule)
      (user-error "No upload backend rule matches MIME type: %s" mime))))

(defun zr-upload--file-id (id)
  "Validate and return the uploaded file ID."
  (unless (and (stringp id) (string-match-p "\\`[A-Za-z0-9]+\\'" id))
    (error "Upload response did not return a file ID"))
  id)

(defun zr-upload--file-url (base id endpoint)
  "Build a direct file URL from BASE, file ID and ENDPOINT."
  (concat base (zr-upload--file-id id) "/" endpoint))

(cl-defun zr-upload--request (url callback &key form body headers parser)
  "Request URL, returning a cancellation function.
Send multipart FORM or JSON BODY with optional HEADERS.  PARSER extracts
a value from the response text; nil uses the trimmed text."
  (let ((request
         (apply
          #'zr-http-request
          url :options zr-upload-http-options :form form :body body
          :callback
          (lambda (response error)
            (let (link reason)
              (condition-case err
                  (cond
                   (error (setq reason error))
                   ((not (<= 200 (plist-get response :status) 299))
                    (setq reason (format "HTTP %s" (plist-get response :status))))
                   (t
                    (let ((text (decode-coding-string (plist-get response :body) 'utf-8)))
                      (setq link (if parser (funcall parser text) (string-trim text))))))
                (error (setq reason (error-message-string err))))
              (funcall callback link reason)))
          (when headers (list :headers headers)))))
    (lambda () (zr-http-cancel request))))

(defun zr-upload-litterbox (file callback)
  "Upload local FILE to Litterbox, returning a cancellation function."
  (zr-upload--request
   "https://litterbox.catbox.moe/resources/internals/api.php"
   callback :form
   (list '("reqtype" . "fileupload")
         (cons "time" (zr-upload--expiry
                       '((1 . "1h") (12 . "12h") (24 . "24h") (72 . "72h"))))
         (cons "fileToUpload" (list :file file)))))

(defun zr-upload-beacon (file callback)
  "Upload local FILE to Beacon, returning a cancellation function.
The anonymous single-request API accepts up to 4 MB and retains files
for 24 hours."
  (zr-upload--expiry '((24)))
  (zr-upload--request
   "https://beacon.host/v1/upload"
   callback :form (list (cons "file" (list :file file)))))

(defun zr-upload-tempfile (file callback)
  "Upload local FILE to TempFile, returning a cancellation function.
Use an inline URL for supported images and a GET download URL otherwise."
  (let ((endpoint (if (zr-upload--preview-file-p file) "preview" "download")))
    (zr-upload--request
     "https://tempfile.org/api/upload/local" callback
     :form (list (cons "files" (list :file file))
                 (cons "expiryHours" (zr-upload--expiry
                                      '((1 . "1") (6 . "6") (24 . "24") (48 . "48")))))
     :parser
     (lambda (text)
       (zr-upload--file-url
        "https://tempfile.org/"
        (alist-get 'id (car (alist-get 'files (zr-upload--json text)))) endpoint)))))

(defun zr-upload--tmp0-signed (form ttl callback)
  "Upload FORM to tmp0 and return a signed GET link with lifetime TTL.
Return a cancellation function covering both HTTP requests."
  (let ((http-defaults (if (functionp zr-http-default-options)
                           zr-http-default-options
                         (copy-tree zr-http-default-options)))
        (http-options (copy-tree zr-upload-http-options))
        cancel cancelled)
    (cl-labels
        ((request
          (url done &rest arguments)
          (let ((zr-http-default-options http-defaults)
                (zr-upload-http-options http-options)
                finished)
            (let ((stop
                   (apply
                    #'zr-upload--request url
                    (lambda (value reason)
                      (unless (or finished cancelled)
                        (setq finished t)
                        (when cancel
                          (let ((old cancel))
                            (setq cancel nil)
                            (funcall old)))
                        (funcall done value reason)))
                    arguments)))
              (if (or finished cancelled)
                  (funcall stop)
                (setq cancel stop))))))
      (request
       "https://tmp0.cc/api/v1/upload"
       (lambda (id reason)
         (if reason
             (funcall callback nil reason)
           (condition-case err
               (request
                "https://tmp0.cc/api/v1/signed/generate" callback
                :headers '(("Content-Type" . "application/json"))
                :body (encode-coding-string
                       (json-serialize `(:fileId ,id :ttl ,ttl
                                         :oneTimeUse :false :ipBinding :false))
                       'utf-8 t)
                :parser (lambda (text)
                          (alist-get 'signedUrl
                                     (json-parse-string text :object-type 'alist))))
             (error (funcall callback nil (error-message-string err))))))
       :form form
       :parser (lambda (text)
                 (zr-upload--file-id (alist-get 'fileId (zr-upload--json text))))))
    (lambda ()
      (setq cancelled t)
      (when cancel
        (let ((old cancel))
          (setq cancel nil)
          (funcall old))))))

(defun zr-upload-tmp0 (file callback)
  "Upload local FILE to tmp0, returning a cancellation function.
Use an inline URL for supported images, or a signed GET link valid for
`zr-upload-expiry-hours' otherwise.  Signed links last at most 7 days."
  (let* ((preview (zr-upload--preview-file-p file))
         (ttl (ceiling (* zr-upload-expiry-hours 3600)))
         (form (list (cons "file" (list :file file))
                     (cons "expires" (zr-upload--expiry
                                      '((1 . "1h") (6 . "6h") (12 . "12h") (24 . "1d")
                                        (72 . "3d") (168 . "7d") (336 . "14d") (720 . "30d")))))))
    (if preview
        (zr-upload--request
         "https://tmp0.cc/api/v1/upload" callback :form form
         :parser (lambda (text)
                   (zr-upload--file-url
                    "https://tmp0.cc/api/file/" (alist-get 'fileId (zr-upload--json text))
                    "preview")))
      (when (> ttl 604800)
        (error "Signed GET links support at most 168 hours"))
      (zr-upload--tmp0-signed form ttl callback))))

(cl-defstruct (zr-upload-job (:constructor zr-upload--make-job))
  "An upload's configuration, resources and final result."
  file temporary callback buffer backends errors expiry-hours http-defaults
  http-options cancel done url error)

(defun zr-upload-url-p (url)
  "Whether URL is an HTTP(S) file link suitable for sharing."
  (ignore-errors
    (and (stringp url)
         (string-match-p "\\`https?://[^[:space:][:cntrl:]]+\\'" url)
         (when-let* ((host (url-host (url-generic-parse-url url))))
           (not (string-empty-p host))))))

(defun zr-upload--check-file (file)
  "Require FILE to be a readable local regular file."
  (unless (and (stringp file) (not (file-remote-p file))
               (file-regular-p file) (file-readable-p file))
    (user-error "Upload requires a readable local file: %s" file)))

(defun zr-upload--cancel-request (job)
  "Release JOB's current backend, clearing its cancellation function first."
  (when-let* ((cancel (zr-upload-job-cancel job)))
    (setf (zr-upload-job-cancel job) nil)
    (funcall cancel)))

(defun zr-upload--release (job)
  "Release JOB's backend and owned file."
  (unwind-protect
      (zr-upload--cancel-request job)
    (when (zr-upload-job-temporary job)
      (setf (zr-upload-job-temporary job) nil)
      (delete-file (zr-upload-job-file job)))))

(defun zr-upload--call (job function)
  "Call FUNCTION in JOB's origin when live, using its captured options."
  (with-temp-buffer
    (with-current-buffer (if (buffer-live-p (zr-upload-job-buffer job))
                             (zr-upload-job-buffer job) (current-buffer))
      (let ((zr-upload-expiry-hours (zr-upload-job-expiry-hours job))
            (zr-upload-http-options (zr-upload-job-http-options job))
            (zr-http-default-options (zr-upload-job-http-defaults job)))
        (funcall function)))))

(defun zr-upload--complete (job url reason)
  "Finish JOB exactly once with URL or failure REASON, then notify its caller."
  (unless (zr-upload-job-done job)
    (setf (zr-upload-job-done job) t
          (zr-upload-job-url job) url
          (zr-upload-job-error job) reason)
    (unwind-protect
        (zr-upload--release job)
      (condition-case err
          (zr-upload--call job
                           (lambda () (funcall (zr-upload-job-callback job) url reason)))
        (error (message "Upload callback failed: %s%s" (error-message-string err)
                        (if url (format " (uploaded URL: %s)" url) "")))))))

(defun zr-upload--next (job)
  "Try JOB's next backend, reporting all failures when none remain."
  (unless (zr-upload-job-done job)
    (condition-case err
        (if-let* ((backend (pop (zr-upload-job-backends job))))
            (zr-upload--call
             job
             (lambda ()
               (let (finished)
                 (message "Uploading %s via %s…"
                          (file-name-nondirectory (zr-upload-job-file job)) (car backend))
                 (cl-labels
                     ((complete
                       (url reason)
                       (unless (or finished (zr-upload-job-done job))
                         (setq finished t)
                         (unless (or reason (zr-upload-url-p url))
                           (setq reason (format "Backend did not return an HTTP(S) URL: %s" url)))
                         (zr-upload--cancel-request job)
                         (if reason
                             (progn
                               (push (format "%s: %s" (car backend) reason)
                                     (zr-upload-job-errors job))
                               (zr-upload--next job))
                           (zr-upload--complete job url nil)))))
                   (let ((cancel
                          (condition-case err
                              (funcall (cdr backend) (zr-upload-job-file job) #'complete)
                            (error (complete nil (error-message-string err)) nil))))
                     ;; A synchronous callback may already have started another
                     ;; backend.  Keep that backend's cancellation handle.
                     (if (or finished (zr-upload-job-done job))
                         (when cancel (funcall cancel))
                       (setf (zr-upload-job-cancel job) cancel)))))))
          (zr-upload--complete
           job nil (string-join (reverse (zr-upload-job-errors job)) "; ")))
      (error (zr-upload--complete job nil (error-message-string err))))))

(defun zr-upload--report (url reason)
  "Copy uploaded URL to the kill ring, or report failure REASON."
  (if reason
      (message "Upload failed: %s" reason)
    (kill-new url)
    (message "Uploaded and copied: %s" url)))

;;;###autoload
(cl-defun zr-upload-file (file &key callback backend temporary)
  "Upload local FILE asynchronously and return a `zr-upload-job'.
CALLBACK receives (URL nil) on success or (nil ERROR-STRING) on failure
or cancellation, exactly once.  It may run before this function returns.
Without CALLBACK, copy successful URLs to the kill ring and report errors.
BACKEND overrides `zr-upload-backend-rules'; otherwise each selected backend
is tried once until a valid URL is returned.  With an interactive prefix,
prompt for BACKEND.  Temporary input files are useful outside any editor:
TEMPORARY takes ownership of FILE, deleting it on completion, cancellation
or startup errors.  Other input files are kept.
Capture backend functions, retention and HTTP options at startup.  Backends
and callbacks run in the originating buffer while it is live.  Uploads
continue if it is closed; a temporary buffer is used in that case.
Invalid files or configuration signal an error before contacting a backend."
  (interactive
   (list (read-file-name "Upload file: " nil nil t)
         :backend (when current-prefix-arg
                    (intern (completing-read "Upload backend: " zr-upload-backends nil t)))))
  (let ((job (zr-upload--make-job
              :file file :temporary temporary :callback (or callback #'zr-upload--report)
              :buffer (current-buffer) :expiry-hours zr-upload-expiry-hours
              :http-defaults (if (functionp zr-http-default-options) zr-http-default-options
                               (copy-tree zr-http-default-options))
              :http-options (copy-tree zr-upload-http-options))))
    (condition-case err
        (progn
          (zr-upload--check-file file)
          (setf (zr-upload-job-file job) (expand-file-name file))
          (unless (functionp (zr-upload-job-callback job))
            (user-error "Upload callback must be a function"))
          (unless (and (numberp zr-upload-expiry-hours) (> zr-upload-expiry-hours 0))
            (user-error "Upload expiry must be a positive number of hours"))
          (let ((order (if backend (list backend)
                         (zr-upload--order-for-file (zr-upload-job-file job)))))
            (unless (and order (proper-list-p order) (cl-every #'symbolp order))
              (user-error "Upload backend order must be a nonempty list of names"))
            (setf (zr-upload-job-backends job)
                  (mapcar
                   (lambda (name)
                     (let ((function (alist-get name zr-upload-backends)))
                       (unless (functionp function)
                         (user-error "Unknown upload backend: %s" name))
                       (cons name function)))
                   (delete-dups (copy-sequence order)))))
          (zr-upload--next job))
      (error
       (setf (zr-upload-job-done job) t)
       (zr-upload--release job)
       (signal (car err) (cdr err))))
    job))

;;;###autoload
(defun zr-upload-cancel (job)
  "Cancel upload JOB and notify its callback once.  Finished jobs are unchanged."
  (zr-upload--complete job nil "Upload cancelled"))

(provide 'zr-upload)
;;; zr-upload.el ends here
