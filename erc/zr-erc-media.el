;;; zr-erc-media.el --- Share file paths and media links in ERC -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; Keywords: comm, files

;;; Commentary:

;; `zr-erc-media-insert-file' selects a file with ordinary file completion
;; and inserts its full path, including any TRAMP prefix, into the draft.
;; `zr-erc-media-directory' optionally sets the initial selection directory.
;; Enable `erc-zr-media-mode' for `yank-media' uploads through `zr-upload'.
;; Uploaded URLs and selected paths are inserted unchanged by default.
;; Customize `zr-erc-media-link-format' with a function or `format' arguments
;; to transform them before insertion.

;;; Code:

(require 'zr-erc-common)
(require 'url-parse)
(require 'yank-media)
(require 'dnd)
(require 'zr-upload)

(defgroup zr-erc-media nil
  "Share file paths and media links in ERC."
  :group 'erc :prefix "zr-erc-media-")

(defcustom zr-erc-media-directory nil
  "Initial directory for `zr-erc-media-insert-file'.
Nil uses the originating conversation's `default-directory'.  The directory
may be a TRAMP path, and selection is not restricted to files inside it.
This option supports buffer-local values in the originating ERC conversation,
including for auxiliary editors."
  :type '(choice (const :tag "Default directory" nil) directory))

(defcustom zr-erc-media-auto-send nil
  "Whether to send uploaded media links directly instead of inserting them.
Nil appends links to the conversation's draft.  Non-nil sends each link
as a literal message, preserving the draft.  Compose editors always keep
links in their draft.  This setting is captured when an upload starts."
  :type 'boolean)

(defcustom zr-erc-media-link-format nil
  "How to turn uploaded URLs and selected file paths into final ERC text.
Nil inserts the URL or full file path unchanged.  A function receives that
URL or path and the original filename, including its directory and TRAMP
prefix, and returns the text to insert.
A list supplies arguments to `format', for example (\"[](%s)\" url).
The first element is the control string; symbols `url' and `file' in the
remaining arguments are replaced by the URL or path and original filename.
Other arguments are passed literally, without evaluation.
The result must be a nonempty single line.  This option supports buffer-local
values in the source conversation, including for compose editors.  Uploads
capture it when they start."
  :type '(choice (const :tag "Unchanged" nil)
                 function
                 (cons :tag "Format arguments"
                       (string :tag "Control string")
                       (repeat :tag "Arguments"
                               (choice (const url) (const file) sexp)))))

(cl-defun zr-erc-media-format-link
    (url file &optional (template zr-erc-media-link-format))
  "Format media URL and original FILE into final ERC text using TEMPLATE.
URL may also be a full file path.  Omitted TEMPLATE uses
`zr-erc-media-link-format'; explicit nil preserves URL unchanged.
Require a nonempty single-line input and result."
  (unless (and (stringp url) (not (string-blank-p url))
               (not (string-match-p "[\0\r\n]" url)))
    (error "Invalid media URL or file path: %S" url))
  (let ((text (cond
               ((null template) url)
               ((functionp template) (funcall template url file))
               ((and (consp template) (stringp (car template)))
                (apply #'format (car template)
                       (mapcar (lambda (argument)
                                 (pcase argument
                                   ('url url)
                                   ('file file)
                                   (_ argument)))
                               (cdr template))))
               (t (error "Invalid media link format: %S" template)))))
    (unless (and (stringp text) (not (string-blank-p text))
                 (not (string-match-p "[\0\r\n]" text)))
      (error "Media link format must produce a nonempty single line"))
    text))

(cl-defstruct zr-erc-media--job
  buffer conversation position target connection file format auto-send upload done)

(defvar-local zr-erc-media--jobs nil)
(defvar-local zr-erc-media--yank-state nil)
(defconst zr-erc-media--file-types
  '(text/uri-list x-special/gnome-copied-files
    x-special/KDE-copied-files x-special/mate-copied-files))

(defun zr-erc-media--directory (source)
  "Return SOURCE's initial file selection directory, or signal a user error."
  (unless source (user-error "File insertion requires an ERC conversation"))
  (with-current-buffer source
    (file-name-as-directory
     (expand-file-name (or zr-erc-media-directory default-directory)))))

(defun zr-erc-media--input-start (source)
  "Return the input start associated with SOURCE in the current buffer."
  (if (eq source (current-buffer))
      (and (markerp erc-input-marker)
           (eq (marker-buffer erc-input-marker) (current-buffer))
           (marker-position erc-input-marker))
    (point-min)))

;;;###autoload
(defun zr-erc-media-insert-file (file)
  "Select FILE and insert its full path into the draft.
FILE must be a regular file.  File selection uses ordinary Emacs completion,
including TRAMP, starting at `zr-erc-media-directory' or the conversation's
`default-directory'.  No file data is read.
`zr-erc-media-link-format' can transform the path before insertion."
  (interactive
   (let ((directory (zr-erc-media--directory (zr-erc-input-conversation))))
     (list (read-file-name "Media file: " directory nil t nil #'file-regular-p))))
  (let* ((source (zr-erc-input-conversation))
         (file (expand-file-name file (zr-erc-media--directory source)))
         (start (zr-erc-media--input-start source))
         text)
    (unless start (user-error "ERC input area is unavailable"))
    (unless (file-regular-p file)
      (user-error "Media insertion requires a regular file: %s" file))
    (setq text (zr-erc-media-format-link
                file file (buffer-local-value 'zr-erc-media-link-format source)))
    (when (< (point) start) (goto-char (point-max)))
    (when (and (> (point) start)
               (not (memq (char-before) '(?\s ?\t ?\n ?\r))))
      (insert " "))
    (insert text)
    (when (and (char-after) (not (memq (char-after) '(?\s ?\t ?\n ?\r))))
      (insert " "))
    text))

(defun zr-erc-media--check ()
  "Require input associated with a connected ERC conversation."
  (unless (when-let* ((source (zr-erc-input-conversation)))
            (with-current-buffer source
              (and (erc-server-process-alive) (erc-default-target))))
    (user-error "Upload requires a connected ERC conversation")))

(defun zr-erc-media--cleanup (job)
  "Cancel JOB and release its draft integration exactly once."
  (unless (zr-erc-media--job-done job)
    (setf (zr-erc-media--job-done job) t)
    (unwind-protect
        (when-let* ((upload (zr-erc-media--job-upload job)))
          (zr-upload-cancel upload))
      (when (markerp (zr-erc-media--job-position job))
        (set-marker (zr-erc-media--job-position job) nil))
      (when (buffer-live-p (zr-erc-media--job-buffer job))
        (with-current-buffer (zr-erc-media--job-buffer job)
          (setq zr-erc-media--jobs (delq job zr-erc-media--jobs))
          (unless zr-erc-media--jobs
            (remove-hook 'kill-buffer-hook #'zr-erc-media-cancel t)))))))

(defun zr-erc-media--check-origin (job)
  "Require JOB's original conversation and connection to remain available."
  (unless (buffer-live-p (zr-erc-media--job-buffer job))
    (error "Originating conversation was closed"))
  (with-current-buffer (zr-erc-media--job-buffer job)
    (zr-erc-media--check)
    (unless (eq (zr-erc-input-conversation) (zr-erc-media--job-conversation job))
      (error "Originating conversation changed")))
  (with-current-buffer (zr-erc-media--job-conversation job)
    (unless (and (eq erc-server-process (zr-erc-media--job-connection job))
                 (equal (erc-default-target) (zr-erc-media--job-target job)))
      (error "Originating connection or target changed"))))

(defun zr-erc-media--complete (job url reason)
  "Insert or send JOB's URL, or report failure REASON, and release JOB."
  (unless (zr-erc-media--job-done job)
    (unwind-protect
        (condition-case err
            (progn
              (when reason (error "%s" reason))
              (zr-erc-media--check-origin job)
              (with-current-buffer (zr-erc-media--job-buffer job)
                (let ((text (zr-erc-media-format-link
                             url (zr-erc-media--job-file job)
                             (zr-erc-media--job-format job)))
                      (erc-command-regexp "\\`\\b\\B")
                      (inhibit-read-only t))
                  (save-excursion
                    (save-restriction
                      (widen)
                      (if (zr-erc-media--job-auto-send job)
                          (unless (erc-send-input text)
                            (error "ERC did not send the upload link"))
                        (let* ((position (zr-erc-media--job-position job))
                               (start (if position (point-min) erc-input-marker)))
                          (unless (and (markerp (or position start))
                                       (eq (marker-buffer (or position start))
                                           (current-buffer)))
                            (error "ERC input area is unavailable"))
                          (goto-char (or position (point-max)))
                          (when (and (> (point) start)
                                     (not (memq (char-before) '(?\s ?\t ?\n ?\r))))
                            (insert " "))
                          (insert text)
                          (when (and position (char-after)
                                     (not (memq (char-after) '(?\s ?\t ?\n ?\r))))
                            (insert " ")))))))))
          (error (message "ERC media failed: %s%s"
                          (error-message-string err)
                          (if (and (stringp url) (string-match-p "\\`https?://" url))
                              (format " (uploaded URL: %s)" url) ""))))
      (zr-erc-media--cleanup job))))

(defun zr-erc-media--start-upload (file &optional backend temporary)
  "Upload FILE through BACKEND and deliver it to this conversation.
TEMPORARY transfers ownership of FILE to `zr-upload'."
  (let* ((source (zr-erc-input-conversation))
         (job (make-zr-erc-media--job
               :buffer (current-buffer) :conversation source :file file
               :position (and source (not (eq source (current-buffer))) (copy-marker (point) t))
               :target (and source (with-current-buffer source (erc-default-target)))
               :connection (and source (buffer-local-value 'erc-server-process source))
               :format (if source (buffer-local-value 'zr-erc-media-link-format source)
                         zr-erc-media-link-format)
               :auto-send (and (eq source (current-buffer)) zr-erc-media-auto-send))))
    (condition-case err
        (progn
          (zr-erc-media--check)
          (push job zr-erc-media--jobs)
          (add-hook 'kill-buffer-hook #'zr-erc-media-cancel nil t)
          (let ((upload
                 (with-current-buffer source
                   (zr-upload-file file :backend backend :temporary temporary
                                   :callback (apply-partially #'zr-erc-media--complete job)))))
            (setf (zr-erc-media--job-upload job) upload)
            ;; Buffer teardown can run inside a backend before it returns.
            (when (zr-erc-media--job-done job) (zr-upload-cancel upload))))
      (error
       (zr-erc-media--cleanup job)
       (when (and temporary (file-exists-p file)) (delete-file file))
       (signal (car err) (cdr err))))
    job))

;;;###autoload
(defun zr-erc-media-upload-file (file &optional backend)
  "Upload local FILE and insert its formatted URL into the ERC draft.
`zr-erc-media-auto-send' sends directly instead, preserving draft input.
With a prefix argument, select BACKEND from `zr-upload-backends'."
  (interactive
   (progn
     (zr-erc-media--check)
     (list (read-file-name "Upload file: " nil nil t)
           (when current-prefix-arg
             (intern (completing-read "Upload backend: "
                                      (buffer-local-value 'zr-upload-backends
                                                          (zr-erc-input-conversation))
                                      nil t))))))
  (zr-erc-media--start-upload (expand-file-name file) backend))

;;;###autoload
(defun zr-erc-media-cancel ()
  "Cancel all pending media uploads in the current input buffer."
  (interactive)
  (mapc #'zr-erc-media--cleanup (copy-sequence zr-erc-media--jobs)))

(defun zr-erc-media--yank (type data)
  "Upload clipboard DATA of MIME TYPE."
  (zr-erc-media--check)
  (if (memq type zr-erc-media--file-types)
      (let ((files
             (delete-dups
              (cl-loop for uri in (split-string data "[\0\r\n]" t)
                       for line = (string-trim uri)
                       unless (or (member line '("copy" "cut" ""))
                                  (string-prefix-p "#" line))
                       collect
                       (let* ((url (url-generic-parse-url line))
                              (host (url-host url))
                              (file (and (equal (url-type url) "file")
                                         (member host '(nil "" "localhost"))
                                         (dnd-get-local-file-name
                                          (concat "file:" (url-filename url))))))
                         (unless (and file (file-name-absolute-p file))
                           (user-error "Clipboard item is not a local file: %s" line))
                         (zr-upload--check-file file)
                         file)))))
        (unless files (user-error "No files in clipboard"))
        (mapc #'zr-erc-media-upload-file files))
    (let* ((extension (mailcap-mime-type-to-extension type))
           (file (make-temp-file "erc-upload-" nil
                                 (concat "." (symbol-name extension)))))
      (condition-case err
          (let ((coding-system-for-write 'no-conversion))
            (write-region data nil file nil 'silent))
        (error (delete-file file) (signal (car err) (cdr err))))
      (zr-erc-media--start-upload file nil t))))

(defun zr-erc-media--install ()
  "Register clipboard handlers in the current ERC buffer."
  (when (and (zr-erc-input-conversation) (not zr-erc-media--yank-state))
    (setq zr-erc-media--yank-state
          (mapcar (lambda (variable)
                    (list variable (local-variable-p variable) (symbol-value variable)))
                  '(yank-media--registered-handlers yank-media-preferred-types)))
    (setq-local yank-media--registered-handlers
                (copy-alist yank-media--registered-handlers))
    (setq-local yank-media-preferred-types
                (append yank-media-preferred-types zr-erc-media--file-types))
    (yank-media-handler (cons "\\`image/" zr-erc-media--file-types)
                        #'zr-erc-media--yank)))

(defun zr-erc-media--uninstall ()
  "Restore clipboard settings and cancel uploads in the current buffer."
  (zr-erc-media-cancel)
  (pcase-dolist (`(,variable ,local ,value) zr-erc-media--yank-state)
    (if local (set variable value) (kill-local-variable variable)))
  (setq zr-erc-media--yank-state nil))

;;;###autoload (autoload 'erc-zr-media-mode "zr-erc-media" nil t)
(define-erc-module zr-media nil
  "Upload clipboard media and format their links."
  ((add-hook 'erc-mode-hook #'zr-erc-media--install)
   (erc-buffer-list #'zr-erc-media--install))
  ((remove-hook 'erc-mode-hook #'zr-erc-media--install)
   (erc-buffer-list #'zr-erc-media--uninstall)))

(provide 'zr-erc-media)
;;; zr-erc-media.el ends here
