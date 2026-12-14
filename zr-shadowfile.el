;;; zr-shadowfile.el --- Copy files and directory trees through TRAMP -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "31.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Configure `zr-shadowfile-rules' and enable `zr-shadowfile-mode'.
;; Source paths ending in a directory separator preserve relative paths.
;; Other sources map one file to a destination filename.  Local paths,
;; including Windows drive letters and UNC paths, use the usual Emacs file
;; APIs; remote paths use TRAMP.
;;
;; `:include' matches relative file paths.  `:exclude' matches relative
;; paths and their ancestor directories, so excluding a directory also
;; excludes files subsequently saved below it.  Scans skip symbolic links.
;; `:project-only t' restricts a rule to files returned by `project-files'.
;; Project-only scans use that list directly instead of walking the project tree.
;;
;; `zr-shadowfile-queue-directory' queues new and changed files by comparing
;; source modification times and sizes with successful copies.  A prefix
;; argument forces a full scan.  `zr-shadowfile-queue-file' forces one file,
;; optionally with a one-off target.  Rules with `:queue-on-enable t' also
;; scan their sources when the mode is enabled; this is off by default.
;; Successful Emacs saves queue new and changed files.
;; `zr-shadowfile-copy-files' (C-x 4 s)
;; copies the saved disk bytes and creates destination parent directories.
;; Copies are synchronous by default.  A rule's `:async t' enables background
;; WebDAV transfers; a nonnegative number also copies automatically that many
;; seconds after the last successful save.  Zero schedules an immediate copy.
;; Use `zr-shadowfile-wait' to wait for a batch; exiting flushes delayed copies
;; with a time limit and asks before leaving unsuccessful copies pending.
;; Pending tasks and successful versions persist through `multisession'.
;; Tasks whose source no longer exists are discarded when copying.
;;
;; Pending copies retain their resolved source and destination even when
;; rules change.  Use `zr-shadowfile-cancel' to discard old tasks.  Copying
;; overwrites destinations, without merging changes or propagating deletions.
;; Rules with `:conflict ask' protect externally changed destinations;
;; `:backup (:dir "_backup" :limit 10 :within "1w")' saves their old bytes.
;; Backup count and age policies retain their union, separately per file.
;; `:encrypt ("KEY-ID")' encrypts copies for GPG recipients; `:encrypt t'
;; uses a passphrase.  Directory copies append .gpg to destination filenames.
;; Loading this library does not enable copying or alter built-in shadowfile.

;;; Code:

(require 'cl-lib)
(require 'epg)
(require 'multisession)
(require 'project)

(declare-function zr-tramp-webdav-copy-file-async "zr-tramp-webdav")

(defgroup zr-shadowfile nil
  "Copy files and directory trees through TRAMP."
  :group 'files)

(defcustom zr-shadowfile-rules nil
  "One-way file and directory copy rules.
Each rule is a plist with :source and :destination paths.  A source ending
in a directory separator denotes a directory, preserving relative paths;
otherwise it maps one source file to an exact destination filename, which
may have a different name.  Sources need not exist when configuring rules.
Relative paths use the local home directory as their base; remote names
use TRAMP syntax.
Matching follows the source filesystem's case rules.

:async nil (the default) copies synchronously on explicit requests.
:async t uses background local/WebDAV copies on explicit requests.
:async SECONDS, a nonnegative number, also copies automatically after a
successful save, restarting the delay after each save; zero starts without
delay.  Automatic copies need no per-file confirmation.  Explicit copying
and exit copying bypass the delay.  Other transports remain synchronous.
Manually queuing existing files does not start automatic copies.

:encrypt nil (the default) copies saved bytes without encryption.
:encrypt (\"KEY-ID\" ...) encrypts with GPG for the specified public keys.
Each identifier must match exactly one key; fingerprints are recommended.
:encrypt t uses symmetric GPG encryption, obtaining a passphrase from
`zr-shadowfile-passphrase-function' or prompting on manual copies.
Automatic copies never prompt for a passphrase.  Directory rules append
.gpg to each target filename; file rules use the exact destination path.
Encryption reads saved disk bytes, leaving the source unchanged.  Local
sources support background WebDAV uploads; encrypted remote sources use
synchronous reads.  Encryption itself is synchronous.  Backups preserve
the old destination bytes, including ciphertext, without reencrypting them.
Changing recipients queues an unchanged source on the next scan.

:conflict overwrite (the default) allows replacing changed destinations.
:conflict ask checks against this machine's last successful destination
version.  Manual copies ask before replacing an externally changed or
previously unknown destination; automatic copies leave conflicts pending.
Ordinary copy confirmation settings never bypass conflict confirmation.

:backup is nil or a plist with :dir and at least one of :limit and :within.
Before replacing a destination, save its old bytes below :dir.  Relative
directories are based on a directory rule's destination root, or a file
rule's destination parent.  Preserve relative target paths as directories:
note.org uses _backup/note.org/TIMESTAMP.org, and notes/1.org uses
_backup/notes/1.org/TIMESTAMP.org.  Timestamps use UTC and microseconds.
Absolute names use the usual Emacs file syntax, including TRAMP.
:limit is a positive
number of versions; :within is a positive duration such as \"1w\" (units:
s, m, h, d, w).  With both, keep the union of the newest :limit versions
and versions created within :within.  Retention is per destination file.
Backup failure prevents replacement; pruning follows successful copying.

:queue-on-enable t scans this rule's source when the mode is enabled,
queuing new and changed files without starting automatic copies.  The
default nil only restores pending tasks.  Unavailable sources are reported
and skipped without preventing activation.  Remote scans may connect.

:project-only t restricts a rule to source files returned by `project-files'.
For Git projects this includes tracked files and, by default, untracked
files that are not ignored.  The list follows project.el settings such as
`project-vc-include-untracked' and `project-vc-ignores'.  Files outside a
recognized project do not qualify.  The default nil leaves project membership
unrestricted.
Project membership is checked when queuing, including after saves.
Scans outside a project discover projects below the requested directory.
Use project file lists directly when all applicable rules are project-only.

:include matches a file's relative path.  :exclude matches that path and
each ancestor directory, without trailing slashes.  Excluded directories
are pruned unless another rule needs their contents.  Saving a file below
an excluded directory does not queue a copy under that rule.
For file rules, :include and :exclude match the source basename.
Directory destinations are treated as directories and must be outside
their source; file destinations must be different from their source and
must not end in a directory separator.

Pending tasks retain their paths and copy policies until queued again.
Another save or queue request uses the matching rule's current policies."
  :type '(repeat (plist :options
                       ((:source file) (:destination file)
                        (:async (choice (const nil) (const t) number))
                        (:encrypt (choice (const nil) (const t) (repeat string)))
                        (:conflict (choice (const overwrite) (const ask)))
                        (:backup (choice (const nil)
                                         (plist :options ((:dir directory)
                                                          (:limit integer)
                                                          (:within string)))))
                        (:queue-on-enable boolean)
                        (:project-only boolean)
                        (:include (choice (const nil) regexp))
                        (:exclude (choice (const nil) regexp)))))
  :group 'zr-shadowfile)

(defcustom zr-shadowfile-passphrase-function nil
  "Function returning a passphrase for symmetric copies, or nil to prompt.
Called with the source and destination filenames.  Return a nonempty string;
the function must not prompt, so it also works for automatic copying.
For example, retrieve a secret from `auth-source'.  Passphrases are never
stored in copy rules or persisted state.  When nil, manual copies prompt
with confirmation, and automatic copies remain pending."
  :type '(choice (const nil) function)
  :group 'zr-shadowfile)

(defcustom zr-shadowfile-persist-state t
  "Whether pending tasks and successful copy versions persist across sessions.
Storage follows `multisession-storage' and `multisession-directory', using
a separate key for this machine, ignoring hostname case on Windows.
Only one Emacs may write this state at a time.  Without an init file,
multisession keeps values in memory.
Changes take effect when the mode is reenabled."
  :type 'boolean
  :group 'zr-shadowfile)

(defcustom zr-shadowfile-noquery nil
  "Whether to skip ordinary copy confirmation.
This does not bypass a rule's :conflict ask protection."
  :type 'boolean
  :group 'zr-shadowfile)

(defcustom zr-shadowfile-copy-on-exit t
  "Whether to offer and wait for pending copies when exiting Emacs.
If copies remain, ask before exiting.  When nil, stop any active batch and
preserve its pending tasks without starting new copies."
  :type 'boolean
  :group 'zr-shadowfile)

(defcustom zr-shadowfile-exit-timeout 60
  "Maximum seconds spent waiting for background copies before an exit query.
Unfinished copies remain pending.  This does not limit time spent answering
questions.  HTTP requests also honor the WebDAV transport's own timeout."
  :type 'number
  :group 'zr-shadowfile)

(defvar zr-shadowfile-mode)
(defvar zr-shadowfile--active nil)
(defvar zr-shadowfile--state nil)
(defvar zr-shadowfile--state-directory nil)
(defvar zr-shadowfile--state-lock-file nil)
(defvar zr-shadowfile--state-system-name nil
  "Machine name captured for the active state and its writer lock.")
(defvar zr-shadowfile--pending (make-hash-table :test #'equal)
  "Pending task records, keyed by (SOURCE . DESTINATION).")
(defvar zr-shadowfile--copied (make-hash-table :test #'equal)
  "Successful (FINGERPRINT . ENCRYPT) values, keyed by (SOURCE . DESTINATION).")
(defvar zr-shadowfile--versions (make-hash-table :test #'equal)
  "Successfully written destination versions, keyed by (SOURCE . DESTINATION).")
(defvar zr-shadowfile--backup-directories (make-hash-table :test #'equal)
  "Known version directories, mapped to (DESTINATION . LAST-MICROSECOND).")
(defvar zr-shadowfile--state-dirty nil)
(defvar zr-shadowfile--revision 0)
(defvar zr-shadowfile--batch nil)
(defvar zr-shadowfile--inhibit-automatic nil)
(defvar zr-shadowfile--copy-automatic nil
  "Whether the synchronous copy currently running was started automatically.")
(defvar zr-shadowfile--project-files-cache nil
  "Project file indices reused during one queue operation or directory scan.")

(cl-defstruct (zr-shadowfile--task (:constructor zr-shadowfile--make-task))
  revision async deadline fingerprint (conflict 'overwrite) backup encrypt
  timer timer-token ready buffer)

(cl-defstruct (zr-shadowfile--batch (:constructor zr-shadowfile--make-batch))
  copies tasks buffer job cancel snapshot timer failed (copied 0) done)

(defun zr-shadowfile--expand-path (path)
  "Expand PATH independently of a remote buffer's default directory."
  (expand-file-name path (expand-file-name "~/")))

(defun zr-shadowfile--relative-name (file directory)
  "Return FILE's relative path inside DIRECTORY, or nil if outside."
  (let ((relative (directory-file-name (file-relative-name file directory))))
    (unless (or (file-name-absolute-p relative)
                (equal relative "..") (string-prefix-p "../" relative))
      relative)))

(defun zr-shadowfile--same-file-name-p (file name)
  "Whether FILE names NAME, respecting the source filesystem's case rules."
  (when-let* ((relative (zr-shadowfile--relative-name file (file-name-directory name)))
              (basename (file-name-nondirectory name)))
    (or (string-equal relative basename)
        (and (string-equal-ignore-case relative basename)
             (file-name-case-insensitive-p name)))))

(defun zr-shadowfile--rule-relative-name (file rule)
  "Return FILE's matching relative name under RULE, or nil."
  (let ((source (plist-get rule :source)))
    (if (eq (plist-get rule :type) 'file)
        (when (zr-shadowfile--same-file-name-p file source)
          (file-name-nondirectory file))
      (zr-shadowfile--relative-name file source))))

(defun zr-shadowfile--check-file-target (file destination)
  "Check that DESTINATION names a file other than FILE."
  (when (directory-name-p destination)
    (user-error "File destination requires a filename: %s" destination))
  (when (zr-shadowfile--same-file-name-p destination file)
    (user-error "File destination must differ from its source: %s" destination)))

(defun zr-shadowfile--async-value-p (value)
  "Whether VALUE is nil, t, or a finite nonnegative delay in seconds."
  (or (memq value '(nil t))
      (and (numberp value) (>= value 0) (<= value most-positive-fixnum))))

(defun zr-shadowfile--encrypt-value-p (value)
  "Whether VALUE disables encryption, selects a passphrase, or lists keys."
  (or (memq value '(nil t))
      (and (consp value) (proper-list-p value)
           (cl-every (lambda (key) (and (stringp key) (not (string-empty-p key))))
                     value))))

(defun zr-shadowfile--backup-duration (value)
  "Return duration VALUE in seconds, or nil if invalid."
  (when (and (stringp value)
             (string-match "\\`\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\([smhdw]\\)\\'" value))
    (let ((seconds (* (string-to-number (match-string 1 value))
                      (cdr (assoc (match-string 2 value)
                                  '(("s" . 1) ("m" . 60) ("h" . 3600)
                                    ("d" . 86400) ("w" . 604800)))))))
      (when (and (> seconds 0) (<= seconds most-positive-fixnum)) seconds))))

(defun zr-shadowfile--backup-value-p (value)
  "Whether VALUE is a valid backup policy or nil."
  (or (null value)
      (and (proper-list-p value) (cl-evenp (length value))
           (let ((keys (cl-loop for (key _value) on value by #'cddr collect key)))
             (and (= (length keys) (length (delete-dups (copy-sequence keys))))
                  (cl-every (lambda (key) (memq key '(:dir :limit :within))) keys)))
           (stringp (plist-get value :dir))
           (not (string-empty-p (plist-get value :dir)))
           (or (plist-member value :limit) (plist-member value :within))
           (or (not (plist-member value :limit))
               (and (integerp (plist-get value :limit)) (> (plist-get value :limit) 0)))
           (or (not (plist-member value :within))
               (zr-shadowfile--backup-duration (plist-get value :within))))))

(defun zr-shadowfile--rules ()
  "Validate and expand the configured file and directory rules."
  (unless (proper-list-p zr-shadowfile-rules)
    (user-error "Copy rules must be a list"))
  (mapcar
   (lambda (rule)
     (unless (and (proper-list-p rule) (cl-evenp (length rule)))
       (user-error "Invalid copy rule: %S" rule))
     (let (keys)
       (cl-loop for (key value) on rule by #'cddr do
                (unless (and (memq key '(:source :destination :async :queue-on-enable
                                        :project-only :include :exclude :conflict :backup
                                        :encrypt))
                             (not (memq key keys)))
                  (user-error "Invalid or repeated copy rule option: %S" key))
                (push key keys)
                (cond
                 ((eq key :async)
                  (unless (zr-shadowfile--async-value-p value)
                    (user-error "Copy rule :async must be nil, t, or nonnegative seconds")))
                 ((eq key :conflict)
                  (unless (memq value '(ask overwrite))
                    (user-error "Copy rule :conflict must be ask or overwrite")))
                 ((eq key :backup)
                  (unless (zr-shadowfile--backup-value-p value)
                    (user-error "Invalid copy rule :backup: %S" value)))
                 ((eq key :encrypt)
                  (unless (zr-shadowfile--encrypt-value-p value)
                    (user-error "Copy rule :encrypt must be nil, t, or a list of key identifiers")))
                 ((memq key '(:project-only :queue-on-enable))
                  (unless (memq value '(nil t))
                    (user-error "Copy rule %S must be nil or t" key)))
                 ((memq key '(:source :destination))
                  (unless (and (stringp value) (not (string-empty-p value)))
                    (user-error "%S requires a path" key)))
                 (value
                  (unless (stringp value) (user-error "%S requires a regexp" key))
                  (string-match-p value "")))))
     (unless (and (plist-get rule :source) (plist-get rule :destination))
       (user-error "Copy rules require :source and :destination"))
     (let ((type (if (directory-name-p (plist-get rule :source)) 'directory 'file))
           (source (zr-shadowfile--expand-path (plist-get rule :source)))
           (destination (zr-shadowfile--expand-path (plist-get rule :destination))))
       (if (eq type 'file)
           (progn
             (when (directory-name-p source)
               (user-error "File source requires a filename: %s" source))
             (zr-shadowfile--check-file-target source destination))
         (setq source (file-name-as-directory source)
               destination (file-name-as-directory destination))
         (when (zr-shadowfile--relative-name destination source)
           (user-error "Copy destination must be outside its source: %s" destination)))
       (list :type type :source source :destination destination
             :async (plist-get rule :async)
             :conflict (or (plist-get rule :conflict) 'overwrite)
             :backup (copy-sequence (plist-get rule :backup))
             :encrypt (copy-tree (plist-get rule :encrypt))
             :queue-on-enable (plist-get rule :queue-on-enable)
             :project-only (plist-get rule :project-only)
             :include (plist-get rule :include) :exclude (plist-get rule :exclude))))
   zr-shadowfile-rules))

(defun zr-shadowfile--excluded-p (relative regexp)
  "Whether REGEXP excludes RELATIVE or one of its ancestor directories."
  (when regexp
    (let ((path relative) excluded)
      (while (and path (not (equal path ".")) (not excluded))
        (setq excluded (string-match-p regexp path)
              path (when-let* ((parent (file-name-directory path)))
                     (directory-file-name parent))))
      excluded)))

(defun zr-shadowfile--included-p (relative rule)
  "Whether RELATIVE is included by RULE."
  (let ((case-fold-search (file-name-case-insensitive-p (plist-get rule :source))))
    (and (not (zr-shadowfile--excluded-p relative (plist-get rule :exclude)))
         (or (null (plist-get rule :include))
             (string-match-p (plist-get rule :include) relative)))))

(defun zr-shadowfile--directory-allowed-p (directory rules)
  "Whether DIRECTORY can contain included files under RULES."
  (cl-some
   (lambda (rule)
     (let* ((source (plist-get rule :source))
            (relative (and (eq (plist-get rule :type) 'directory)
                           (zr-shadowfile--relative-name directory source))))
       (or (zr-shadowfile--relative-name source (file-name-as-directory directory))
           (and relative
                (let ((case-fold-search (file-name-case-insensitive-p source)))
                  (not (zr-shadowfile--excluded-p relative (plist-get rule :exclude))))))))
   rules))

(defun zr-shadowfile--file-name-key (file)
  "Return FILE's hash key, respecting the filesystem's case rules."
  (if (file-name-case-insensitive-p file) (downcase file) file))

(defun zr-shadowfile--project-files (directory)
  "Return a project file index covering DIRECTORY, or nil without a project.
Reuse the first listing obtained for each project during a scan."
  (when-let* ((project (project-current nil directory)))
    (let ((key (zr-shadowfile--file-name-key (project-root project))))
      (or (and zr-shadowfile--project-files-cache
               (gethash key zr-shadowfile--project-files-cache))
          (let ((files (make-hash-table :test #'equal))
                (default-directory directory)
                (project-files-relative-names nil))
            (dolist (file (project-files project (list directory)))
              (setq file (expand-file-name file directory))
              (when (zr-shadowfile--relative-name file directory)
                (puthash (zr-shadowfile--file-name-key file) file files)))
            (when zr-shadowfile--project-files-cache
              (puthash key files zr-shadowfile--project-files-cache))
            files)))))

(defun zr-shadowfile--pending-copies ()
  "Return a snapshot of pending copies."
  (let (copies)
    (maphash (lambda (pair _) (push pair copies)) zr-shadowfile--pending)
    copies))

(defun zr-shadowfile--fingerprint (file)
  "Return FILE's modification time and size, or nil for a non-regular file."
  (when-let* ((attributes (file-attributes file 'integer))
              ((null (file-attribute-type attributes))))
    (list (time-convert (file-attribute-modification-time attributes) 'list)
          (file-attribute-size attributes))))

(defun zr-shadowfile--fingerprint-p (value)
  "Whether VALUE is a source modification time and size fingerprint."
  (and (proper-list-p value) (= (length value) 2)
       (proper-list-p (car value)) (= (length (car value)) 4)
       (cl-every #'integerp (car value))
       (natnump (cadr value))))

(defun zr-shadowfile--storage-file-p (file)
  "Whether FILE belongs to the active multisession storage directory."
  (and zr-shadowfile--state-directory
       (zr-shadowfile--relative-name file zr-shadowfile--state-directory)))

(defun zr-shadowfile--pending-records ()
  "Return pending paths, copy policies, deadlines, and source fingerprints."
  (let (records)
    (maphash (lambda (pair task)
               (push (list (car pair) (cdr pair) (zr-shadowfile--task-async task)
                           (zr-shadowfile--task-deadline task)
                           (zr-shadowfile--task-fingerprint task)
                           (zr-shadowfile--task-conflict task)
                           (zr-shadowfile--task-backup task)
                           (zr-shadowfile--task-encrypt task)) records))
             zr-shadowfile--pending)
    records))

(defun zr-shadowfile--machine-key ()
  "Return this machine's storage key, folding hostname case on Windows."
  (let ((name (system-name)))
    ;; A separate string also prevents Emacs from refreshing its cached
    ;; hostname when this value is bound to `system-name' for locking.
    (copy-sequence (if (eq system-type 'windows-nt) (downcase name) name))))

(defun zr-shadowfile--make-state ()
  "Make a multisession object for this machine's shadow copy state."
  (make-multisession :package "zr-shadowfile"
                     :key (or zr-shadowfile--state-system-name
                              (zr-shadowfile--machine-key))
                     :initial-value '(:pending nil :copied nil :versions nil)))

(defun zr-shadowfile--read-state ()
  "Read and merge pending tasks and successful versions from multisession."
  (when zr-shadowfile--state
    (let* ((multisession-directory zr-shadowfile--state-directory)
           (state (multisession-value zr-shadowfile--state)))
      ;; Upgrade persisted data once without dropping preexisting tasks.
      (when (and (proper-list-p state) (= (length state) 4)
                 (eq (car state) :pending) (eq (nth 2 state) :copied)
                 (proper-list-p (plist-get state :pending)))
        (setq state (list :pending
                          (mapcar (lambda (record)
                                    (if (and (proper-list-p record) (= (length record) 5))
                                        (append record '(overwrite nil nil)) record))
                                  (plist-get state :pending))
                          :copied (plist-get state :copied) :versions nil)
              zr-shadowfile--state-dirty t))
      (unless (and (proper-list-p state) (= (length state) 6)
                   (eq (car state) :pending) (eq (nth 2 state) :copied)
                   (eq (nth 4 state) :versions))
        (user-error "Invalid shadow copy state"))
      (let ((copies (plist-get state :pending))
            (copied (plist-get state :copied))
            (versions (plist-get state :versions)))
        (unless (and (proper-list-p copies)
                     (cl-every (lambda (record)
                                 (and (proper-list-p record) (= (length record) 8)
                                      (stringp (nth 0 record)) (stringp (nth 1 record))
                                      (file-name-absolute-p (nth 0 record))
                                      (file-name-absolute-p (nth 1 record))
                                      (zr-shadowfile--async-value-p (nth 2 record))
                                      (or (null (nth 3 record))
                                          (and (numberp (nth 2 record))
                                               (numberp (nth 3 record))
                                               (zr-shadowfile--async-value-p (nth 3 record))))
                                      (or (null (nth 4 record))
                                          (zr-shadowfile--fingerprint-p (nth 4 record)))
                                      (memq (nth 5 record) '(ask overwrite))
                                      (zr-shadowfile--backup-value-p (nth 6 record))
                                      (zr-shadowfile--encrypt-value-p (nth 7 record))))
                               copies)
                     (proper-list-p copied)
                     (cl-every (lambda (record)
                                 (and (proper-list-p record) (= (length record) 4)
                                      (stringp (nth 0 record)) (stringp (nth 1 record))
                                      (file-name-absolute-p (nth 0 record))
                                      (file-name-absolute-p (nth 1 record))
                                      (zr-shadowfile--fingerprint-p (nth 2 record))
                                      (zr-shadowfile--encrypt-value-p (nth 3 record))))
                               copied)
                     (proper-list-p versions)
                     (cl-every
                      (lambda (record)
                        (and (proper-list-p record) (= (length record) 3)
                             (stringp (nth 0 record)) (stringp (nth 1 record))
                             (file-name-absolute-p (nth 0 record))
                             (file-name-absolute-p (nth 1 record))
                             (zr-shadowfile--version-p (nth 2 record))))
                      versions))
          (user-error "Invalid shadow copy state"))
        (dolist (record copies)
          (pcase-let ((`(,source ,destination ,async ,deadline ,fingerprint ,conflict ,backup ,encrypt)
                       record))
            (let ((pair (cons source destination)))
              (unless (gethash pair zr-shadowfile--pending)
                (puthash pair (zr-shadowfile--make-task
                               :revision (cl-incf zr-shadowfile--revision)
                               :async async :deadline deadline :fingerprint fingerprint
                               :conflict conflict :backup backup :encrypt encrypt)
                         zr-shadowfile--pending)))))
        (dolist (record copied)
          (pcase-let ((`(,source ,destination ,fingerprint ,encrypt) record))
            (let ((pair (cons source destination)))
              (unless (gethash pair zr-shadowfile--copied)
                (puthash pair (cons fingerprint encrypt) zr-shadowfile--copied)))))
        (dolist (record versions)
          (pcase-let ((`(,source ,destination ,version) record))
            (let ((pair (cons source destination)))
              (unless (gethash pair zr-shadowfile--versions)
                (puthash pair version zr-shadowfile--versions)))))))))

(defun zr-shadowfile--write-state ()
  "Persist pending tasks and successful versions together through multisession."
  (when zr-shadowfile--state
    (let ((multisession-directory zr-shadowfile--state-directory)
          copied versions)
      (maphash (lambda (pair version)
                 (push (list (car pair) (cdr pair) (car version) (cdr version)) copied))
               zr-shadowfile--copied)
      (maphash (lambda (pair version)
                 (push (list (car pair) (cdr pair) version) versions))
               zr-shadowfile--versions)
      (setf (multisession-value zr-shadowfile--state)
            (list :pending (zr-shadowfile--pending-records) :copied copied
                  :versions versions))))
  (setq zr-shadowfile--state-dirty nil)
  (zr-shadowfile--schedule-pending))

(defun zr-shadowfile--cancel-task-timer (task)
  "Cancel TASK's automatic copy timer without changing its deadline."
  (when-let* ((timer (zr-shadowfile--task-timer task))) (cancel-timer timer))
  (setf (zr-shadowfile--task-timer task) nil
        (zr-shadowfile--task-timer-token task) nil))

(defun zr-shadowfile--cancel-timers ()
  "Cancel all pending automatic timers, retaining their deadlines."
  (maphash (lambda (_pair task)
             (zr-shadowfile--cancel-task-timer task)
             (setf (zr-shadowfile--task-ready task) nil))
           zr-shadowfile--pending))

(defun zr-shadowfile--schedule-pending ()
  "Arm timers for saved tasks that still have an automatic copy deadline."
  (when (and zr-shadowfile--active zr-shadowfile-mode
             (not zr-shadowfile--inhibit-automatic))
    (maphash
     (lambda (pair task)
       (when (and (zr-shadowfile--task-deadline task)
                  (not (zr-shadowfile--task-ready task))
                  (not (zr-shadowfile--task-timer task)))
         (setf (zr-shadowfile--task-timer-token task) (list nil)
               (zr-shadowfile--task-timer task)
               (run-at-time (max 0 (- (zr-shadowfile--task-deadline task) (float-time)))
                            nil #'zr-shadowfile--automatic-copy pair task
                            (zr-shadowfile--task-revision task)
                            (zr-shadowfile--task-timer-token task)))))
     zr-shadowfile--pending)))

(defun zr-shadowfile--automatic-copy (pair task revision token)
  "Copy PAIR once TASK's saved REVISION has remained unchanged until its deadline."
  (when (and zr-shadowfile--active zr-shadowfile-mode
             (eq task (gethash pair zr-shadowfile--pending))
             (eq token (zr-shadowfile--task-timer-token task))
             (eql revision (zr-shadowfile--task-revision task))
             (zr-shadowfile--task-deadline task))
    (setf (zr-shadowfile--task-timer task) nil
          (zr-shadowfile--task-timer-token task) nil)
    (unless zr-shadowfile--inhibit-automatic
      (if (> (zr-shadowfile--task-deadline task) (float-time))
          (zr-shadowfile--schedule-pending)
        (setf (zr-shadowfile--task-ready task) t)
        (condition-case err
            (with-current-buffer
                (if (buffer-live-p (zr-shadowfile--task-buffer task))
                    (zr-shadowfile--task-buffer task) (current-buffer))
              (zr-shadowfile--start-batch (list pair) t t))
          (error (message "Cannot start automatic copy: %s" (error-message-string err))))))))

(defun zr-shadowfile--enqueue (file destination &optional async changed force fingerprint
                                   conflict backup encrypt)
  "Queue FILE to DESTINATION, returning 1 for a new task or 0 for a duplicate.
ASYNC sets the copy policy.  CHANGED resets its save delay.  FORCE or CHANGED
queues even a successfully copied version.  FINGERPRINT identifies FILE's
observed version; otherwise inspect local files without connecting remotely.
CONFLICT, BACKUP and ENCRYPT specify the task's destination policies."
  (let* ((conflict (or conflict 'overwrite))
         (pair (cons file destination))
         (existing (gethash pair zr-shadowfile--pending))
         (fingerprint (or fingerprint
                          (unless (file-remote-p file)
                            (zr-shadowfile--fingerprint file))))
         (task (or existing (zr-shadowfile--make-task :async async)))
         (ready (zr-shadowfile--task-ready task)))
    (if (and (not force) (not changed) fingerprint
             (if existing
                 (and (equal fingerprint (zr-shadowfile--task-fingerprint task))
                      (equal async (zr-shadowfile--task-async task))
                      (eq conflict (zr-shadowfile--task-conflict task))
                      (equal backup (zr-shadowfile--task-backup task))
                      (equal encrypt (zr-shadowfile--task-encrypt task)))
               (equal (cons fingerprint encrypt) (gethash pair zr-shadowfile--copied))))
        0
      (zr-shadowfile--cancel-task-timer task)
      (unless (and (eq conflict (zr-shadowfile--task-conflict task))
                   (equal backup (zr-shadowfile--task-backup task))
                   (equal encrypt (zr-shadowfile--task-encrypt task)))
        (setf (zr-shadowfile--task-conflict task) conflict
              (zr-shadowfile--task-backup task) (copy-sequence backup)
              (zr-shadowfile--task-encrypt task) (copy-tree encrypt))
        (setq zr-shadowfile--state-dirty t))
      (unless (equal async (zr-shadowfile--task-async task))
        (setf (zr-shadowfile--task-async task) async
              (zr-shadowfile--task-deadline task) nil
              (zr-shadowfile--task-ready task) nil)
        (setq zr-shadowfile--state-dirty t)
        (when (and ready (not (numberp async)) zr-shadowfile--batch)
          (setf (zr-shadowfile--batch-tasks zr-shadowfile--batch)
                (cl-remove pair (zr-shadowfile--batch-tasks zr-shadowfile--batch) :test #'equal))))
      (unless (equal fingerprint (zr-shadowfile--task-fingerprint task))
        (setf (zr-shadowfile--task-fingerprint task) fingerprint)
        (setq zr-shadowfile--state-dirty t))
      (setf (zr-shadowfile--task-revision task) (cl-incf zr-shadowfile--revision)
            (zr-shadowfile--task-buffer task) (current-buffer))
      (when (and changed (numberp (zr-shadowfile--task-async task)))
        (setf (zr-shadowfile--task-deadline task)
              (+ (float-time) (zr-shadowfile--task-async task))
              (zr-shadowfile--task-ready task) nil)
        (setq zr-shadowfile--state-dirty t))
      (puthash pair task zr-shadowfile--pending)
      (unless existing (setq zr-shadowfile--state-dirty t))
      (if existing 0 1))))

(defun zr-shadowfile--queue-file (file rules &optional changed force)
  "Queue FILE under RULES and return the number of new copies.
CHANGED indicates a successful save, enabling automatic copy delays.
FORCE queues successfully copied versions as well."
  (let ((before (hash-table-count zr-shadowfile--pending))
        (zr-shadowfile--project-files-cache
         (or zr-shadowfile--project-files-cache (make-hash-table :test #'equal))))
    (unless (or (zr-shadowfile--storage-file-p file) (file-symlink-p file)
                (zr-shadowfile--backup-file-p file rules))
      (dolist (rule rules)
        (when-let* ((relative (zr-shadowfile--rule-relative-name file rule))
                    ((zr-shadowfile--included-p relative rule))
                    ((file-regular-p file))
                    ((file-in-directory-p
                      file (if (eq (plist-get rule :type) 'file)
                               (file-name-directory (plist-get rule :source))
                             (plist-get rule :source))))
                    ((or (not (plist-get rule :project-only))
                         (when-let* ((files (zr-shadowfile--project-files
                                            (file-name-directory file))))
                           (gethash (zr-shadowfile--file-name-key file) files)))))
          (let ((target (if (eq (plist-get rule :type) 'file)
                            (plist-get rule :destination)
                          (expand-file-name
                           (if (plist-get rule :encrypt) (concat relative ".gpg") relative)
                           (plist-get rule :destination)))))
            (zr-shadowfile--enqueue
             file target (plist-get rule :async) changed force (zr-shadowfile--fingerprint file)
             (plist-get rule :conflict) (zr-shadowfile--rule-backup rule target)
             (plist-get rule :encrypt))))))
    (- (hash-table-count zr-shadowfile--pending) before)))

(defun zr-shadowfile--after-save ()
  "Queue a successfully saved file and persist its new copy tasks."
  (when (buffer-file-name)
    (condition-case err
        (let* ((file (zr-shadowfile--expand-path (buffer-file-name)))
               (count (zr-shadowfile--queue-file file (zr-shadowfile--rules) t)))
          (when zr-shadowfile--state-dirty (zr-shadowfile--write-state))
          (when (> count 0)
            (if (cl-some (lambda (pair)
                           (and (equal (car pair) file)
                                (zr-shadowfile--task-deadline
                                 (gethash pair zr-shadowfile--pending))))
                         (zr-shadowfile--pending-copies))
                (message "Automatic copy scheduled after saving %s" file)
              (message "%s" (substitute-command-keys
                             "Use \\[zr-shadowfile-copy-files] to copy pending files.")))))
      (error (message "Cannot queue saved file: %s" (error-message-string err))))))

;;;###autoload
(defun zr-shadowfile-queue-file (file &optional destination)
  "Force FILE into the queue using its rules, or the one-off DESTINATION.
With a prefix argument, prompt for a destination filename.  A one-off task
is independent of the rules.  Use `zr-shadowfile-copy-files' to copy it."
  (interactive
   (let ((file (read-file-name "Queue copy file: " nil (buffer-file-name) t)))
     (list file (when current-prefix-arg
                  (read-file-name "Destination file: " nil nil nil
                                  (file-name-nondirectory file))))))
  (unless zr-shadowfile-mode (zr-shadowfile-mode 1))
  (let ((file (zr-shadowfile--expand-path file)))
    (unless (and (file-regular-p file) (not (file-symlink-p file))
                 (not (zr-shadowfile--storage-file-p file)))
      (user-error "Not a copyable regular file: %s" file))
    (let ((count (if destination
                     (let ((target (zr-shadowfile--expand-path destination)))
                       (zr-shadowfile--check-file-target file target)
                       (zr-shadowfile--enqueue file target nil nil t
                                               (zr-shadowfile--fingerprint file)))
                   (zr-shadowfile--queue-file file (zr-shadowfile--rules) nil t))))
      (zr-shadowfile--write-state)
      (message "Queued %d copies; use C-x 4 s to copy" count)
      count)))

;;;###autoload
(defun zr-shadowfile-queue-directory (directory &optional force)
  "Queue new and changed regular files below DIRECTORY using the rules.
Compare source modification times and sizes with successful copy records.
With a prefix argument FORCE, queue all matching files, including unchanged
versions.  Destinations are not inspected; force a copy to repair externally
changed or deleted destinations.  Asynchronous remote sources have no
verified fingerprint and are conservatively queued again.
Preserve relative paths, prune excluded directories and skip symbolic links.
Project-only rules use project file lists when a project is found.
Use `zr-shadowfile-copy-files' or C-x 4 s to perform the queued copies."
  (interactive (list (read-directory-name "Queue copy directory: " (expand-file-name "~/"))
                     current-prefix-arg))
  (unless zr-shadowfile-mode (zr-shadowfile-mode 1))
  (let ((directory (file-name-as-directory (zr-shadowfile--expand-path directory)))
        (rules (zr-shadowfile--rules))
        (before (hash-table-count zr-shadowfile--pending)))
    (unless (file-directory-p directory) (user-error "Not a directory: %s" directory))
    (unwind-protect
        (zr-shadowfile--scan-directory directory rules force)
      (when (or force zr-shadowfile--state-dirty) (zr-shadowfile--write-state)))
    (let ((count (- (hash-table-count zr-shadowfile--pending) before)))
      (message "Queued %d copies; use C-x 4 s to copy" count)
      count)))

(defun zr-shadowfile--scan-file-p (file directory)
  "Whether FILE is below DIRECTORY without symbolic links in its path."
  (when (zr-shadowfile--relative-name file directory)
    (let ((path file))
      (while (and path (not (file-symlink-p (directory-file-name path))))
        (setq path (unless (equal (zr-shadowfile--relative-name path directory) ".")
                     (file-name-directory (directory-file-name path)))))
      (null path))))

(defun zr-shadowfile--scan-directory (directory rules &optional force)
  "Incrementally queue files below DIRECTORY under RULES, honoring FORCE."
  (when (and (not (file-symlink-p (directory-file-name directory)))
             (not (zr-shadowfile--storage-file-p directory))
             (not (gethash (file-name-as-directory directory) zr-shadowfile--backup-directories)))
    (let ((rules (cl-remove-if-not
                  (lambda (rule)
                    (zr-shadowfile--directory-allowed-p directory (list rule)))
                  rules))
          (zr-shadowfile--project-files-cache
           (or zr-shadowfile--project-files-cache (make-hash-table :test #'equal))))
      (when rules
        (let ((files (and (cl-some (lambda (rule) (plist-get rule :project-only)) rules)
                          (zr-shadowfile--project-files directory))))
          (if (and files (cl-every (lambda (rule) (plist-get rule :project-only)) rules))
              (maphash (lambda (_key file)
                         (when (zr-shadowfile--scan-file-p file directory)
                           (zr-shadowfile--queue-file file rules nil force)))
                       files)
            (dolist (file (directory-files directory t directory-files-no-dot-files-regexp t))
              (if (file-directory-p file)
                  (zr-shadowfile--scan-directory (file-name-as-directory file) rules force)
                (zr-shadowfile--queue-file file rules nil force)))))))))

(defun zr-shadowfile--queue-on-enable (rules)
  "Scan only RULES that opt into queuing when the mode is enabled."
  (let* ((rules (cl-remove-if-not (lambda (rule) (plist-get rule :queue-on-enable)) rules))
         (sources (delete-dups (mapcar (lambda (rule) (plist-get rule :source)) rules))))
    (dolist (source sources)
      (condition-case err
          (if (directory-name-p source)
              (when (file-directory-p source) (zr-shadowfile--scan-directory source rules))
            (zr-shadowfile--queue-file source rules))
        (error (message "Cannot scan copy source %s: %s" source (error-message-string err)))))))

(defun zr-shadowfile--discard (pair revision)
  "Discard PAIR only if its pending revision still equals REVISION."
  (when-let* ((task (gethash pair zr-shadowfile--pending))
              ((eql revision (zr-shadowfile--task-revision task))))
    (zr-shadowfile--cancel-task-timer task)
    (remhash pair zr-shadowfile--pending)
    (setq zr-shadowfile--state-dirty t)))

(defun zr-shadowfile--source-exists-p (pair)
  "Return whether PAIR's source exists, discarding the task if missing.
If checking fails, report the error and retain the task for a later retry."
  (let* ((task (gethash pair zr-shadowfile--pending))
         (revision (when task (zr-shadowfile--task-revision task))))
    (condition-case err
        (if (file-exists-p (car pair)) t
          (zr-shadowfile--discard pair revision)
          nil)
      (error (message "Cannot check source %s: %s" (car pair) (error-message-string err)) nil))))

(defun zr-shadowfile--prune-missing-sources ()
  "Prune missing local sources without connecting to remote sources.
Keep tasks and successful versions when checking a source signals an error."
  (dolist (table (list zr-shadowfile--pending zr-shadowfile--copied zr-shadowfile--versions))
    (maphash
     (lambda (pair value)
       (when (and (not (file-remote-p (car pair)))
                  (condition-case nil (not (file-exists-p (car pair))) (error nil)))
         (if (eq table zr-shadowfile--pending)
             (zr-shadowfile--discard pair (zr-shadowfile--task-revision value))
           (remhash pair table)
           (setq zr-shadowfile--state-dirty t))))
     table)))

(defun zr-shadowfile--webdav-copy-p (pair)
  "Whether PAIR can use the asynchronous local/WebDAV copier."
  (let ((source (file-remote-p (car pair) 'method))
        (target (file-remote-p (cdr pair) 'method)))
    (and (or (member source '("webdav" "webdavs"))
             (member target '("webdav" "webdavs")))
         (or (null source) (member source '("webdav" "webdavs")))
         (or (null target) (member target '("webdav" "webdavs"))))))

(defun zr-shadowfile--async-copy-p (pair)
  "Whether PAIR requests and supports background copying."
  (when-let* ((task (gethash pair zr-shadowfile--pending)))
    (and (zr-shadowfile--task-async task) (zr-shadowfile--webdav-copy-p pair)
         (not (and (zr-shadowfile--task-encrypt task) (file-remote-p (car pair))))
         (or (not (zr-shadowfile--task-backup task))
             (let ((method (file-remote-p (zr-shadowfile--backup-directory
                                          pair (zr-shadowfile--task-backup task)) 'method)))
               (or (null method) (member method '("webdav" "webdavs"))))))))

(defun zr-shadowfile--version-p (value)
  "Whether VALUE is a saved destination version."
  (and (proper-list-p value) (cl-evenp (length value))
       (let ((keys (cl-loop for (key _value) on value by #'cddr collect key)))
         (and (= (length keys) (length (delete-dups (copy-sequence keys))))
              (cl-every (lambda (key) (memq key '(:etag :modified :sha256))) keys)))
       (or (not (plist-get value :etag)) (stringp (plist-get value :etag)))
       (or (not (plist-get value :modified)) (stringp (plist-get value :modified)))
       (stringp (plist-get value :sha256))
       (string-match-p "\\`[[:xdigit:]]\\{64\\}\\'" (plist-get value :sha256))))

(defun zr-shadowfile--same-version-p (a b)
  "Whether destination versions A and B describe the same version."
  (if (or (eq a 'missing) (eq b 'missing)) (eq a b)
    (and a b
         (if (and (plist-get a :etag) (plist-get b :etag))
             (equal (plist-get a :etag) (plist-get b :etag))
           (equal (plist-get a :sha256) (plist-get b :sha256))))))

(defun zr-shadowfile--check-target (pair task automatic version digest)
  "Approve TASK's target VERSION, returning `skip' if it already has DIGEST.
AUTOMATIC never prompts; conflict refusal leaves PAIR pending."
  (let ((previous (gethash pair zr-shadowfile--versions)))
    (cond
     ((and digest (not (eq version 'missing))
           (equal digest (plist-get version :sha256))) 'skip)
     ((or (eq (zr-shadowfile--task-conflict task) 'overwrite)
          (and (not previous) (eq version 'missing))
          (zr-shadowfile--same-version-p previous version)) t)
     ((and (not automatic)
           (yes-or-no-p (format "Destination %s changed or has no known version; overwrite? "
                                (cdr pair)))) t)
     (t (signal 'file-error (list "Destination conflict; copy remains pending" (cdr pair)))))))

(defun zr-shadowfile--backup-root (rule)
  "Return RULE's backup root without accessing its filesystem."
  (when-let* ((policy (plist-get rule :backup))
              (dir (plist-get policy :dir)))
    (file-name-as-directory
     (if (file-name-absolute-p dir) (zr-shadowfile--expand-path dir)
       (expand-file-name dir (if (eq (plist-get rule :type) 'directory)
                                 (plist-get rule :destination)
                               (file-name-directory (plist-get rule :destination))))))))

(defun zr-shadowfile--rule-backup (rule target)
  "Resolve RULE's backup policy for TARGET, preserving its relative path."
  (when-let* ((root (zr-shadowfile--backup-root rule)))
    (let* ((relative (if (eq (plist-get rule :type) 'directory)
                         (file-relative-name target (plist-get rule :destination))
                       (file-name-nondirectory target)))
           (policy (copy-sequence (plist-get rule :backup))))
      (setq policy (plist-put policy :dir
                              (file-name-as-directory
                               (expand-file-name (or (file-name-directory relative) "") root))))
      (zr-shadowfile--backup-directory (cons "unused" target) policy)
      policy)))

(defun zr-shadowfile--backup-directory (pair policy)
  "Resolve and remember PAIR's version directory under POLICY."
  (let ((dir (plist-get policy :dir)))
    (let* ((root (if (file-name-absolute-p dir) (zr-shadowfile--expand-path dir)
                   (expand-file-name dir (file-name-directory (cdr pair)))))
           (directory (file-name-as-directory
                       (expand-file-name (file-name-nondirectory (cdr pair)) root)))
           (known (gethash directory zr-shadowfile--backup-directories)))
      (when (and known (not (equal (car known) (cdr pair))))
        (user-error "Backup directory %s belongs to %s; use a separate :dir" directory (car known)))
      (unless known
        (puthash directory (cons (cdr pair) nil) zr-shadowfile--backup-directories))
      directory)))

(defconst zr-shadowfile--backup-time-regexp
  (concat "\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)T"
          "\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)"
          "\\.\\([0-9]\\{6\\}\\)Z")
  "UTC timestamp format used in backup filenames.")

(defun zr-shadowfile--backup-file (pair policy)
  "Allocate a unique backup filename for PAIR under POLICY."
  (let* ((directory (zr-shadowfile--backup-directory pair policy))
         (record (gethash directory zr-shadowfile--backup-directories))
         (microsecond (max (round (* (float-time) 1000000))
                           (1+ (or (cdr record) -1)))))
    (setcdr record microsecond)
    (expand-file-name
     (concat (format-time-string "%Y%m%dT%H%M%S.%6NZ" (cons microsecond 1000000) t)
             (file-name-extension (cdr pair) t))
     directory)))

(defun zr-shadowfile--backup-file-p (file &optional rules)
  "Whether FILE is a timestamped version in a known or RULES backup directory."
  (and (string-match-p (concat "\\`" zr-shadowfile--backup-time-regexp
                              "\\(?:\\.[^/]+\\)?\\'") (file-name-nondirectory file))
       (or (gethash (file-name-directory file) zr-shadowfile--backup-directories)
           (cl-some (lambda (rule)
                      (when-let* ((root (zr-shadowfile--backup-root rule)))
                        (zr-shadowfile--relative-name file root))) rules))))

(defun zr-shadowfile--backup-time (file extension)
  "Return FILE's backup creation time in seconds, requiring EXTENSION."
  (let ((name (file-name-nondirectory file)))
    (when (string-match (concat "\\`" zr-shadowfile--backup-time-regexp
                                (regexp-quote (or extension "")) "\\'") name)
      (let* ((parts (cl-loop for i from 1 to 7 collect (string-to-number (match-string i name))))
             (time (condition-case nil
                       (encode-time (nth 5 parts) (nth 4 parts) (nth 3 parts)
                                    (nth 2 parts) (nth 1 parts) (nth 0 parts) t)
                     (error nil))))
        (when (and time (equal (substring name 0 15) (format-time-string "%Y%m%dT%H%M%S" time t)))
          (+ (float-time time) (/ (nth 6 parts) 1000000.0)))))))

(defun zr-shadowfile--expired-backups (pair policy files)
  "Select PAIR's backups to remove from FILES under POLICY.
The count and age policies retain their union; unrelated names are ignored."
  (let* ((extension (file-name-extension (cdr pair) t))
         (directory (zr-shadowfile--backup-directory pair policy))
         (limit (plist-get policy :limit))
         (duration (zr-shadowfile--backup-duration (plist-get policy :within)))
         (cutoff (and duration (- (float-time) duration)))
         (index 0) versions expired)
    (dolist (file files)
      (when-let* (((equal (file-name-directory file) directory))
                  (time (zr-shadowfile--backup-time file extension)))
        (push (cons file time) versions)))
    (dolist (version (sort versions (lambda (a b) (> (cdr a) (cdr b)))))
      (unless (or (and limit (< index limit)) (and cutoff (>= (cdr version) cutoff)))
        (push (car version) expired))
      (cl-incf index))
    expired))

(defun zr-shadowfile--prune-backups (pair policy)
  "Prune regular backup files for PAIR after a successful copy."
  (condition-case err
      (let* ((directory (zr-shadowfile--backup-directory pair policy))
             (files (cl-loop for (file . attributes)
                             in (directory-files-and-attributes directory t nil t 'integer)
                             when (null (file-attribute-type attributes)) collect file)))
        (dolist (file (zr-shadowfile--expired-backups pair policy files)) (delete-file file)))
    (error (message "Cannot prune backups for %s: %s" (cdr pair) (error-message-string err)))))

(defun zr-shadowfile--copy-options (pair task automatic result)
  "Build protected WebDAV copy options for TASK and RESULT callback."
  (when (or (eq (zr-shadowfile--task-conflict task) 'ask)
            (zr-shadowfile--task-backup task)
            (zr-shadowfile--task-encrypt task))
    (let* ((task (copy-zr-shadowfile--task task))
           (backup (zr-shadowfile--task-backup task)))
      (list :check-function (lambda (version digest)
                              (zr-shadowfile--check-target pair task automatic version digest))
            :require-validator (eq (zr-shadowfile--task-conflict task) 'ask)
            :backup-file (when backup (zr-shadowfile--backup-file pair backup))
            :prune-function (when backup
                              (lambda (files) (zr-shadowfile--expired-backups pair backup files)))
            :result-function result))))

(defun zr-shadowfile--read-target (file)
  "Return (VERSION . BYTES) for FILE, using `missing' for an absent file."
  (condition-case nil
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (cons (list :sha256 (secure-hash 'sha256 (current-buffer))) (buffer-string)))
    (file-missing (cons 'missing nil))))

(defun zr-shadowfile--write-bytes (bytes file &optional mustbenew)
  "Write BYTES to FILE literally, optionally requiring MUSTBENEW.
Preserve TRAMP handling while bypassing encryption and compression handlers."
  (let ((coding-system-for-write 'no-conversion)
        (inhibit-file-name-operation 'write-region)
        (inhibit-file-name-handlers
         (append '(epa-file-handler jka-compr-handler)
                 (when (eq inhibit-file-name-operation 'write-region)
                   inhibit-file-name-handlers)))
        (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil)
        (create-lockfiles nil))
    (write-region bytes nil file nil 'silent nil mustbenew)))

(defun zr-shadowfile--encrypt-bytes (bytes encrypt pair automatic)
  "Encrypt BYTES for ENCRYPT under PAIR's AUTOMATIC copy policy."
  (let ((context (epg-make-context 'OpenPGP))
        keys passphrase)
    (unwind-protect
        (progn
          (if (eq encrypt t)
              (progn
                (setq passphrase
                      (let ((value
                             (cond
                              (zr-shadowfile-passphrase-function
                               (funcall zr-shadowfile-passphrase-function (car pair) (cdr pair)))
                              (automatic
                               (user-error "Automatic encryption needs zr-shadowfile-passphrase-function"))
                              (t (read-passwd (format "Encrypt copy of %s: " (car pair)) t)))))
                        (unless (and (stringp value) (not (string-empty-p value))
                                     (not (string-match-p "[\r\n]" value)))
                          (user-error "Encryption requires a nonempty, single-line passphrase"))
                        (copy-sequence value)))
                (setf (epg-context-pinentry-mode context) 'loopback)
                (epg-context-set-passphrase-callback
                 context (lambda (_context _key _data) (copy-sequence passphrase))))
            (dolist (identifier encrypt)
              (let ((matches (epg-list-keys context identifier)))
                (unless (= (length matches) 1)
                  (user-error "Encryption recipient must match exactly one public key: %s" identifier))
                (push (car matches) keys))))
          (epg-encrypt-string context bytes (nreverse keys) nil t))
      (when passphrase (clear-string passphrase)))))

(defun zr-shadowfile--encrypted-snapshot (pair task automatic)
  "Create a local ciphertext snapshot of PAIR for TASK and AUTOMATIC.
The caller must delete the returned file after transferring or cancelling it."
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally (car pair))
                  (zr-shadowfile--encrypt-bytes
                   (buffer-string) (zr-shadowfile--task-encrypt task) pair automatic)))
         (snapshot (make-temp-file "zr-shadowfile-encrypted-"))
         complete)
    (unwind-protect
        (progn
          (zr-shadowfile--write-bytes bytes snapshot)
          (setq complete t)
          snapshot)
      (unless complete (delete-file snapshot)))))

(defun zr-shadowfile--delete-snapshot (batch)
  "Delete BATCH's ciphertext snapshot after completion or cancellation."
  (when-let* ((snapshot (zr-shadowfile--batch-snapshot batch)))
    (setf (zr-shadowfile--batch-snapshot batch) nil)
    (when (file-exists-p snapshot) (delete-file snapshot))))

(defun zr-shadowfile--queue-copy (batch pair)
  "Add PAIR to BATCH unless its current revision is already requested."
  (when-let* ((task (gethash pair zr-shadowfile--pending)))
    (unless (member pair (zr-shadowfile--batch-copies batch))
      (setf (zr-shadowfile--batch-copies batch)
            (append (zr-shadowfile--batch-copies batch) (list pair))))
    (unless (or (member pair (zr-shadowfile--batch-tasks batch))
                (and (equal pair (car (zr-shadowfile--batch-job batch)))
                     (eql (zr-shadowfile--task-revision task)
                          (cdr (zr-shadowfile--batch-job batch)))))
      (setf (zr-shadowfile--batch-tasks batch)
            (append (zr-shadowfile--batch-tasks batch) (list pair))))))

(defun zr-shadowfile--copy-file (pair)
  "Synchronously copy PAIR's saved bytes, returning its protected version."
  (let* ((task (copy-zr-shadowfile--task (gethash pair zr-shadowfile--pending)))
         (automatic zr-shadowfile--copy-automatic)
         (encrypted (zr-shadowfile--task-encrypt task))
         (source (unless encrypted (car pair)))
         (batch zr-shadowfile--batch)
         (job (when batch (zr-shadowfile--batch-job batch)))
         version
         (options (zr-shadowfile--copy-options pair task automatic
                                               (lambda (result) (setq version result)))))
    (unwind-protect
        (progn
          (when encrypted
            (setq source (zr-shadowfile--encrypted-snapshot pair task automatic))
            (when (and batch
                       (not (and (eq batch zr-shadowfile--batch)
                                 (eq job (zr-shadowfile--batch-job batch)))))
              (signal 'file-error '("Copy cancelled during encryption"))))
          (cond
           ((not options)
            (make-directory (file-name-directory (cdr pair)) t)
            (copy-file source (cdr pair) t)
            nil)
           ((and (zr-shadowfile--webdav-copy-p (cons source (cdr pair)))
                 (or (not (zr-shadowfile--task-backup task))
                     (let ((method (file-remote-p (plist-get options :backup-file) 'method)))
                       (or (null method) (member method '("webdav" "webdavs"))))))
            (require 'zr-tramp-webdav)
            (let (done failure cancel)
              (unwind-protect
                  (progn
                    (setq cancel (zr-tramp-webdav-copy-file-async
                                  source (cdr pair)
                                  (lambda (_success error) (setq done t failure error)) options))
                    (while (not done) (accept-process-output nil 0.05))
                    (when failure (signal (car failure) (cdr failure)))
                    version)
                (unless done (when cancel (funcall cancel))))))
           (t
            (let ((snapshot (if encrypted source (make-temp-file "zr-shadowfile-"))))
              (unwind-protect
                  (progn
                    (unless encrypted (copy-file source snapshot t))
                    (let* ((source (zr-shadowfile--read-target snapshot))
                           (target (zr-shadowfile--read-target (cdr pair)))
                           (decision (zr-shadowfile--check-target
                                      pair task automatic (car target)
                                      (plist-get (car source) :sha256)))
                           (backup (zr-shadowfile--task-backup task)))
                      (unless (eq decision 'skip)
                        (when (and backup (not (eq (car target) 'missing)))
                          (let ((file (plist-get options :backup-file)))
                            (make-directory (file-name-directory file) t)
                            (zr-shadowfile--write-bytes (cdr target) file 'excl)))
                        (unless (zr-shadowfile--same-version-p
                                 (car target) (car (zr-shadowfile--read-target (cdr pair))))
                          (signal 'file-error (list "Destination changed during backup" (cdr pair))))
                        (make-directory (file-name-directory (cdr pair)) t)
                        (copy-file snapshot (cdr pair) (not (eq (car target) 'missing)))
                        (when (and backup (not (eq (car target) 'missing)))
                          (zr-shadowfile--prune-backups pair backup)))
                      (car source)))
                (unless encrypted (delete-file snapshot)))))))
      (when (and encrypted source) (delete-file source)))))

(defun zr-shadowfile--record-success (pair revision fingerprint automatic encrypt)
  "Record PAIR's copied FINGERPRINT and retain any newer source version.
REVISION identifies the completed task.  AUTOMATIC preserves its save delay.
ENCRYPT records the encryption policy used by the completed copy.
Return non-nil when the batch can continue without retrying a failed check."
  (setq zr-shadowfile--state-dirty t)
  (if (not fingerprint)
      ;; An asynchronous remote copy must not make synchronous source
      ;; requests.  Without a verified version, the next scan queues again.
      (progn
        (remhash pair zr-shadowfile--copied)
        (zr-shadowfile--discard pair revision)
        t)
    (puthash pair (cons fingerprint (copy-tree encrypt)) zr-shadowfile--copied)
    (condition-case err
        (let ((current (zr-shadowfile--fingerprint (car pair)))
              (task (gethash pair zr-shadowfile--pending)))
          (cond
           ((not current)
            (remhash pair zr-shadowfile--copied)
            (zr-shadowfile--discard pair revision))
           ((and task (not (equal current fingerprint))
                 (or (eql revision (zr-shadowfile--task-revision task))
                     (not (equal current (zr-shadowfile--task-fingerprint task)))))
            (let ((buffer (zr-shadowfile--task-buffer task)))
              (zr-shadowfile--enqueue (car pair) (cdr pair)
                                      (zr-shadowfile--task-async task) automatic t current
                                      (zr-shadowfile--task-conflict task)
                                      (zr-shadowfile--task-backup task)
                                      (zr-shadowfile--task-encrypt task))
              (setf (zr-shadowfile--task-buffer task) buffer)))
           (t (zr-shadowfile--discard pair revision)))
          t)
      (error (message "Cannot check copied source %s: %s"
                      (car pair) (error-message-string err))
             nil))))

(defun zr-shadowfile--complete-copy (batch job success error &optional automatic fingerprint version encrypt)
  "Record JOB's SUCCESS or ERROR only while it belongs to active BATCH."
  (when (and (eq batch zr-shadowfile--batch)
             (eq job (zr-shadowfile--batch-job batch)))
    (setf (zr-shadowfile--batch-job batch) nil
          (zr-shadowfile--batch-cancel batch) nil)
    (zr-shadowfile--delete-snapshot batch)
    (let* ((pair (car job))
           (revision (cdr job))
           (missing
            (and (eq (car-safe error) 'file-missing)
                 (or (member (car pair) (cdr error))
                     (and (not (file-remote-p (car pair)))
                          (condition-case nil (not (file-exists-p (car pair)))
                            (error nil)))))))
      (when success
        (cl-incf (zr-shadowfile--batch-copied batch))
        (if (zr-shadowfile--version-p version) (puthash pair version zr-shadowfile--versions)
          (remhash pair zr-shadowfile--versions)))
      (cond
       ((or success missing)
        (when (if success
                  (zr-shadowfile--record-success pair revision fingerprint automatic encrypt)
                (zr-shadowfile--discard pair revision)
                t)
          ;; An approved target changed during copying needs another pass.
          (when-let* ((task (gethash pair zr-shadowfile--pending))
                      ((or (not automatic)
                           (and (numberp (zr-shadowfile--task-async task))
                                (zr-shadowfile--task-deadline task))))
                      ((or (not (zr-shadowfile--task-deadline task))
                           (<= (zr-shadowfile--task-deadline task) (float-time)))))
            (zr-shadowfile--queue-copy batch pair))))
       (error
        (push job (zr-shadowfile--batch-failed batch))
        (message "Cannot copy %s: %s" (cdr pair) (error-message-string error))))
      (when zr-shadowfile--state-dirty
        (condition-case err (zr-shadowfile--write-state)
          (error (message "Cannot save pending copies: %s" (error-message-string err))))))))

(defun zr-shadowfile--schedule-next (batch)
  "Continue BATCH from the event loop after a completed transfer."
  (when (and (eq batch zr-shadowfile--batch)
             (not (zr-shadowfile--batch-done batch))
             (not (zr-shadowfile--batch-job batch))
             (not (zr-shadowfile--batch-timer batch)))
    (setf (zr-shadowfile--batch-timer batch)
          (run-at-time 0 nil #'zr-shadowfile--next-copy batch))))

(defun zr-shadowfile--next-copy (batch)
  "Run synchronous tasks in BATCH until an asynchronous task starts."
  (when (eq batch zr-shadowfile--batch)
    (when-let* ((timer (zr-shadowfile--batch-timer batch))) (cancel-timer timer))
    (setf (zr-shadowfile--batch-timer batch) nil)
    (condition-case err
        (while (and (eq batch zr-shadowfile--batch)
                    (zr-shadowfile--batch-tasks batch)
                    (not (zr-shadowfile--batch-job batch))
                    (not (zr-shadowfile--batch-timer batch)))
          (let* ((pair (pop (zr-shadowfile--batch-tasks batch)))
                 (task (gethash pair zr-shadowfile--pending)))
            (when (and task
                       (or (not (zr-shadowfile--task-deadline task))
                           (<= (zr-shadowfile--task-deadline task) (float-time))))
              (let ((job (cons pair (zr-shadowfile--task-revision task)))
                    (automatic (not (null (zr-shadowfile--task-deadline task))))
                    (policy (copy-zr-shadowfile--task task))
                    fingerprint)
                (setf (zr-shadowfile--batch-job batch) job)
                (condition-case err
                    (progn
                      (zr-shadowfile--cancel-task-timer task)
                      (when (zr-shadowfile--task-deadline task)
                        (setf (zr-shadowfile--task-deadline task) nil
                              (zr-shadowfile--task-ready task) nil)
                        (setq zr-shadowfile--state-dirty t))
                      (when zr-shadowfile--state-dirty (zr-shadowfile--write-state))
                      (setq fingerprint
                            (unless (and (zr-shadowfile--async-copy-p pair)
                                         (file-remote-p (car pair)))
                              (zr-shadowfile--fingerprint (car pair))))
                      (if (zr-shadowfile--async-copy-p pair)
                          (progn
                            (require 'zr-tramp-webdav)
                            (when (zr-shadowfile--task-encrypt policy)
                              (let ((snapshot (zr-shadowfile--encrypted-snapshot pair policy automatic)))
                                (unless (and (eq batch zr-shadowfile--batch)
                                             (eq job (zr-shadowfile--batch-job batch)))
                                  (delete-file snapshot)
                                  (signal 'file-error '("Copy cancelled during encryption")))
                                (setf (zr-shadowfile--batch-snapshot batch) snapshot)))
                            (let* (version
                                   (options (zr-shadowfile--copy-options
                                             pair policy automatic
                                             (lambda (result) (setq version result))))
                                   (cancel
                                    (with-current-buffer
                                        (cond ((buffer-live-p (zr-shadowfile--task-buffer task))
                                               (zr-shadowfile--task-buffer task))
                                              ((buffer-live-p (zr-shadowfile--batch-buffer batch))
                                               (zr-shadowfile--batch-buffer batch))
                                              (t (current-buffer)))
                                      (apply #'zr-tramp-webdav-copy-file-async
                                             (or (zr-shadowfile--batch-snapshot batch) (car pair))
                                             (cdr pair)
                                             (lambda (success error)
                                               (zr-shadowfile--complete-copy
                                                batch job success error automatic fingerprint version
                                                (zr-shadowfile--task-encrypt policy))
                                               (zr-shadowfile--schedule-next batch))
                                             (when options (list options))))))
                              (when (eq job (zr-shadowfile--batch-job batch))
                                (setf (zr-shadowfile--batch-cancel batch) cancel))))
                        (let* ((zr-shadowfile--copy-automatic automatic)
                               (version (zr-shadowfile--copy-file pair)))
                          (zr-shadowfile--complete-copy batch job t nil automatic fingerprint
                                                        version (zr-shadowfile--task-encrypt policy)))))
                  (error (zr-shadowfile--complete-copy batch job nil err automatic)))))))
      (quit (zr-shadowfile--stop-batch) (signal (car err) (cdr err))))
    (when (and (eq batch zr-shadowfile--batch)
               (not (zr-shadowfile--batch-tasks batch))
               (not (zr-shadowfile--batch-job batch)))
      (when-let* ((timer (zr-shadowfile--batch-timer batch))) (cancel-timer timer))
      (setf (zr-shadowfile--batch-timer batch) nil
            (zr-shadowfile--batch-done batch) t)
      (setq zr-shadowfile--batch nil)
      (message "Copied %d files; %d copies pending"
               (zr-shadowfile--batch-copied batch) (hash-table-count zr-shadowfile--pending)))))

(defun zr-shadowfile--stop-batch ()
  "Stop the current batch, retaining all unconfirmed pending copies."
  (when-let* ((batch zr-shadowfile--batch))
    ;; Invalidate callbacks before cancelling the transport.
    (setq zr-shadowfile--batch nil)
    (setf (zr-shadowfile--batch-done batch) t
          (zr-shadowfile--batch-job batch) nil)
    (when-let* ((timer (zr-shadowfile--batch-timer batch))) (cancel-timer timer))
    (when-let* ((cancel (zr-shadowfile--batch-cancel batch))) (funcall cancel))
    (zr-shadowfile--delete-snapshot batch)
    (setf (zr-shadowfile--batch-timer batch) nil
          (zr-shadowfile--batch-cancel batch) nil)))

(defun zr-shadowfile--start-batch (copies noquery &optional automatic)
  "Ask about COPIES and add them to a serial batch, honoring NOQUERY.
AUTOMATIC accepts only tasks whose saved deadlines have elapsed."
  (let (selected)
    (unwind-protect
        (map-y-or-n-p
         (lambda (pair)
           (when-let* ((task (gethash pair zr-shadowfile--pending))
                       ((or (not automatic)
                            (and (numberp (zr-shadowfile--task-async task))
                                 (zr-shadowfile--task-deadline task)
                                 (<= (zr-shadowfile--task-deadline task) (float-time))))))
             (and (or (and (zr-shadowfile--async-copy-p pair) (file-remote-p (car pair)))
                      (zr-shadowfile--source-exists-p pair))
                  (or noquery zr-shadowfile-noquery
                      (zr-shadowfile--task-deadline task)
                      (and zr-shadowfile--batch
                           (or (member pair (zr-shadowfile--batch-tasks zr-shadowfile--batch))
                               (equal pair (car (zr-shadowfile--batch-job zr-shadowfile--batch)))))
                      (format "Copy %s to %s? " (car pair) (cdr pair))))))
         (lambda (pair)
           (push pair selected)
           (unless automatic
             (let ((task (gethash pair zr-shadowfile--pending)))
               (zr-shadowfile--cancel-task-timer task)
               (when (zr-shadowfile--task-deadline task)
                 (setf (zr-shadowfile--task-deadline task) nil
                       (zr-shadowfile--task-ready task) nil)
                 (setq zr-shadowfile--state-dirty t))
               (setf (zr-shadowfile--task-buffer task) (current-buffer))))
           t)
         copies '("file" "files" "copy"))
      (zr-shadowfile--write-state))
    (let ((batch (or zr-shadowfile--batch
                     (zr-shadowfile--make-batch :buffer (current-buffer)))))
      (dolist (pair (nreverse selected)) (zr-shadowfile--queue-copy batch pair))
      (setq zr-shadowfile--batch batch)
      (unless (zr-shadowfile--batch-job batch) (zr-shadowfile--next-copy batch))
      (unless (zr-shadowfile--batch-done batch)
        (message "Copying %d files in background" (length (zr-shadowfile--batch-copies batch))))
      batch)))

;;;###autoload
(defun zr-shadowfile-copy-files (&optional noquery)
  "Copy pending files, asking unless NOQUERY or `zr-shadowfile-noquery' is set.
With a prefix argument, copy without asking.  Copy the saved disk bytes,
create destination parent directories, and retain failed or skipped tasks.
Copies are synchronous unless their rule's :async requests background
local/WebDAV copying.  Explicit copying bypasses automatic save delays.
Return a batch for `zr-shadowfile-wait', adding tasks to any active batch
without duplicating in-flight copies.  Sources are checked asynchronously
only when their tasks request and support background copies."
  (interactive "P")
  (unless zr-shadowfile-mode (zr-shadowfile-mode 1))
  (zr-shadowfile--start-batch (zr-shadowfile--pending-copies) noquery))

;;;###autoload
(defun zr-shadowfile-wait (&optional batch timeout)
  "Wait for BATCH or the active batch, returning its successful copy count.
With TIMEOUT, stop unfinished work after that many seconds, keeping tasks
pending.  Quitting also stops the batch and preserves unconfirmed copies."
  (interactive)
  (let ((batch (or batch zr-shadowfile--batch))
        (deadline (when timeout (+ (float-time) timeout))))
    (if (not batch) 0
      (save-excursion
        (unwind-protect
            (progn
              (while (and (not (zr-shadowfile--batch-done batch))
                          (or (not deadline) (< (float-time) deadline)))
                (accept-process-output nil 0.05))
              (unless (zr-shadowfile--batch-done batch)
                (message "Copy wait timed out; unfinished copies remain pending"))
              (zr-shadowfile--batch-copied batch))
          (unless (zr-shadowfile--batch-done batch) (zr-shadowfile--stop-batch)))))))

;;;###autoload
(defun zr-shadowfile-cancel (&optional all)
  "Cancel selected pending copies and their active transfers.
With a prefix argument ALL, cancel every pending copy."
  (interactive "P")
  (unless zr-shadowfile-mode (zr-shadowfile-mode 1))
  (let ((cancelled 0))
    (unwind-protect
        (map-y-or-n-p
         (lambda (pair) (or all (format "Cancel copying %s to %s? " (car pair) (cdr pair))))
         (lambda (pair)
           (when-let* ((task (gethash pair zr-shadowfile--pending)))
             (zr-shadowfile--cancel-task-timer task))
           (remhash pair zr-shadowfile--pending)
           (setq zr-shadowfile--state-dirty t)
           (when-let* ((batch zr-shadowfile--batch))
             (setf (zr-shadowfile--batch-tasks batch)
                   (cl-remove pair (zr-shadowfile--batch-tasks batch) :test #'equal))
             (when (equal pair (car (zr-shadowfile--batch-job batch)))
               (let ((cancel (zr-shadowfile--batch-cancel batch)))
                 (setf (zr-shadowfile--batch-job batch) nil
                       (zr-shadowfile--batch-cancel batch) nil)
                 (when cancel (funcall cancel))
                 (zr-shadowfile--delete-snapshot batch)))
             (zr-shadowfile--schedule-next batch))
           (cl-incf cancelled) t)
         (zr-shadowfile--pending-copies) '("copy" "copies" "cancel"))
      (zr-shadowfile--write-state))
    (when (and zr-shadowfile--batch
               (not (zr-shadowfile--batch-tasks zr-shadowfile--batch))
               (not (zr-shadowfile--batch-job zr-shadowfile--batch)))
      (zr-shadowfile--next-copy zr-shadowfile--batch))
    cancelled))

(defun zr-shadowfile--query-exit ()
  "Wait for offered copies, asking before exiting with remaining tasks."
  (let (proceed)
    (unwind-protect
        (let ((zr-shadowfile--inhibit-automatic t))
          (zr-shadowfile--cancel-timers)
          (setq proceed
                (if (not zr-shadowfile-copy-on-exit)
                    (progn (zr-shadowfile--stop-batch) (zr-shadowfile--write-state) t)
                  (unless (and (numberp zr-shadowfile-exit-timeout)
                               (> zr-shadowfile-exit-timeout 0))
                    (user-error "Exit copy timeout must be positive"))
                  (let ((batch zr-shadowfile--batch)
                        (timeout zr-shadowfile-exit-timeout))
                    (when batch
                      (let ((started (float-time)))
                        (zr-shadowfile-wait batch timeout)
                        (setq timeout (- timeout (- (float-time) started)))))
                    ;; Skip failed revisions we just waited for, but offer
                    ;; later saves, including files copied earlier in the batch.
                    (let ((failed (when batch (zr-shadowfile--batch-failed batch))))
                      (when-let* ((copies (cl-remove-if
                                           (lambda (pair)
                                             (eql (zr-shadowfile--task-revision
                                                   (gethash pair zr-shadowfile--pending))
                                                  (cdr (assoc pair failed))))
                                           (zr-shadowfile--pending-copies)))
                                  ((> timeout 0)))
                        (zr-shadowfile-wait (zr-shadowfile--start-batch copies nil) timeout)))
                    (zr-shadowfile--write-state)
                    (or (zerop (hash-table-count zr-shadowfile--pending))
                        (yes-or-no-p
                         (format "%d copies remain pending.  Exit Emacs anyway? "
                                 (hash-table-count zr-shadowfile--pending))))))))
      (unless proceed (zr-shadowfile--schedule-pending)))))

(defun zr-shadowfile--kill-emacs ()
  "Stop background work and persist tasks without network requests or queries."
  (let ((inhibit-quit t)
        (zr-shadowfile--inhibit-automatic t))
    (unwind-protect
        (progn
          (zr-shadowfile--cancel-timers)
          (zr-shadowfile--stop-batch)
          (zr-shadowfile--write-state))
      (zr-shadowfile--unlock-state-file))))

(defun zr-shadowfile--unlock-state-file ()
  "Release the multisession writer lock only if this Emacs owns it."
  ;; C file locking reads this variable directly despite its obsolescence.
  (with-suppressed-warnings ((obsolete system-name))
    (let ((system-name zr-shadowfile--state-system-name))
      (when (and zr-shadowfile--state-lock-file
                 (eq t (file-locked-p zr-shadowfile--state-lock-file)))
        (unlock-file zr-shadowfile--state-lock-file)))))

(defun zr-shadowfile--disable ()
  "Stop this mode, flush state, remove its hooks, and release its writer lock."
  (let ((zr-shadowfile--inhibit-automatic t))
    (unwind-protect
        (progn
          (zr-shadowfile--cancel-timers)
          (zr-shadowfile--stop-batch)
          (when (and zr-shadowfile--active zr-shadowfile--state-dirty)
            (zr-shadowfile--write-state)))
      (remove-hook 'after-save-hook #'zr-shadowfile--after-save)
      (remove-hook 'kill-emacs-query-functions #'zr-shadowfile--query-exit)
      (remove-hook 'kill-emacs-hook #'zr-shadowfile--kill-emacs)
      (zr-shadowfile--unlock-state-file)
      (setq zr-shadowfile--active nil zr-shadowfile--state nil
            zr-shadowfile--state-directory nil zr-shadowfile--state-lock-file nil
            zr-shadowfile--state-system-name nil))))

;;;###autoload
(define-minor-mode zr-shadowfile-mode
  "Queue file and directory copies globally according to `zr-shadowfile-rules'.
Successful saves queue and persist tasks.  C-x 4 s copies their saved disk
bytes synchronously unless :async opts into background local/WebDAV copying.
Numeric :async settings automatically copy after the last save's delay.
Rules with :queue-on-enable t also scan their sources incrementally on
activation; the default does not scan.  Pending tasks and successful source
versions persist through multisession unless `zr-shadowfile-persist-state'
is nil.  Directory scans compare modification times and sizes.
Exiting offers and waits for copies when `zr-shadowfile-copy-on-exit' is set,
asking if any remain pending.  Disabling stops copies and timers,
retaining pending tasks."
  :global t
  :group 'zr-shadowfile
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-x 4 s") #'zr-shadowfile-copy-files)
            map)
  (if zr-shadowfile-mode
      (unless zr-shadowfile--active
        (condition-case err
            (let ((rules (zr-shadowfile--rules)))
              (when (and zr-shadowfile-persist-state user-init-file)
                (setq zr-shadowfile--state-system-name (zr-shadowfile--machine-key)
                      zr-shadowfile--state-directory
                      (file-name-as-directory
                       (zr-shadowfile--expand-path multisession-directory)))
                (when (file-remote-p zr-shadowfile--state-directory)
                  (user-error "Shadow copy multisession storage must be local"))
                (make-directory zr-shadowfile--state-directory t)
                (setq zr-shadowfile--state-lock-file
                      (expand-file-name
                       (concat "zr-shadowfile-"
                               (secure-hash 'sha256 zr-shadowfile--state-system-name) ".lock")
                       zr-shadowfile--state-directory))
                (with-suppressed-warnings ((obsolete system-name))
                  (let ((system-name zr-shadowfile--state-system-name)
                        (create-lockfiles t))
                    (when (stringp (file-locked-p zr-shadowfile--state-lock-file))
                      (user-error "Shadow copy state is locked by another Emacs"))
                    (lock-file zr-shadowfile--state-lock-file)))
                (setq zr-shadowfile--state (zr-shadowfile--make-state)))
              (zr-shadowfile--read-state)
              (zr-shadowfile--prune-missing-sources)
              (zr-shadowfile--queue-on-enable rules)
              (when zr-shadowfile--state-dirty (zr-shadowfile--write-state))
              (add-hook 'after-save-hook #'zr-shadowfile--after-save)
              (add-hook 'kill-emacs-query-functions #'zr-shadowfile--query-exit)
              (add-hook 'kill-emacs-hook #'zr-shadowfile--kill-emacs)
              (setq zr-shadowfile--active t)
              (zr-shadowfile--schedule-pending))
          (error
           (setq zr-shadowfile-mode nil)
           (zr-shadowfile--disable)
           (signal (car err) (cdr err)))))
    (zr-shadowfile--disable)))

(defun zr-shadowfile-unload-function ()
  "Disable directory copying before unloading this library."
  (zr-shadowfile-mode -1)
  nil)

(provide 'zr-shadowfile)
;;; zr-shadowfile.el ends here
