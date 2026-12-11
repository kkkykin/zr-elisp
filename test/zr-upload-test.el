;;; zr-upload-test.el --- Tests for independent file uploads -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'zr-test-helpers)
(require 'org)
(eval-and-compile
  (load (expand-file-name "../zr-upload.el"
                          (file-name-directory
                           (or load-file-name
                               (bound-and-true-p byte-compile-current-file)
                               buffer-file-name)))
        nil 'nomessage))

(ert-deftest zr-upload-default-copies-url-without-inserting-text ()
  (zr-test-with-temp-directory
    (write-region "file" nil "file.txt" nil 'silent)
    (with-temp-buffer
      (insert "draft")
      (let* ((kill-ring nil)
             (zr-upload-backend-rules '((".*" custom)))
             (zr-upload-backends
              '((custom . (lambda (_file done)
                            (funcall done "https://example.test/file" nil)
                            #'ignore))))
             (job (zr-upload-file "file.txt")))
        (should (zr-upload-job-done job))
        (should (equal (zr-upload-job-url job) "https://example.test/file"))
        (should-not (zr-upload-job-error job))
        (should (equal (car kill-ring) "https://example.test/file"))
        (should (equal (buffer-string) "draft"))
        (should (file-exists-p "file.txt"))))))

(ert-deftest zr-upload-org-callback-inserts-at-tracked-position ()
  (zr-test-with-temp-directory
    (write-region "file" nil "file.txt" nil 'silent)
    (with-temp-buffer
      (org-mode)
      (insert "before after")
      (goto-char 8)
      (let* ((origin (current-buffer)) (position (copy-marker (point) t)) done
             (zr-upload-backend-rules '((".*" custom)))
             (zr-upload-backends `((custom . ,(lambda (_file callback)
                                              (setq done callback) #'ignore))))
             (job (zr-upload-file
                   "file.txt" :callback
                   (lambda (url reason)
                     (should-not reason)
                     (should (eq (current-buffer) origin))
                     (save-excursion
                       (goto-char position)
                       (insert (org-link-make-string url "file") " "))))))
        (goto-char (point-min)) (insert "new ")
        (with-temp-buffer (funcall done "https://example.test/file" nil))
        (should (equal (buffer-string)
                       "new before [[https://example.test/file][file]] after"))
        (should (zr-upload-job-done job))
        (should (file-exists-p "file.txt"))))))

(ert-deftest zr-upload-fallback-survives-origin-close-and-captures-options ()
  (zr-test-with-temp-directory
    (let ((file (expand-file-name "owned.txt"))
          (origin (generate-new-buffer " *upload-origin*"))
          (zr-upload-backend-rules '((".*" first first second)))
          (zr-upload-expiry-hours 6)
          (zr-upload-http-options '(:timeout 10))
          (zr-http-default-options '(:proxy nil))
          first second cancellations result calls job)
      (write-region "file" nil file nil 'silent)
      (unwind-protect
          (let ((zr-upload-backends
                 `((first . ,(lambda (_file done)
                               (push 'first calls)
                               (setq first done)
                               (lambda () (push 'first cancellations))))
                   (second . ,(lambda (path done)
                                (push 'second calls)
                                (should (equal path file))
                                (should (file-exists-p path))
                                (should (= zr-upload-expiry-hours 6))
                                (should (equal zr-upload-http-options '(:timeout 10)))
                                (should (equal zr-http-default-options '(:proxy nil)))
                                (setq second done)
                                (lambda () (push 'second cancellations)))))))
            (with-current-buffer origin
              (setq job (zr-upload-file file :temporary t
                                        :callback (lambda (url reason)
                                                    (push (list url reason) result)))))
            (kill-buffer origin)
            (setq zr-upload-expiry-hours 48 zr-upload-http-options '(:timeout 90)
                  zr-http-default-options '(:proxy inherit) zr-upload-backends nil)
            (with-temp-buffer (funcall first nil "Network failed"))
            (funcall first "https://example.test/stale" nil)
            (should-not (zr-upload-job-done job))
            (funcall second "https://example.test/backup" nil)
            (funcall second nil "Late failure")
            (should (equal calls '(second first)))
            (should (equal cancellations '(second first)))
            (should (equal result '(("https://example.test/backup" nil))))
            (should (equal (zr-upload-job-errors job) '("first: Network failed")))
            (should (zr-upload-job-done job))
            (should-not (file-exists-p file)))
        (when (buffer-live-p origin) (kill-buffer origin))))))

(ert-deftest zr-upload-cancel-notifies-once-and-cleans-owned-file ()
  (zr-test-with-temp-directory
    (write-region "file" nil "owned.txt" nil 'silent)
    (let* (done result (cancellations 0)
           (zr-upload-backends
            `((custom . ,(lambda (_file callback)
                           (setq done callback)
                           (lambda ()
                             (cl-incf cancellations)
                             (funcall done nil "Backend cancelled"))))))
           (job (zr-upload-file "owned.txt" :backend 'custom :temporary t
                                :callback (lambda (url reason) (push (list url reason) result)))))
      (zr-upload-cancel job)
      (zr-upload-cancel job)
      (funcall done "https://example.test/stale" nil)
      (should (= cancellations 1))
      (should (equal result '((nil "Upload cancelled"))))
      (should (zr-upload-job-done job))
      (should (equal (zr-upload-job-error job) "Upload cancelled"))
      (should-not (file-exists-p "owned.txt")))))

(ert-deftest zr-upload-startup-errors-release-owned-file ()
  (zr-test-with-temp-directory
    (dolist (hours '(1 0))
      (write-region "file" nil "owned.txt" nil 'silent)
      (let ((zr-upload-expiry-hours hours) contacted
            (zr-upload-backends '((unused . ignore))))
        (should-error (zr-upload-file
                       "owned.txt" :backend 'missing :temporary t
                       :callback (lambda (&rest _) (setq contacted t))) :type 'user-error)
        (should-not contacted)
        (should-not (file-exists-p "owned.txt"))))))

(ert-deftest zr-upload-loads-without-erc ()
  (with-temp-buffer
    (let ((status (call-process
                   invocation-name nil t nil "--batch" "-Q" "-L"
                   (file-name-directory (locate-library "zr-upload"))
                   "--eval"
                   "(progn (require 'zr-upload) (when (featurep 'erc) (error \"Loaded ERC\")) (princ \"independent\"))")))
      (should (eq status 0))
      (should (equal (buffer-string) "independent")))))

(provide 'zr-upload-test)
;;; zr-upload-test.el ends here
