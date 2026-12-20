;;; dired-clipboard-test-clipboard.el --- Clipboard priority and kill ring fallback -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

(ert-deftest dired-clipboard-files-from-clipboard-falls-back-after-missing-files ()
  "Paste falls through when a backend returns paths Emacs cannot see."
  (let* ((existing (make-temp-file "dired-clipboard-test"))
         (missing (concat existing "-missing"))
         (kill-ring (list existing))
         (kill-ring-yank-pointer kill-ring)
         (dired-clipboard-file-clipboard-backends '(backend))
         (dired-clipboard-file-clipboard-backend-alist
          (list (list 'backend :paste (lambda () (list missing))))))
    (unwind-protect
        (should (equal (dired-clipboard--content-from-clipboard)
                       (list :operation 'copy :files (list existing))))
      (delete-file existing))))

(ert-deftest dired-clipboard-stops-after-first-usable-format ()
  "Stop querying the clipboard once a provider returns existing paths."
  (ert-with-temp-file file
    (let* ((content (list :operation 'cut :files (list file)))
           requests
           (dired-clipboard-file-clipboard-backends '(native later))
           (dired-clipboard-file-clipboard-backend-alist
            (list (list 'native :paste-content (lambda () content)
                        :paste (lambda () (push 'paste requests) nil))
                  (list 'later :paste (lambda () (push 'later requests) nil))))
           (interprogram-paste-function
            (lambda () (push 'interprogram-paste requests) nil)))
      (cl-letf (((symbol-function 'gui-get-selection)
                 (lambda (_selection type)
                   (push type requests)
                   (when (eq type 'x-special/gnome-copied-files)
                     (concat "cut\n" (dired-clipboard--file-to-uri file))))))
        (should (equal (dired-clipboard--content-from-clipboard) content))
        (should-not requests)
        (let ((dired-clipboard-file-clipboard-backends nil))
          (should (equal (dired-clipboard--content-from-clipboard) content))
          (should (equal requests '(x-special/gnome-copied-files))))))))

(ert-deftest dired-clipboard-stops-after-first-usable-fallback ()
  "Query only the formats needed to find usable clipboard files."
  (ert-with-temp-file file
    (let ((dired-clipboard-file-clipboard-backends nil)
          (uri (dired-clipboard--file-to-uri file))
          (gnome 'x-special/gnome-copied-files)
          (mate 'x-special/mate-copied-files))
      (pcase-dolist (`(,targets ,payload ,operation)
                     `(((,gnome ,mate) ,(concat "cut\n" uri) cut)
                       ((,gnome ,mate UTF8_STRING)
                        ,(concat "x-special/nautilus-clipboard\ncut\n" uri) copy)
                       ((,gnome ,mate UTF8_STRING STRING text/uri-list)
                        ,uri copy)))
        (let ((available (car (last targets)))
              requests)
          (cl-letf (((symbol-function 'gui-get-selection)
                     (lambda (_selection type)
                       (push type requests)
                       (cond ((eq type gnome) (concat "copy\n" uri "-missing"))
                             ((eq type available) payload))))
                    ((symbol-function 'current-kill)
                     (lambda (&rest _) (push 'current-kill requests) nil)))
            (should (equal (dired-clipboard--content-from-clipboard)
                           (list :operation operation :files (list file))))
            (should (equal (reverse requests) targets))))))))

(ert-deftest dired-clipboard-content-from-kill-ring-preserves-cut ()
  "Dired-to-Dired cut falls back through the kill ring."
  (let* ((file (make-temp-file "dired-clipboard-test"))
         (text (copy-sequence file))
         (kill-ring-yank-pointer nil))
    (unwind-protect
        (progn
          (add-text-properties
           0 (length text)
           '(dired-clipboard-operation cut)
           text)
          (let ((kill-ring (list text))
                (dired-clipboard-file-clipboard-backends nil))
            (should (equal (dired-clipboard--content-from-clipboard)
                           (list :operation 'cut :files (list file))))))
      (delete-file file))))

(ert-deftest dired-clipboard-paste-prefers-native-copy-to-stale-cut ()
  (let* ((directory (make-temp-file "dired-clipboard-test" t))
         (source (expand-file-name "source" directory))
         (target (expand-file-name "target" directory))
         (kill-ring (list (propertize source 'dired-clipboard-operation 'cut)))
         (kill-ring-yank-pointer nil)
         (interprogram-paste-function nil)
         (dired-clipboard-file-clipboard-backends '(backend))
         (dired-clipboard-file-clipboard-backend-alist
          (list (list 'backend :paste-content
                      (lambda () (list :operation 'copy :files (list source))))))
         (buffer nil))
    (unwind-protect
        (progn
          (write-region "clipboard test" nil source)
          (make-directory target)
          (setq buffer (dired-noselect target))
          (with-current-buffer buffer
            (dired-clipboard-paste))
          (should (file-exists-p source))
          (should (file-exists-p (expand-file-name "source" target))))
      (when buffer
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest dired-clipboard-paste-reports-distinct-missing-sources ()
  "Copy available files and count each missing path only once."
  (dired-clipboard-tests--with-file
    (let ((missing (file-name-concat dir "missing")))
      (kill-new (string-join (list file missing file missing) "\n"))
      (ert-with-message-capture messages
        (dired-clipboard-paste)
        (should (file-exists-p (file-name-concat dir "example copy.txt")))
        (should (member "Skipped 1 missing source" (split-string messages "\n")))))))

(ert-deftest dired-clipboard-cut-reports-missing-sources ()
  "Move the available source and report both missing paths."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let ((path (file-name-concat source "move.txt")))
        (write-region "move" nil path)
        (kill-new (propertize (string-join (list path (concat path ".a")
                                                 (concat path ".b")) "\n")
                              'dired-clipboard-operation 'cut))
        (ert-with-message-capture messages
          (dired-clipboard-paste)
          (should-not (file-exists-p path))
          (should (file-exists-p (file-name-concat dir "move.txt")))
          (should (member "Skipped 2 missing sources" (split-string messages "\n"))))))))

(ert-deftest dired-clipboard-paste-ignores-missing-sources-from-unused-backend ()
  "A discarded clipboard format must not contribute to the skip count."
  (dired-clipboard-tests--with-file
    (let ((dired-clipboard-file-clipboard-backends '(backend))
          (dired-clipboard-file-clipboard-backend-alist
           (list (list 'backend :paste (lambda () (list (concat file ".missing")))))))
      (kill-new file)
      (ert-with-message-capture messages
        (dired-clipboard-paste)
        (should (file-exists-p (file-name-concat dir "example copy.txt")))
        (should-not (string-match-p "missing source" messages))))))

(ert-deftest dired-clipboard-image-blocks-stale-cut ()
  "An image on the clipboard supersedes an earlier Dired cut."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (dired-clipboard-cut)
      (with-current-buffer (dired-noselect target)
        (unwind-protect
            (cl-letf (((symbol-function 'gui-get-selection)
                       (lambda (_selection type)
                         (when (eq type 'TARGETS) [image/png]))))
              (should-error (dired-clipboard-paste) :type 'user-error)
              (should (file-exists-p file))
              (should-not (file-exists-p (expand-file-name "example.txt" target))))
          (kill-buffer))))))

(ert-deftest dired-clipboard-missing-selection-blocks-stale-cut ()
  "Missing external files must not cause an older cut to move."
  (dired-clipboard-tests--with-file
    (let ((target (expand-file-name "target" dir))
          (missing (expand-file-name "missing" dir)))
      (make-directory target)
      (dired-clipboard-cut)
      (with-current-buffer (dired-noselect target)
        (unwind-protect
            (dolist (uri (list (dired-clipboard--file-to-uri missing)
                               "file:../example.txt"))
              (cl-letf (((symbol-function 'gui-get-selection)
                         (lambda (_selection type)
                           (when (eq type 'text/uri-list) uri))))
                (should-error (dired-clipboard-paste) :type 'user-error)
                (should (file-exists-p file))
                (should-not (file-exists-p (expand-file-name "example.txt" target)))))
          (kill-buffer))))))

(ert-deftest dired-clipboard-missing-backend-blocks-stale-cut ()
  "A native file selection also supersedes an older cut."
  (dired-clipboard-tests--with-file
    (dired-clipboard-cut)
    (let ((dired-clipboard-file-clipboard-backends '(backend))
          (dired-clipboard-file-clipboard-backend-alist
           (list (list 'backend :paste
                       (lambda () (list (expand-file-name "missing" dir)))))))
      (should-error (dired-clipboard-paste) :type 'user-error))))

(ert-deftest dired-clipboard-paste-ignores-rotated-yank-pointer ()
  "Rotating the yank pointer to an older cut must not move that file."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((other (file-name-concat dir "other.txt")))
        (dired-clipboard-cut)
        (write-region "other" nil other)
        (revert-buffer)
        (should (dired-goto-file other))
        (dired-clipboard-copy)
        (current-kill 1)
        (with-current-buffer (dired-noselect target)
          (unwind-protect (dired-clipboard-paste) (kill-buffer)))
        (should (file-exists-p file))
        (should (file-exists-p other))
        (should (file-exists-p (file-name-concat target "other.txt")))
        (should-not (file-exists-p (file-name-concat target "example.txt")))))))

(provide 'dired-clipboard-test-clipboard)

;;; dired-clipboard-test-clipboard.el ends here
