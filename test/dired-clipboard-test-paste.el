;;; dired-clipboard-test-paste.el --- Destinations, recursive copies and overwrite policy -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

(ert-deftest dired-clipboard-paste-destination-renames-existing-file ()
  "Paste destination uses a copy-style name when a file exists."
  (let* ((directory (make-temp-file "dired-clipboard-test" t))
         (source (expand-file-name "example.txt" directory))
         (copy (expand-file-name "example copy.txt" directory))
         (second-copy (expand-file-name "example copy 2.txt" directory))
         (dired-clipboard-existing-file-policy 'rename))
    (unwind-protect
        (progn
          (write-region "" nil source)
          (should (equal (dired-clipboard--paste-destination source directory)
                         copy))
          (write-region "" nil copy)
          (should (equal (dired-clipboard--paste-destination source directory)
                         second-copy)))
      (delete-directory directory t))))

(ert-deftest dired-clipboard-paste-destination-renames-existing-directory ()
  "Paste destination uses a copy-style name for directories."
  (let* ((directory (make-temp-file "dired-clipboard-test" t))
         (source (expand-file-name "example.dir" directory))
         (copy (expand-file-name "example.dir copy" directory))
         (dired-clipboard-existing-file-policy 'rename))
    (unwind-protect
        (progn
          (make-directory source)
          (should (equal (dired-clipboard--paste-destination source directory)
                         copy)))
      (delete-directory directory t))))

(ert-deftest dired-clipboard-paste-destination-error-policy-keeps-name ()
  "The error policy leaves the destination name unchanged."
  (let* ((directory (make-temp-file "dired-clipboard-test" t))
         (source (expand-file-name "example.txt" directory))
         (dired-clipboard-existing-file-policy 'error))
    (unwind-protect
        (progn
          (write-region "" nil source)
          (should (equal (dired-clipboard--paste-destination source directory)
                         source)))
      (delete-directory directory t))))

(ert-deftest dired-clipboard-recursive-copies-inherit ()
  "Use Dired's recursive copy setting unless explicitly overridden."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (kill-new (directory-file-name dir))
      (with-current-buffer (dired-noselect target)
        (unwind-protect
            (let ((dired-recursive-copies nil)
                  (copy (file-name-concat
                         target (file-name-nondirectory (directory-file-name dir)))))
              (cl-letf (((symbol-function 'dired-log-summary) #'ignore))
                (dired-clipboard-paste))
              (should-not (file-exists-p copy))
              (let ((dired-clipboard-recursive-copies 'always))
                (dired-clipboard-paste))
              (should (file-exists-p (file-name-concat copy "example.txt"))))
          (kill-buffer))))))

(ert-deftest dired-clipboard-paste-local-preserve-time ()
  "Honor the destination's timestamp policy while keeping a source mark."
  (dired-clipboard-tests--with-file
    (let ((dired-copy-preserve-time t)
          (dired-clipboard-keep-marker t))
      (set-file-times file (seconds-to-time 946684800))
      (dired-mark 1)
      (kill-new file)
      (ert-with-temp-directory target
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (let ((copy (expand-file-name "example.txt" target)))
                (setq-local dired-copy-preserve-time nil)
                (dired-clipboard-paste)
                (should (file-newer-than-file-p copy file))
                (should (eq (dired-file-marker copy) ?*)))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-paste-local-dereference ()
  "Honor the destination's symlink policy with inherited source marks."
  (dired-clipboard-tests--with-file
    (let ((link (expand-file-name "link" dir))
          (dired-copy-dereference nil)
          (dired-clipboard-keep-marker 'inherit))
      (dired-clipboard-tests--symlink file link)
      (revert-buffer)
      (should (dired-goto-file link))
      (dired-mark 1)
      (kill-new link)
      (ert-with-temp-directory target
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (let ((copy (expand-file-name "link" target)))
                (setq-local dired-keep-marker-copy t
                            dired-copy-dereference t)
                (dired-clipboard-paste)
                (should (file-regular-p copy))
                (should-not (file-symlink-p copy))
                (should (eq (dired-file-marker copy) ?*)))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-directory-overwrite-declined ()
  "Declining a directory overwrite preserves its contents."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let* ((source (directory-file-name dir))
             (dest (file-name-concat target (file-name-nondirectory source)))
             (existing (file-name-concat dest "example.txt"))
             (dired-clipboard-existing-file-policy 'ask)
             (dired-clipboard-keep-marker 'inherit)
             (dired-clipboard-recursive-copies 'always)
             (dired-backup-overwrite nil))
        (make-directory dest)
        (write-region "old" nil existing)
        (kill-new source)
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?n))
                        ((symbol-function 'dired-log-summary) #'ignore))
                (setq-local dired-keep-marker-copy ?C)
                (dired-clipboard-paste)
                (should (equal (with-temp-buffer
                                 (insert-file-contents existing)
                                 (buffer-string))
                               "old"))
                (should-not (dired-file-marker dest)))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-directory-recursion-declined ()
  "Keep the target on refusal, then ask once on retry before backing it up."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let* ((source (directory-file-name dir))
             (dest (file-name-concat target (file-name-nondirectory source)))
             (dired-clipboard-existing-file-policy 'ask)
             (dired-clipboard-recursive-copies 'top)
             (answers (list nil t))
             (dired-backup-overwrite 'always)
             (backup-directory-alist nil)
             (version-control 'never))
        (make-directory dest)
        (write-region "old" nil (file-name-concat dest "old"))
        (kill-new source)
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?y))
                        ((symbol-function 'yes-or-no-p) (lambda (_) (pop answers)))
                        ((symbol-function 'dired-log-summary) #'ignore))
                (dired-clipboard-paste)
                (should (file-exists-p (file-name-concat dest "old")))
                (should-not (file-exists-p (make-backup-file-name dest)))
                (should-not (file-exists-p (file-name-concat dest "example.txt")))
                (should (equal answers '(t)))
                (dired-clipboard-paste)
                (should-not answers)
                (should (file-exists-p (file-name-concat dest "example.txt")))
                (should (file-exists-p (file-name-concat (make-backup-file-name dest)
                                                         "old"))))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-directory-overwrite-backup ()
  "Back up the existing directory and paste its replacement in place."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let* ((source (directory-file-name dir))
             (dest (file-name-concat target (file-name-nondirectory source)))
             (dired-clipboard-existing-file-policy 'ask)
             (dired-clipboard-keep-marker nil)
             (dired-clipboard-recursive-copies 'always)
             (dired-backup-overwrite 'always)
             (backup-directory-alist nil)
             (version-control 'never))
        (make-directory dest)
        (write-region "old" nil (file-name-concat dest "old"))
        (kill-new source)
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?y)))
                (dired-clipboard-paste)
                (should (file-exists-p (file-name-concat dest "example.txt")))
                (should (file-exists-p (file-name-concat (make-backup-file-name dest)
                                                         "old")))
                (should-not (file-exists-p (file-name-concat dest "old"))))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-paste-marked-directory-over-existing ()
  "Merge a marked directory without nesting it inside its namesake."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((source (file-name-concat dir "folder"))
            (dest (file-name-concat target "folder"))
            (dired-clipboard-keep-marker t)
            (dired-clipboard-existing-file-policy 'ask)
            (dired-backup-overwrite nil))
        (make-directory source)
        (make-directory dest)
        (write-region "new" nil (file-name-concat source "new"))
        (write-region "old" nil (file-name-concat dest "old"))
        (revert-buffer)
        (should (dired-goto-file source))
        (dired-mark 1)
        (kill-new source)
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?!)))
                (setq-local dired-recursive-copies 'always)
                (dired-clipboard-paste)
                (should (file-exists-p (file-name-concat dest "new")))
                (should (file-exists-p (file-name-concat dest "old")))
                (should (eq (dired-file-marker dest) ?*)))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-paste-literal-tilde ()
  "Paste a file named ~ under its literal name."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/~" dir)))
      (make-directory (file-name-directory source))
      (write-region "source" nil source)
      (kill-new source)
      (dired-clipboard-paste)
      (should (file-regular-p (file-name-concat dir "~"))))))

(ert-deftest dired-clipboard-paste-into-descendant ()
  "Reject the entire batch before changing a file or backing up a target."
  (dired-clipboard-tests--with-file
    (let* ((source (file-name-concat dir "src"))
           (target (file-name-concat source "sub"))
           (existing (file-name-concat target "src"))
           (dired-clipboard-existing-file-policy 'ask)
           (dired-backup-overwrite 'always)
           (backup-directory-alist nil)
           (version-control 'never))
      (make-directory target t)
      (write-region "old" nil existing)
      (with-current-buffer (dired-noselect target)
        (unwind-protect
            (cl-letf (((symbol-function 'dired-query) (lambda (&rest _) t)))
              (dolist (operation '(cut copy))
                (dired-clipboard--copy-files (list file source) operation)
                (should-error (dired-clipboard-paste) :type 'user-error)
                (should (file-exists-p file))
                (should-not (file-exists-p (file-name-concat target "example.txt")))
                (should (file-regular-p existing))
                (should-not (file-exists-p (make-backup-file-name existing)))))
          (kill-buffer))))))

(ert-deftest dired-clipboard-cut-in-place ()
  "Pasting a cut file in its own directory leaves its name unchanged."
  (dired-clipboard-tests--with-file
    (dired-clipboard-cut)
    (dired-clipboard-paste)
    (should (file-exists-p file))
    (should-not (file-exists-p (expand-file-name "example copy.txt" dir)))))

(ert-deftest dired-clipboard-copy-in-place ()
  "Copying in place still creates a uniquely named file."
  (dired-clipboard-tests--with-file
    (dired-clipboard-copy)
    (dired-clipboard-paste)
    (should (file-exists-p file))
    (should (file-exists-p (expand-file-name "example copy.txt" dir)))))

(ert-deftest dired-clipboard-paste-asks-before-overwrite ()
  "Both ask and the legacy error policy allow declining an overwrite."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/example.txt" dir)))
      (make-directory (file-name-directory source))
      (write-region "other" nil source)
      (kill-new source)
      (dolist (policy '(ask error))
        (let ((dired-clipboard-existing-file-policy policy)
              queried)
          (cl-letf (((symbol-function 'dired-query)
                     (lambda (_var _prompt target)
                       (setq queried target)
                       nil)))
            (dired-clipboard-paste))
          (should (equal queried file))
          (should (equal (with-temp-buffer
                           (insert-file-contents file)
                           (buffer-string))
                         "source")))))))

(ert-deftest dired-clipboard-cut-conflicting-name ()
  "Moving from another directory still resolves name collisions."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/example.txt" dir)))
      (make-directory (file-name-directory source))
      (write-region "other" nil source)
      (kill-new (propertize source 'dired-clipboard-operation 'cut))
      (dired-clipboard-paste)
      (should-not (file-exists-p source))
      (should (file-exists-p file))
      (should (file-exists-p (expand-file-name "example copy.txt" dir))))))

(provide 'dired-clipboard-test-paste)

;;; dired-clipboard-test-paste.el ends here
