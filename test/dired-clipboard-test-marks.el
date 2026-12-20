;;; dired-clipboard-test-marks.el --- Dired marks and shared overwrite answers -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

(ert-deftest dired-clipboard-paste-markers ()
  "Inherit Dired's operation-specific marks unless explicitly overridden."
  (pcase-dolist (`(,operation ,setting ,expected)
                 '((copy inherit ?K)
                   (cut inherit ?R)
                   (copy nil ?\s)
                   (cut ?X ?X)))
    (dired-clipboard-tests--with-file
      (let ((source (expand-file-name "other/example.txt" dir)))
        (make-directory (file-name-directory source))
        (write-region "other" nil source)
        (kill-new (propertize source 'dired-clipboard-operation operation))
        (let ((dired-keep-marker-copy ?K)
              (dired-keep-marker-rename ?R)
              (dired-clipboard-keep-marker setting))
          (dired-clipboard-paste))
        (should (dired-goto-file (expand-file-name "example copy.txt" dir)))
        (should (eq (char-after (line-beginning-position)) expected))))))

(ert-deftest dired-clipboard-cut-preserves-source-mark ()
  "Move the preceding two files and keep each file's mark."
  (dired-clipboard-tests--with-file
    (let ((first (expand-file-name "a.txt" dir))
          (second (expand-file-name "b.txt" dir))
          (target (expand-file-name "target" dir))
          (dired-keep-marker-rename t))
      (write-region "a" nil first)
      (write-region "b" nil second)
      (make-directory target)
      (revert-buffer)
      (dired-goto-file first)
      (dired-mark 1)
      (dired-goto-file file)
      (let ((current-prefix-arg -2))
        (call-interactively #'dired-clipboard-cut))
      (with-current-buffer (dired-noselect target)
        (unwind-protect
            (progn
              (dired-clipboard-paste)
              (should (file-exists-p file))
              (should-not (file-exists-p first))
              (should-not (file-exists-p second))
              (should (eq (dired-file-marker (expand-file-name "a.txt" target))
                          ?*))
              (should (dired-goto-file (expand-file-name "b.txt" target)))
              (should (eq (char-after (line-beginning-position)) ?\s)))
          (kill-buffer))))))

(ert-deftest dired-clipboard-paste-preserves-marks-across-buffers ()
  "Keep each source mark when copying or moving files with conflicting names."
  (dolist (operation '(copy cut))
    (dired-clipboard-tests--with-file
      (let ((other (expand-file-name "other" dir))
            (target (expand-file-name "target" dir))
            (second (expand-file-name "other/example.txt" dir))
            (plain (expand-file-name "other/plain.txt" dir))
            (dired-keep-marker-rename t)
            (dired-keep-marker-copy t))
        (make-directory other)
        (make-directory target)
        (write-region "existing" nil (expand-file-name "example.txt" target))
        (write-region "second" nil second)
        (write-region "plain" nil plain)
        (let ((dired-marker-char ?A)) (dired-mark 1))
        (let ((source-buffer (dired-noselect other))
              (target-buffer (dired-noselect target)))
          (unwind-protect
              (progn
                (with-current-buffer source-buffer
                  (should (dired-goto-file second))
                  (let ((dired-marker-char ?B)) (dired-mark 1)))
                (kill-new (propertize (string-join (list file second plain) "\n")
                                      'dired-clipboard-operation operation))
                (with-current-buffer target-buffer
                  (cl-letf (((symbol-function 'dired-query)
                             (lambda (&rest args) (ert-fail args))))
                    (dired-clipboard-paste))
                  (pcase-dolist (`(,name ,mark)
                                 '(("example.txt" ?\s)
                                   ("example copy.txt" ?A)
                                   ("example copy 2.txt" ?B)
                                   ("plain.txt" ?\s)))
                    (should (dired-goto-file (expand-file-name name target)))
                    (should (eq (char-after (line-beginning-position)) mark)))))
            (kill-buffer source-buffer)
            (kill-buffer target-buffer)))))))

(ert-deftest dired-clipboard-paste-marks-before-local-hooks ()
  "Both Dired views see the source mark when their own hooks run."
  (dolist (operation '(copy cut))
    (dired-clipboard-tests--with-file
      (let* ((target (expand-file-name "target" dir))
             (to (expand-file-name "example.txt" target))
             (parent (current-buffer))
             (dired-clipboard-keep-marker t)
             parent-marks target-marks
             (parent-hooks
              (list (lambda ()
                      (push (char-after (line-beginning-position)) parent-marks))))
             (target-hooks
              (list (lambda ()
                      (push (char-after (line-beginning-position)) target-marks))
                    t)))
        (make-directory target)
        (let ((dired-marker-char ?A)) (dired-mark 1))
        (kill-new (propertize file 'dired-clipboard-operation operation))
        (dired-insert-subdir target)
        (setq-local dired-after-readin-hook parent-hooks)
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (progn
                (should-not (eq parent (current-buffer)))
                (setq-local dired-after-readin-hook target-hooks)
                (dired-clipboard-paste)
                (should (equal parent-marks '(?A)))
                (should (equal target-marks '(?A)))
                (should (eq dired-after-readin-hook target-hooks))
                (should (eq (dired-file-marker to) ?A))
                (with-current-buffer parent
                  (should (eq dired-after-readin-hook parent-hooks))
                  (should (eq (dired-file-marker to) ?A))))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-uniform-marks-use-one-dired-operation ()
  "Copy or move files with identical marks, including no marks, in one call."
  (dolist (operation '(copy cut))
    (dolist (mark '(?A nil))
      (dired-clipboard-tests--with-file
        (ert-with-temp-directory target
          (let* ((other (expand-file-name "other.txt" dir))
                 (files (list file other))
                 (dired-clipboard-keep-marker t)
                 (create (symbol-function 'dired-create-files))
                 calls)
            (write-region "other" nil other)
            (when mark
              (revert-buffer)
              (let ((dired-marker-char mark))
                (dolist (source files)
                  (should (dired-goto-file source))
                  (dired-mark 1))))
            (kill-new (propertize (string-join files "\n")
                                  'dired-clipboard-operation operation))
            (with-current-buffer (dired-noselect target)
              (unwind-protect
                  (cl-letf (((symbol-function 'dired-create-files)
                             (lambda (creator label sources destination &optional marker)
                               (push (list sources marker) calls)
                               (funcall create creator label sources destination marker))))
                    (dired-clipboard-paste)
                    (should (equal calls (list (list files mark))))
                    (dolist (source files)
                      (let ((to (file-name-concat target (file-name-nondirectory source))))
                        (should (file-exists-p to))
                        (should (eq (dired-file-marker to) mark))
                        (should (eq (file-exists-p source) (eq operation 'copy))))))
                (kill-buffer)))))))))

(ert-deftest dired-clipboard-mixed-marks-at-most-one-overwrite ()
  "Prompt only for actual conflicts when source marks differ."
  (dolist (policy '(ask error))
    (dolist (count '(0 1))
      (dired-clipboard-tests--with-file
        (ert-with-temp-directory target
          (let ((dired-clipboard-existing-file-policy policy)
                (dired-clipboard-keep-marker t)
                (dired-backup-overwrite nil)
                (other (file-name-concat dir "other"))
                (to (file-name-concat target "example.txt"))
                (prompts 0))
            (dired-mark 1)
            (write-region "other" nil other)
            (when (= count 1) (write-region "old" nil to))
            (kill-new (concat file "\n" other))
            (with-current-buffer (dired-noselect target)
              (unwind-protect
                  (cl-letf (((symbol-function 'read-char-choice)
                             (lambda (&rest _) (cl-incf prompts) ?y)))
                    (dired-clipboard-paste)
                    (should (= prompts count))
                    (should (eq (dired-file-marker to) ?*))
                    (should (file-exists-p (file-name-concat target "other"))))
                (kill-buffer)))))))))

(ert-deftest dired-clipboard-mixed-marks-repeated-destination ()
  "Three sources with the same name create two conflicts in an empty target."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((dired-clipboard-existing-file-policy 'ask)
            (dired-clipboard-keep-marker t)
            (dired-backup-overwrite nil)
            (second (file-name-concat dir "two" "example.txt"))
            (third (file-name-concat dir "three" "example.txt"))
            (prompts 0))
        (dired-mark 1)
        (dolist (source (list second third))
          (make-directory (file-name-directory source))
          (write-region "replacement" nil source))
        (kill-new (string-join (list file second third) "\n"))
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice)
                         (lambda (&rest _) (cl-incf prompts) ?!)))
                (dired-clipboard-paste)
                (should (= prompts 1))
                (should-not (dired-file-marker (file-name-concat target "example.txt"))))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-interleaved-overwrites-use-one-mark ()
  "Share one answer across conflicts and keep intervening files in order."
  (dolist (operation '(copy cut))
    (dired-clipboard-tests--with-file
      (ert-with-temp-directory target
        (let* ((dired-clipboard-existing-file-policy 'ask)
               (dired-clipboard-keep-marker t)
               (dired-backup-overwrite nil)
               (names '("example.txt" "middle" "last" "tail"))
               (files (mapcar (lambda (name) (file-name-concat dir name)) names))
               (prompts 0)
               inserted)
          (dolist (source (cdr files)) (write-region "new" nil source))
          (revert-buffer)
          (dolist (name '("example.txt" "last"))
            (write-region "old" nil (file-name-concat target name))
            (should (dired-goto-file (file-name-concat dir name)))
            (dired-mark 1))
          (kill-new (propertize (string-join files "\n")
                                'dired-clipboard-operation operation))
          (with-current-buffer (dired-noselect target)
            (unwind-protect
                (cl-letf (((symbol-function 'read-char-choice)
                           (lambda (&rest _) (cl-incf prompts) ?!)))
                  (setq-local dired-after-readin-hook
                              (list (lambda ()
                                      (push (dired-get-filename 'no-dir) inserted))))
                  (dired-clipboard-paste)
                  (should (= prompts 1))
                  (should (equal (nreverse inserted) names))
                  (should (equal (mapcar (lambda (name)
                                           (dired-file-marker (file-name-concat target name)))
                                         names)
                                 '(?* nil ?* nil))))
              (kill-buffer))))))))

(ert-deftest dired-clipboard-mixed-marks-decline-then-overwrite-all ()
  "Keep a declined target's mark and apply later source marks in order."
  (dolist (operation '(copy cut))
    (dired-clipboard-tests--with-file
      (ert-with-temp-directory target
        (let* ((names '("example.txt" "second" "third"))
               (sources (mapcar (lambda (name) (file-name-concat dir name)) names))
               (targets (mapcar (lambda (name) (file-name-concat target name)) names))
               (dired-clipboard-keep-marker t)
               (dired-clipboard-existing-file-policy 'ask)
               (dired-backup-overwrite nil)
               (answers '(?n ?!)))
          (dolist (path (cdr sources)) (write-region "new" nil path))
          (dolist (path targets) (write-region "old" nil path))
          (revert-buffer)
          (should (dired-goto-file (cadr sources)))
          (let ((dired-marker-char ?B)) (dired-mark 1))
          (kill-new (propertize (string-join sources "\n")
                                'dired-clipboard-operation operation))
          (with-current-buffer (dired-noselect target)
            (unwind-protect
                (cl-letf (((symbol-function 'read-char-choice)
                           (lambda (&rest _) (should answers) (pop answers)))
                          ((symbol-function 'dired-log-summary) #'ignore))
                  (dolist (path targets)
                    (should (dired-goto-file path))
                    (let ((dired-marker-char ?X)) (dired-mark 1)))
                  (dired-clipboard-paste)
                  (should-not answers)
                  (should (equal (mapcar #'dired-file-marker targets) '(?X ?B nil)))
                  (should (file-exists-p file))
                  (should (equal (mapcar (lambda (path)
                                           (with-temp-buffer
                                             (insert-file-contents path)
                                             (buffer-string)))
                                         targets)
                                 '("old" "new" "new"))))
              (kill-buffer))))))))

(ert-deftest dired-clipboard-mixed-marks-overwrite ()
  "One Dired answer covers all conflicts even when source marks differ."
  (dolist (operation '(copy cut))
    (dolist (answer '(?! ?q))
      (dired-clipboard-tests--with-file
        (ert-with-temp-directory target
          (let* ((other (expand-file-name "other" dir))
                 (first (expand-file-name "example.txt" target))
                 (second (expand-file-name "other" target))
                 (dired-clipboard-keep-marker t)
                 (dired-backup-overwrite nil)
                 (marker-function (symbol-function 'dired-file-marker))
                 (prompts 0))
            (write-region "other" nil other)
            (write-region "old" nil first)
            (write-region "old" nil second)
            (revert-buffer)
            (dired-goto-file file)
            (let ((dired-marker-char ?A)) (dired-mark 1))
            (dired-goto-file other)
            (let ((dired-marker-char ?B)) (dired-mark 1))
            (kill-new (propertize (concat file "\n" other)
                                  'dired-clipboard-operation operation))
            (with-current-buffer (dired-noselect target)
              (setq-local dired-clipboard-existing-file-policy 'ask)
              (unwind-protect
                  (cl-letf* ((target-buffer (current-buffer))
                             ((symbol-function 'read-char-choice)
                              (lambda (&rest _)
                                (should (eq (current-buffer) target-buffer))
                                (should (eq marker-function
                                            (symbol-function 'dired-file-marker)))
                                (cl-incf prompts)
                                answer))
                             ((symbol-function 'dired-log-summary) #'ignore))
                    (dired-clipboard-paste)
                    (should (= prompts 1))
                    (should (eq (dired-file-marker first)
                                (and (eq answer ?!) ?A)))
                    (should (eq (dired-file-marker second)
                                (and (eq answer ?!) ?B)))
                    (dolist (path (list first second))
                      (with-temp-buffer
                        (insert-file-contents path)
                        (should (equal (buffer-string)
                                       (cond ((eq answer ?q) "old")
                                             ((equal path first) "source")
                                             (t "other")))))))
                (kill-buffer)))))))))

(ert-deftest dired-clipboard-marked-overwrite-and-backup-answers ()
  "Overwrite all but decline all backups across different source marks."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((dired-clipboard-existing-file-policy 'ask)
            (dired-clipboard-keep-marker t)
            (backup-directory-alist nil)
            (second (expand-file-name "second" dir))
            (answers '(?! ?q)))
        (dired-mark 1)
        (write-region "new" nil second)
        (kill-new (concat file "\n" second))
        (dolist (name '("example.txt" "second"))
          (write-region "old" nil (expand-file-name name target)))
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice)
                         (lambda (&rest _) (should answers) (pop answers))))
                (setq-local dired-backup-overwrite t)
                (dired-clipboard-paste)
                (should-not answers)
                (pcase-dolist (`(,name ,contents)
                               '(("example.txt" "source") ("second" "new")))
                  (let ((copy (expand-file-name name target)))
                    (with-temp-buffer
                      (insert-file-contents copy)
                      (should (equal (buffer-string) contents)))
                    (should-not (file-exists-p (make-backup-file-name copy))))))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-dangling-link-shares-overwrite-answers ()
  "Share overwrite and backup answers from a dangling link across marks."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((dired-clipboard-existing-file-policy 'ask)
            (dired-clipboard-keep-marker t)
            (backup-directory-alist nil)
            (version-control 'never)
            (second (file-name-concat dir "second"))
            (link (file-name-concat target "example.txt"))
            (other (file-name-concat target "second"))
            (answers '(?! ?!)))
        (dired-mark 1)
        (write-region "new" nil second)
        (dired-clipboard-tests--symlink "missing" link)
        (write-region "old" nil other)
        (kill-new (concat file "\n" second))
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'read-char-choice)
                         (lambda (&rest _) (should answers) (pop answers))))
                (setq-local dired-backup-overwrite t)
                (dired-clipboard-paste)
                (should-not answers)
                (should (equal (file-symlink-p (make-backup-file-name link))
                               "missing"))
                (should (file-regular-p link))
                (should (file-regular-p (make-backup-file-name other)))
                (should (file-regular-p other)))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-paste-mark-in-inserted-subdir ()
  "Keep the mark when pasting into an inserted Dired subdirectory."
  (dired-clipboard-tests--with-file
    (let ((target (expand-file-name "target" dir))
          (dired-clipboard-keep-marker t))
      (make-directory target)
      (dired-mark 1)
      (kill-new file)
      (dired-insert-subdir target)
      (dired-goto-subdir target)
      (dired-clipboard-paste)
      (should (eq (dired-file-marker (expand-file-name "example.txt" target))
                  ?*)))))

(ert-deftest dired-clipboard-failed-overwrite-keeps-target-mark ()
  "A failed copy leaves the existing destination mark alone."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((to (expand-file-name "example.txt" target))
            (dired-clipboard-existing-file-policy 'ask)
            (dired-clipboard-keep-marker t)
            (dired-backup-overwrite nil))
        (write-region "old" nil to)
        (let ((dired-marker-char ?A)) (dired-mark 1))
        (kill-new file)
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (progn
                (should (dired-goto-file to))
                (let ((dired-marker-char ?B)) (dired-mark 1))
                (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?!))
                          ((symbol-function 'copy-file)
                           (lambda (&rest _) (signal 'file-error '("Copy failed"))))
                          ((symbol-function 'dired-log-summary) #'ignore))
                  (dired-clipboard-paste))
                (should (eq (dired-file-marker to) ?B)))
            (kill-buffer)))))))

(ert-deftest dired-clipboard-cut-overwrite-replaces-mark ()
  "An unmarked file replaces a marked file moved earlier in the same paste."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (let ((second (file-name-concat dir "other" "example.txt"))
            (dired-clipboard-existing-file-policy 'ask)
            (dired-clipboard-keep-marker t))
        (make-directory (file-name-directory second))
        (write-region "second" nil second)
        (dired-mark 1)
        (kill-new (propertize (concat file "\n" second)
                              'dired-clipboard-operation 'cut))
        (with-current-buffer (dired-noselect target)
          (unwind-protect
              (cl-letf (((symbol-function 'dired-query) (lambda (&rest _) t)))
                (dired-clipboard-paste)
                (should-not (file-exists-p second))
                (should (dired-goto-file (file-name-concat target "example.txt")))
                (should (eq (char-after (line-beginning-position)) ?\s)))
            (kill-buffer)))))))

(provide 'dired-clipboard-test-marks)

;;; dired-clipboard-test-marks.el ends here
