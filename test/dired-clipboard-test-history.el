;;; dired-clipboard-test-history.el --- Move history, repeated cuts and retries -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

(ert-deftest dired-clipboard-cut-replay-through-directory-symlink ()
  "Protect a replacement entry when a cut returns under a directory alias."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let ((path (file-name-concat source "item"))
            (alias (file-name-concat dir "alias")))
        (dired-clipboard-tests--symlink source alias)
        (write-region "first" nil path)
        (kill-new (propertize path 'dired-clipboard-operation 'cut))
        (dired-clipboard-paste)
        (should-not (file-exists-p path))
        (dired-clipboard-tests--symlink file path)
        (kill-new (propertize (file-name-concat alias "item")
                              'dired-clipboard-operation 'cut))
        (should-error (dired-clipboard-paste) :type 'user-error)
        (should (equal (file-symlink-p path) file))))))

(ert-deftest dired-clipboard-cut-consumed-after-move ()
  "A second paste must leave a replacement at the old path alone."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory target
      (dired-clipboard-cut)
      (with-current-buffer (dired-noselect target)
        (unwind-protect
            (progn
              (dired-clipboard-paste)
              (should-not (file-exists-p file))
              (write-region "replacement" nil file)
              (should-error (dired-clipboard-paste) :type 'user-error)
              (should (file-exists-p file)))
          (kill-buffer)))
      (revert-buffer)
      (should (dired-goto-file file))
      (dired-clipboard-copy)
      (kill-new (current-kill 1))
      (should-error (dired-clipboard-paste) :type 'user-error)
      (dired-clipboard-cut)
      (with-current-buffer (dired-noselect target)
        (unwind-protect (dired-clipboard-paste) (kill-buffer)))
      (should-not (file-exists-p file)))))

(ert-deftest dired-clipboard-list-move-history ()
  "List moved source paths in order and remove them after clearing."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((history (generate-new-buffer " *move history test*"))
             (dired-clipboard--move-history-buffer-name (buffer-name history))
             (first (file-name-concat (file-truename source) "a.txt"))
             (last (file-name-concat (file-truename source) "z.txt")))
        (unwind-protect
            (save-window-excursion
              (save-current-buffer
                (call-interactively #'dired-clipboard-list-move-history))
              (dolist (path (list last first))
                (write-region "original" nil path)
                (kill-new (propertize path 'dired-clipboard-operation 'cut))
                (dired-clipboard-paste))
              (with-current-buffer history
                (should buffer-read-only)
                (call-interactively (key-binding (kbd "g")))
                (goto-char (point-min))
                (should (search-forward first nil t))
                (should (search-forward last nil t)))
              (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                (call-interactively #'dired-clipboard-clear-move-history))
              (with-current-buffer history
                (goto-char (point-min))
                (should-not (search-forward first nil t))
                (should-not (search-forward last nil t))))
          (kill-buffer history))))))

(ert-deftest dired-clipboard-clear-move-history ()
  "Only a confirmed clear permits a cut to move a replacement file."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let ((path (file-name-concat source "again.txt"))
            (dired-clipboard--move-history-buffer-name
             (generate-new-buffer-name " *move history test*")))
        (write-region "first" nil path)
        (kill-new (propertize path 'dired-clipboard-operation 'cut))
        (dired-clipboard-paste)
        (write-region "replacement" nil path)
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (dired-clipboard-clear-move-history))
        (should-error (dired-clipboard-paste) :type 'user-error)
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (dired-clipboard-clear-move-history))
        (should (file-exists-p path))
        (dired-clipboard-paste)
        (should-not (file-exists-p path))
        (should (file-exists-p (file-name-concat dir "again copy.txt")))))))

(ert-deftest dired-clipboard-clear-empty-move-history ()
  "Clearing empty history needs no confirmation."
  (dired-clipboard-tests--with-file
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
      (dired-clipboard-clear-move-history))))

(ert-deftest dired-clipboard-cut-repeated-native-payload ()
  "Ignore completed moves even if a backend still reports the cut."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((path (file-name-concat source "native.txt"))
             (dired-clipboard-file-clipboard-backends '(native))
             (dired-clipboard-file-clipboard-backend-alist
              `((native :paste-content
                        ,(lambda () (list :operation 'cut :files (list path)))))))
        (write-region "first" nil path)
        (dired-clipboard-paste)
        (should (file-exists-p (file-name-concat dir "native.txt")))
        (should-not (file-exists-p path))
        (write-region "replacement" nil path)
        (should-error (dired-clipboard-paste) :type 'user-error)
        (should (file-exists-p path))))))

(ert-deftest dired-clipboard-windows-cut-replay ()
  "A new Windows clipboard sequence cannot authorize a second move."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((path (file-name-concat source "again.txt"))
             (sequence-number 41)
             (dired-clipboard-use-native-file-clipboard t)
             (dired-clipboard-file-clipboard-backends '(windows))
             (dired-clipboard-file-clipboard-backend-alist
              `((windows :paste-content
                         ,(lambda ()
                            (let ((system-type 'windows-nt))
                              (dired-clipboard--windows-content-from-clipboard)))))))
        (cl-letf (((symbol-function 'dired-clipboard--call-powershell)
                   (lambda (_script)
                     (format "__DROPEFFECT:2\r\n%s\r\n__SEQUENCE:%d\r\n"
                             (dired-clipboard--base64-encode-utf8 path)
                             sequence-number)))
                  ((symbol-function 'y-or-n-p) #'ert-fail))
          (write-region "first" nil path)
          (call-interactively #'dired-clipboard-paste)
          (should-not (file-exists-p path))
          (write-region "second" nil path)
          (setq sequence-number 42)
          (should-error (call-interactively #'dired-clipboard-paste)
                        :type 'user-error)
          (should (file-exists-p path))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'dired-clipboard-paste))
          (should-not (file-exists-p path))
          (should (equal (with-temp-buffer
                           (insert-file-contents (file-name-concat dir "again copy.txt"))
                           (buffer-string))
                         "second")))))))

(ert-deftest dired-clipboard-wayland-recut ()
  "Only a prefix or a fresh Dired cut can move a replacement on Wayland."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((path (file-name-concat source "again.txt"))
             (payload (concat "cut\n" (dired-clipboard--file-to-uri path)))
             (process-environment (copy-sequence process-environment))
             (window-system 'pgtk))
        (setenv "WAYLAND_DISPLAY" "wayland-test")
        (cl-letf (((symbol-function 'gui-get-selection)
                   (lambda (_selection type)
                     (when (eq type 'x-special/gnome-copied-files) payload)))
                  ((symbol-function 'y-or-n-p) #'ert-fail))
          (write-region "first" nil path)
          (call-interactively #'dired-clipboard-paste)
          (should-not (file-exists-p path))
          (should (file-exists-p (file-name-concat dir "again.txt")))
          (write-region "second" nil path)
          (should-error (call-interactively #'dired-clipboard-paste)
                        :type 'user-error)
          (should (file-exists-p path))
          (dired-goto-file file)
          (dired-clipboard-copy)
          (should-error (call-interactively #'dired-clipboard-paste)
                        :type 'user-error)
          (should (file-exists-p path))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'dired-clipboard-paste))
          (should-not (file-exists-p path))
          (should (file-exists-p (file-name-concat dir "again copy.txt")))
          (write-region "third" nil path)
          (with-current-buffer (dired-noselect source)
            (unwind-protect
                (progn
                  (dired-goto-file path)
                  (dired-clipboard-cut))
              (kill-buffer)))
          (call-interactively #'dired-clipboard-paste)
          (should-not (file-exists-p path))
          (should (file-exists-p (file-name-concat dir "again copy 2.txt"))))))))

(ert-deftest dired-clipboard-wayland-replay-mixed-paths ()
  "Move new paths while skipping a previously moved path in a restored cut."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((old (file-name-concat source "old.txt"))
             (new (file-name-concat source "new.txt"))
             (payload (concat "cut\n" (dired-clipboard--file-to-uri old)))
             (process-environment (copy-sequence process-environment))
             (window-system 'pgtk))
        (setenv "WAYLAND_DISPLAY" "wayland-test")
        (cl-letf (((symbol-function 'gui-get-selection)
                   (lambda (_selection type)
                     (when (eq type 'x-special/mate-copied-files) payload)))
                  ((symbol-function 'y-or-n-p) #'ert-fail))
          (write-region "first" nil old)
          (dired-clipboard-paste)
          (write-region "replacement" nil old)
          (write-region "second" nil new)
          (setq payload (concat payload "\n" (dired-clipboard--file-to-uri new)))
          (call-interactively #'dired-clipboard-paste)
          (should (file-exists-p old))
          (should-not (file-exists-p new))
          (should (file-exists-p (file-name-concat dir "new.txt"))))))))

(ert-deftest dired-clipboard-x11-replay ()
  "A new X selection timestamp must not authorize another move."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((path (file-name-concat source "again.txt"))
             (payload (concat "cut\n" (dired-clipboard--file-to-uri path)))
             (window-system 'x)
             (timestamp 100))
        (cl-letf (((symbol-function 'gui-get-selection)
                   (lambda (_selection type)
                     (pcase type
                       ('x-special/mate-copied-files payload)
                       ('TIMESTAMP timestamp))))
                  ((symbol-function 'y-or-n-p) #'ert-fail))
          (write-region "first" nil path)
          (dired-clipboard-paste)
          (should-not (file-exists-p path))
          (write-region "second" nil path)
          (setq timestamp 200)
          (should-error (call-interactively #'dired-clipboard-paste) :type 'user-error)
          (should (file-exists-p path))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'dired-clipboard-paste))
          (should-not (file-exists-p path))
          (should (file-exists-p (file-name-concat dir "again copy.txt"))))))))

(ert-deftest dired-clipboard-kill-ring-replay ()
  "A prefix allows one repeat of a cut in the kill ring."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let ((path (file-name-concat source "again.txt")))
        (write-region "first" nil path)
        (kill-new (propertize path 'dired-clipboard-operation 'cut))
        (dired-clipboard-paste)
        (should-not (file-exists-p path))
        (write-region "second" nil path)
        (let ((current-prefix-arg '(4)))
          (call-interactively #'dired-clipboard-paste))
        (should-not (file-exists-p path))
        (write-region "third" nil path)
        (should-error (dired-clipboard-paste) :type 'user-error)
        (should (file-exists-p path))))))

(ert-deftest dired-clipboard-copy-after-move ()
  "Repeated copies of a replacement must not reactivate an old cut."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let ((path (file-name-concat source "again.txt")))
        (write-region "first" nil path)
        (kill-new (propertize path 'dired-clipboard-operation 'cut))
        (dired-clipboard-paste)
        (write-region "second" nil path)
        (kill-new (propertize path 'dired-clipboard-operation 'copy))
        (dired-clipboard-paste)
        (dired-clipboard-paste)
        (should (file-exists-p (file-name-concat dir "again copy 2.txt")))
        (kill-new (current-kill 1))
        (should-error (dired-clipboard-paste) :type 'user-error)
        (should (file-exists-p path))))))

(ert-deftest dired-clipboard-macos-replay ()
  "A restored macOS cut skips moved directories even with a trailing slash."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let* ((path (file-name-concat source "folder"))
             (uri (dired-clipboard--file-to-uri path))
             (dired-clipboard-use-native-file-clipboard t)
             (dired-clipboard-file-clipboard-backends '(macos)))
        (cl-letf (((symbol-function 'dired-clipboard--call-osascript)
                   (lambda (_) (concat "operation:cut\n" uri "\n")))
                  ((symbol-function 'dired-clipboard--macos-backend-available-p)
                   #'always)
                  ((symbol-function 'y-or-n-p) #'ert-fail))
          (make-directory path)
          (dired-clipboard-paste)
          (should-not (file-exists-p path))
          (make-directory path)
          (setq uri (concat uri "/"))
          (should-error (call-interactively #'dired-clipboard-paste) :type 'user-error)
          (should (file-directory-p path))
          (let ((current-prefix-arg '(4)))
            (call-interactively #'dired-clipboard-paste))
          (should-not (file-exists-p path)))))))

(ert-deftest dired-clipboard-cut-retry-skipped-file ()
  "Retry a declined overwrite without moving a replacement file."
  (dired-clipboard-tests--with-file
    (ert-with-temp-directory source
      (let ((first (file-name-concat source "first.txt"))
            (second (file-name-concat source "example.txt")))
        (write-region "first" nil first)
        (write-region "second" nil second)
        (kill-new (propertize (concat first "\n" second)
                              'dired-clipboard-operation 'cut))
        (let ((dired-clipboard-existing-file-policy 'ask))
          (cl-letf (((symbol-function 'dired-query) #'ignore))
            (dired-clipboard-paste)))
        (should-not (file-exists-p first))
        (should (file-exists-p second))
        (dired-clipboard-paste)
        (should-not (file-exists-p second))
        (should (file-exists-p (file-name-concat dir "example copy.txt")))
        (write-region "replacement" nil first)
        (should-error (dired-clipboard-paste) :type 'user-error)
        (should (file-exists-p first))))))

(provide 'dired-clipboard-test-history)

;;; dired-clipboard-test-history.el ends here
