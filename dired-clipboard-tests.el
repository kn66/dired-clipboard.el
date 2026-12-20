;;; dired-clipboard-tests.el --- Tests for dired-clipboard -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'wdired)
(require 'cl-lib)
(require 'dired-clipboard)

;; Emacs 30.1 without a window system does not declare this variable special.
(defvar selection-converter-alist nil)

(ert-deftest dired-clipboard-debug-backend-fallback ()
  "Report provider errors only on request and still try the next provider."
  (dolist (dired-clipboard-debug '(nil t))
    (let ((dired-clipboard-file-clipboard-backends '(broken ok))
          (dired-clipboard-file-clipboard-backend-alist
           '((broken :copy (lambda (_) (error "Clipboard busy")))
             (ok :copy always))))
      (ert-with-message-capture messages
        (should (eq (dired-clipboard--copy-with-file-backends
                     '(:text "private payload")) 'ok))
        (if dired-clipboard-debug
            (should (string-match-p "dired-clipboard: broken copy.*Clipboard busy"
                                    messages))
          (should-not (string-match-p "Clipboard busy" messages)))
        (should-not (string-match-p "private payload" messages))))))

(ert-deftest dired-clipboard-debug-missing-program ()
  "A missing command reports its name without claiming the clipboard."
  (let ((dired-clipboard-debug t))
    (ert-with-message-capture messages
      (should-not (dired-clipboard--call-process "dired-clipboard-no-such-tool" nil))
      (should (string-match-p "dired-clipboard-no-such-tool not found" messages)))))

(ert-deftest dired-clipboard-debug-process-failure ()
  "Log exit status and stderr without disclosing command input or stdout."
  (let ((program (expand-file-name invocation-name invocation-directory)))
    (dolist (dired-clipboard-debug '(nil t))
      (dolist (input '(nil "private input"))
        (ert-with-message-capture messages
          (should-not
           (dired-clipboard--call-process
            program input "-Q" "--batch" "--eval"
            "(progn (princ \"private output\") (message \"tool failed\") (kill-emacs 7))"))
          (if dired-clipboard-debug
              (progn
                (should (string-match-p "emacs.*exited with status 7" messages))
                (should (string-match-p "tool failed" messages)))
            (should-not (string-match-p "dired-clipboard:\\|tool failed" messages)))
          (should-not (string-match-p "private" messages)))))))

(ert-deftest dired-clipboard-debug-process-success ()
  "Only stdout is returned when a command succeeds with diagnostics enabled."
  (let ((dired-clipboard-debug t))
    (ert-with-message-capture messages
      (should (equal (dired-clipboard--call-process
                      (expand-file-name invocation-name invocation-directory)
                      nil "-Q" "--batch" "--eval"
                      "(progn (message \"warning\") (princ \"result\"))")
                     "result"))
      (should-not (string-match-p "warning\\|dired-clipboard:" messages)))))

(ert-deftest dired-clipboard-copy-backends-skip-unavailable ()
  "File clipboard copy uses the first available successful backend."
  (let* ((calls nil)
         (dired-clipboard-file-clipboard-backends
          '(missing disabled failing ok later))
         (dired-clipboard-file-clipboard-backend-alist
          `((disabled
             :available ,(lambda (_operation _payload) nil)
             :copy ,(lambda (_payload)
                      (push 'disabled calls)
                      t))
            (failing
             :copy ,(lambda (_payload)
                      (push 'failing calls)
                      nil))
            (ok
             :copy ,(lambda (_payload)
                      (push 'ok calls)
                      t))
            (later
             :copy ,(lambda (_payload)
                      (push 'later calls)
                      t)))))
    (should (eq (dired-clipboard--copy-with-file-backends
                 '(:local-files ("/tmp/example")))
                'ok))
    (should (equal (nreverse calls) '(failing ok)))))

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

(ert-deftest dired-clipboard-paste-backends-skip-missing-files ()
  "File clipboard paste tries the next backend when paths are not visible."
  (let* ((existing (make-temp-file "dired-clipboard-test"))
         (missing (concat existing "-missing"))
         (dired-clipboard-file-clipboard-backends '(first second)))
    (let ((dired-clipboard-file-clipboard-backend-alist
           (list (list 'first :paste (lambda () (list missing)))
                 (list 'second :paste (lambda () (list existing))))))
      (unwind-protect
          (should (equal (dired-clipboard--content-from-file-backends)
                         (list :operation 'copy :files (list existing))))
        (delete-file existing)))))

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

(ert-deftest dired-clipboard-cut-payload-records-operation ()
  "Cut payloads advertise cut semantics where supported."
  (let ((file (make-temp-file "dired-clipboard-test")))
    (unwind-protect
        (let* ((uri (dired-clipboard--file-to-uri file))
               (payload (dired-clipboard--file-clipboard-payload
                         (list file) 'cut))
               (text (plist-get payload :text))
               (copied-files-list (plist-get payload :copied-files-list)))
          (should (eq (plist-get payload :operation) 'cut))
          (should (eq (get-text-property
                       0 'dired-clipboard-operation text)
                      'cut))
          (should (equal copied-files-list
                         (concat "cut\n" uri)))
          (should (equal (dired-clipboard--parse-copied-files-content
                          copied-files-list)
                         (list :operation 'cut :files (list file)))))
      (delete-file file))))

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

(ert-deftest dired-clipboard-macos-paste-decodes-file-uris ()
  (let ((system-type 'darwin)
        (dired-clipboard-use-native-file-clipboard t))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_program) "/usr/bin/osascript"))
              ((symbol-function 'dired-clipboard--call-osascript)
               (lambda (_script)
                 (concat "operation:cut\n"
                         "file:///tmp/first%0Aline%0D\n"
                         "file:///tmp/second%20%23%25\n"))))
      (should (equal (dired-clipboard--macos-content-from-clipboard)
                     (list :operation 'cut
                           :files (list (expand-file-name "/tmp/first\nline\r")
                                        (expand-file-name "/tmp/second #%"))))))))

(ert-deftest dired-clipboard-windows-drop-effect-round-trips-cut ()
  "Windows Preferred DropEffect maps move to cut."
  (let* ((file (make-temp-file "dired-clipboard-test"))
         (output (concat "__DROPEFFECT:2\n"
                         (dired-clipboard--base64-encode-utf8 file)
                         "\n")))
    (unwind-protect
        (progn
          (should (= (dired-clipboard--windows-drop-effect 'copy) 1))
          (should (= (dired-clipboard--windows-drop-effect 'cut) 2))
          (should (eq (dired-clipboard--windows-operation-from-drop-effect 1)
                      'copy))
          (should (eq (dired-clipboard--windows-operation-from-drop-effect 2)
                      'cut))
          (should (equal (dired-clipboard--decode-base64-lines output)
                         (list file)))
          (should (equal (dired-clipboard--clipboard-content
                          (dired-clipboard--decode-base64-lines output)
                          (dired-clipboard--windows-operation-from-drop-effect
                           (dired-clipboard--windows-drop-effect-from-output
                            output)))
                         (list :operation 'cut :files (list file)))))
      (delete-file file))))

(ert-deftest dired-clipboard-windows-set-clipboard-uses-cut-effect ()
  "Windows clipboard setup receives DROPEFFECT_MOVE for cut payloads."
  (let* ((file (make-temp-file "dired-clipboard-test"))
         (system-type 'windows-nt)
         (dired-clipboard-use-native-file-clipboard t)
         (captured-input nil))
    (unwind-protect
        (cl-letf (((symbol-function #'dired-clipboard--powershell-program)
                   (lambda () "powershell"))
                  ((symbol-function #'dired-clipboard--call-powershell)
                   (lambda (_script input)
                     (setq captured-input input)
                     "ok")))
          (should (dired-clipboard--set-windows-file-clipboard
                   (list file) 'cut))
          (should (string-prefix-p "effect=2\n" captured-input)))
      (delete-file file))))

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

(ert-deftest dired-clipboard-wayland-target-detects-mate ()
  "MATE desktops use Caja's copied-files MIME target."
  (let ((dired-clipboard-wayland-target 'auto)
        (process-environment
         (cons "XDG_CURRENT_DESKTOP=MATE" process-environment)))
    (should (eq (dired-clipboard--wayland-target) 'mate))
    (should (equal (dired-clipboard--wayland-mime-and-data
                    "copy\nfile:///tmp/example" "file:///tmp/example\r\n")
                   '("x-special/mate-copied-files" . "copy\nfile:///tmp/example")))))

(ert-deftest dired-clipboard-copied-files-supports-mate-target ()
  "MATE/Caja copied-files payloads are parsed and advertised."
  (let ((file (make-temp-file "dired-clipboard-test")))
    (unwind-protect
        (let* ((uri (dired-clipboard--file-to-uri file))
               (payload (concat "copy\n" uri)))
          (should (equal (dired-clipboard--parse-copied-files-content payload)
                         (list :operation 'copy :files (list file))))
          (should (equal (dired-clipboard--parse-copied-files-content
                          (concat "x-special/mate-copied-files\n" payload))
                         (list :operation 'copy :files (list file))))
          (should (equal (get-text-property
                          0 'x-special/mate-copied-files
                          (plist-get
                           (dired-clipboard--file-clipboard-payload
                            (list file))
                           :selection))
                         payload)))
      (delete-file file))))

(defun dired-clipboard-tests--symlink (target link)
  "Create LINK to TARGET or skip the test if symlinks are unavailable."
  (condition-case err
      (make-symbolic-link target link)
    ((file-already-exists file-missing) (signal (car err) (cdr err)))
    (file-error (ert-skip (error-message-string err)))))

(defmacro dired-clipboard-tests--with-file (&rest body)
  "Run BODY in Dired with a temporary file at point and a private kill ring."
  (declare (indent 0))
  `(let ((temporary-file-directory (file-truename temporary-file-directory)))
     (ert-with-temp-directory dir :suffix ""
       (let* ((file (expand-file-name "example.txt" dir))
              (kill-ring nil)
              (kill-ring-yank-pointer nil)
              (dired-clipboard--moved-paths (make-hash-table :test #'equal))
              (interprogram-cut-function nil)
              (interprogram-paste-function nil)
              (dired-clipboard-file-clipboard-backends nil)
              (dired-clipboard-existing-file-policy 'rename)
              (selection-converter-alist (copy-tree selection-converter-alist))
              (dired-clipboard--wl-copy-process nil))
         (write-region "source" nil file)
         (with-current-buffer (dired-noselect dir)
           (unwind-protect
               (cl-letf (((symbol-function 'gui-set-selection) #'ignore)
                         ((symbol-function 'gui-get-selection) #'ignore))
                 (dired-goto-file file)
                 ,@body)
             (kill-buffer)))))))

(ert-deftest dired-clipboard-debug-paste-availability-error ()
  "A failing availability check must not prevent pasting from the kill ring."
  (dired-clipboard-tests--with-file
    (let ((dired-clipboard-debug t)
          (dired-clipboard-file-clipboard-backends '(broken))
          (dired-clipboard-file-clipboard-backend-alist
           '((broken :available (lambda (&rest _) (error "Probe failed"))
                     :paste-content ignore))))
      (kill-new file)
      (ert-with-message-capture messages
        (dired-clipboard-paste)
        (should (file-exists-p (file-name-concat dir "example copy.txt")))
        (should (string-match-p "broken paste-content.*Probe failed" messages))))))

(ert-deftest dired-clipboard-debug-wl-copy-exit ()
  "Report a delayed wl-copy failure but stay quiet on a normal exit."
  (dired-clipboard-tests--with-file
    (let ((dired-clipboard-debug t)
          (start (symbol-function 'make-process)))
      (dolist (status '(0 7))
        (cl-letf (((symbol-function 'dired-clipboard--wl-copy-available-p) #'always)
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (apply start
                            (plist-put args :command
                                       (list (expand-file-name invocation-name
                                                               invocation-directory)
                                             "-Q" "--batch" "--eval"
                                             (format "(kill-emacs %d)" status)))))))
          (ert-with-message-capture messages
            (let ((owner (dired-clipboard--set-wayland-file-clipboard "copy" "uri")))
              (unwind-protect
                  (progn
                    (while (accept-process-output owner 5))
                    (should (eq (process-status owner) 'exit))
                    (if (zerop status)
                        (should-not (string-match-p "wl-copy" messages))
                      (should (string-match-p "wl-copy.*7" messages))))
                (dired-clipboard--stop-wl-copy)))))))))

(ert-deftest dired-clipboard-converters-repeated-copy ()
  "Repeated copies without prior converters still reject ordinary text."
  (dired-clipboard-tests--with-file
    (let ((selection-converter-alist nil))
      (dired-clipboard-copy)
      (dired-clipboard-copy)
      (let* ((pair (alist-get 'text/uri-list selection-converter-alist))
             (value (propertize "file" 'text/uri-list "file:///tmp/a\r\n")))
        (should (funcall (car pair) 'CLIPBOARD 'text/uri-list value))
        (should (equal (funcall (cdr pair) 'CLIPBOARD 'text/uri-list value)
                       '(text/uri-list . "file:///tmp/a\r\n")))
        (should-not (funcall (car pair) 'CLIPBOARD 'text/uri-list "text"))
        (should-not (funcall (cdr pair) 'CLIPBOARD 'text/uri-list "text"))))))

(ert-deftest dired-clipboard-converters-preserve-handlers ()
  "Other selections still use the previous file manager converters."
  (dired-clipboard-tests--with-file
    (let ((selection-converter-alist
           (list (cons 'x-special/gnome-copied-files '(always . list))
                 (cons 'x-special/mate-copied-files #'list))))
      (dired-clipboard-copy)
      (dired-clipboard-copy)
      (dolist (target '(x-special/gnome-copied-files x-special/mate-copied-files))
        (let ((pair (alist-get target selection-converter-alist)))
          (should (funcall (car pair) 'PRIMARY target "text"))
          (should (equal (funcall (cdr pair) 'PRIMARY target "text")
                         (list 'PRIMARY target "text"))))))))

(ert-deftest dired-clipboard-converters-skip-native-copy ()
  "A successful native copy leaves selection converters alone."
  (dired-clipboard-tests--with-file
    (let ((selection-converter-alist nil)
          (dired-clipboard-file-clipboard-backends '(native))
          (dired-clipboard-file-clipboard-backend-alist '((native :copy always))))
      (dired-clipboard-copy)
      (should-not selection-converter-alist))))

(ert-deftest dired-clipboard-uri-list-unicode ()
  "Decode UTF-8 file names and preserve escaped punctuation."
  (should (equal (dired-clipboard--parse-uri-list
                  "# comment\r\n\r\nfile://localhost/tmp/%E7%8C%AB%20%23.txt\r\n")
                 (list (expand-file-name "/tmp/猫 #.txt")))))

(ert-deftest dired-clipboard-paste-skips-nul-uri ()
  "Paste valid files even when another URI contains an encoded NUL."
  (dired-clipboard-tests--with-file
    (let ((uris (concat "file:///bad%00name\r\n"
                        (dired-clipboard--file-to-uri file) "\r\n")))
      (cl-letf (((symbol-function 'gui-get-selection)
                 (lambda (_selection type)
                   (when (eq type 'text/uri-list) uris))))
        (dired-clipboard-paste)
        (should (file-exists-p (expand-file-name "example copy.txt" dir)))))))

(ert-deftest dired-clipboard-rejects-nonlocal-or-relative-uris ()
  "Accept only absolute local paths from file URIs."
  (dolist (uri '("file:" "file:example.txt" "file:../example.txt"
                 "file:~/example.txt" "file:///ssh%3Ahost%3A/tmp/example.txt"))
    (should-not (dired-clipboard--parse-uri-list uri))))

(ert-deftest dired-clipboard-uri-list-normalizes-before-local-check ()
  "Keep local URIs and reject TRAMP paths hidden by dot segments."
  (should (equal (dired-clipboard--parse-uri-list
                  (concat "file:///tmp/../ssh%3Ahost%3A/tmp/example.txt\r\n"
                          "file:///tmp/sub/%2E%2E/local.txt\r\n"))
                 (list (expand-file-name "/tmp/local.txt")))))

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

(ert-deftest dired-clipboard-cut-rejects-dot-entries ()
  "Cutting . or .. leaves the previous clipboard entry intact."
  (let ((dired-listing-switches "-al"))
    (dired-clipboard-tests--with-file
      (kill-new "previous")
      (dolist (name '("." ".."))
        (goto-char (point-min))
        (re-search-forward (concat " " (regexp-quote name) "$"))
        (should (equal (dired-get-filename 'no-dir t) name))
        (should-error (dired-clipboard-cut) :type 'user-error)
        (should (equal (current-kill 0) "previous"))))))

(ert-deftest dired-clipboard-prefix-selection ()
  "Use the file at point with C-u and two files with a numeric prefix."
  (dired-clipboard-tests--with-file
    (let ((other (expand-file-name "other.txt" dir)))
      (write-region "other" nil other)
      (revert-buffer)
      (dired-goto-file other)
      (dired-mark 1)
      (dolist (command '(dired-clipboard-copy dired-clipboard-cut))
        (dired-goto-file file)
        (let ((current-prefix-arg '(4)))
          (call-interactively command)
          (should (equal (current-kill 0) file)))
        (let ((current-prefix-arg 2))
          (call-interactively command)
          (should (equal (current-kill 0) (concat file "\n" other))))))))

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

(ert-deftest dired-clipboard-paste-literal-tilde ()
  "Paste a file named ~ under its literal name."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/~" dir)))
      (make-directory (file-name-directory source))
      (write-region "source" nil source)
      (kill-new source)
      (dired-clipboard-paste)
      (should (file-regular-p (file-name-concat dir "~"))))))

(ert-deftest dired-clipboard-copy-through-directory-symlink ()
  "Never back up the source when a directory alias hides a self-copy."
  (dired-clipboard-tests--with-file
    (let ((dired-backup-overwrite 'always)
          (backup-directory-alist nil)
          (version-control 'never))
      (dired-clipboard-tests--symlink dir (file-name-concat dir "alias"))
      (kill-new (file-name-concat dir "alias/example.txt"))
      (dolist (dired-clipboard-existing-file-policy '(ask error))
        (cl-letf (((symbol-function 'dired-query) (lambda (&rest _) t)))
          (dired-clipboard-paste))
        (should (file-exists-p file))
        (should-not (file-exists-p (make-backup-file-name file))))
      (dired-clipboard-paste)
      (should (file-exists-p (file-name-concat dir "example copy.txt"))))))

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

(ert-deftest dired-clipboard-cut-through-directory-symlink ()
  "Leave a cut file in place when its directory has a second name."
  (dired-clipboard-tests--with-file
    (dired-clipboard-tests--symlink dir (expand-file-name "alias" dir))
    (kill-new (propertize (expand-file-name "alias/example.txt" dir)
                          'dired-clipboard-operation 'cut))
    (dired-clipboard-paste)
    (should (file-exists-p file))
    (should-not (file-exists-p (expand-file-name "example copy.txt" dir)))))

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

(ert-deftest dired-clipboard-wayland-uri-cut ()
  "Only a live wl-copy owner can supply cut semantics for its own URIs."
  (dired-clipboard-tests--with-file
    (let ((dired-clipboard-file-clipboard-backends '(wayland))
          (dired-clipboard-wayland-target 'uri-list)
          (owner (make-pipe-process :name "test-wl-copy" :noquery t))
          (uri (concat (dired-clipboard--file-to-uri file) "\r\n"))
          (copy (expand-file-name "example copy.txt" dir)))
      (unwind-protect
          (cl-letf (((symbol-function 'dired-clipboard--wl-copy-available-p)
                     (lambda () t))
                    ((symbol-function 'gui-get-selection)
                     (lambda (_selection type)
                       (when (eq type 'text/uri-list) uri))))
            (cl-letf (((symbol-function 'make-process) (lambda (&rest _) owner)))
              (dired-clipboard-cut))
            (dired-clipboard-paste)
            (should-not (file-exists-p copy))
            (let* ((other (expand-file-name "other.txt" dir))
                   (original-uri uri))
              (write-region "other" nil other)
              (setq uri (concat (dired-clipboard--file-to-uri other) "\r\n"))
              (dired-clipboard-paste)
              (should (file-exists-p (expand-file-name "other copy.txt" dir)))
              (setq uri original-uri))
            (delete-process owner)
            (dired-clipboard-paste)
            (should (file-exists-p copy)))
        (when (process-live-p owner)
          (delete-process owner))))))

(ert-deftest dired-clipboard-plain-paths-local-only ()
  "Keep local absolute paths without expanding home or remote names."
  (let* ((local (file-name-concat temporary-file-directory "~"))
         (text (string-join (list "~" "~/example" "relative" local
                                  "/ssh:example.invalid:/tmp/example"
                                  "/tmp/../ssh:example.invalid:/tmp/example")
                            "\n")))
    (should (equal (dired-clipboard--path-list-content text)
                   (list :operation 'copy :files (list (expand-file-name local)))))))

(ert-deftest dired-clipboard-plain-paths-invalid-line ()
  "A NUL in one line does not prevent pasting a valid local file."
  (dired-clipboard-tests--with-file
    (kill-new (concat file "\0invalid\n" file))
    (dired-clipboard-paste)
    (should (file-exists-p (file-name-concat dir "example copy.txt")))))

(ert-deftest dired-clipboard-dired-paths-preserve-remote-cut ()
  "Keep the original remote path and operation in unmodified Dired text."
  (let* ((files '("/ssh:example.invalid:/tmp/example"))
         (payload (dired-clipboard--file-clipboard-payload files 'cut)))
    (should (equal (dired-clipboard--path-list-content (plist-get payload :text))
                   (list :operation 'cut :files files)))))

(ert-deftest dired-clipboard-plain-cut-text-copies ()
  "A bare cut line in ordinary text must not move a file."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/plain.txt" dir)))
      (make-directory (file-name-directory source))
      (write-region "plain" nil source)
      (kill-new (concat "cut\n" (dired-clipboard--file-to-uri source)))
      (dired-clipboard-paste)
      (should (file-exists-p source))
      (should (file-exists-p (expand-file-name "plain.txt" dir))))))

(ert-deftest dired-clipboard-nautilus-cut-text-moves ()
  "Honor cut in Nautilus text when explicitly enabled."
  (dired-clipboard-tests--with-file
    (let ((dired-clipboard-allow-plain-text-cut t)
          (source (expand-file-name "other/move.txt" dir)))
      (make-directory (file-name-directory source))
      (write-region "move" nil source)
      (kill-new (concat "x-special/nautilus-clipboard\ncut\n"
                        (dired-clipboard--file-to-uri source)))
      (dired-clipboard-paste)
      (should-not (file-exists-p source))
      (should (file-exists-p (expand-file-name "move.txt" dir))))))

(ert-deftest dired-clipboard-default-plain-text-cut-copies ()
  "Copy files from cut text in the kill ring or clipboard by default."
  (pcase-dolist (`(,target ,header)
                 '((nil "x-special/nautilus-clipboard")
                   (UTF8_STRING "x-special/mate-copied-files")
                   (STRING "x-special/nautilus-clipboard")))
    (dired-clipboard-tests--with-file
      (ert-with-temp-directory source
        (let* ((path (file-name-concat source "plain.txt"))
               (text (concat header "\ncut\n" (dired-clipboard--file-to-uri path))))
          (write-region "original" nil path)
          (unless target (kill-new text))
          (cl-letf (((symbol-function 'gui-get-selection)
                     (lambda (_selection type) (when (eq type target) text))))
            (dired-clipboard-paste))
          (should (file-exists-p path))
          (should (file-exists-p (file-name-concat dir "plain.txt"))))))))

(ert-deftest dired-clipboard-disabled-plain-text-cut-keeps-file-cuts ()
  "Dired and file clipboard cuts still move files when text cuts are off."
  (dired-clipboard-tests--with-file
    (let ((dired-clipboard-allow-plain-text-cut nil))
      (ert-with-temp-directory target
        (dired-clipboard-cut)
        (with-current-buffer (dired-noselect target)
          (unwind-protect (dired-clipboard-paste)
            (kill-buffer)))
        (let ((moved (file-name-concat target "example.txt")))
          (should-not (file-exists-p file))
          (should (file-exists-p moved))
          (cl-letf (((symbol-function 'gui-get-selection)
                     (lambda (_selection type)
                       (when (eq type 'x-special/gnome-copied-files)
                         (concat "cut\n" (dired-clipboard--file-to-uri moved))))))
            (dired-clipboard-paste))
          (should (file-exists-p file))
          (should-not (file-exists-p moved)))))))

(ert-deftest dired-clipboard-dangling-link-copy-in-place ()
  "Copy a dangling symlink without replacing the original link."
  (dired-clipboard-tests--with-file
    (let ((link (expand-file-name "link" dir)))
      (dired-clipboard-tests--symlink "missing" link)
      (kill-new link)
      (dired-clipboard-paste)
      (should (equal (file-symlink-p link) "missing"))
      (should (equal (file-symlink-p (expand-file-name "link copy" dir))
                     "missing")))))

(ert-deftest dired-clipboard-dangling-link-cut-conflict ()
  "Move a dangling symlink without overwriting another dangling symlink."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/link" dir))
          (target (expand-file-name "link" dir)))
      (make-directory (file-name-directory source))
      (dired-clipboard-tests--symlink "missing-source" source)
      (dired-clipboard-tests--symlink "missing-target" target)
      (kill-new (propertize source 'dired-clipboard-operation 'cut))
      (dired-clipboard-paste)
      (should-not (file-symlink-p source))
      (should (equal (file-symlink-p target) "missing-target"))
      (should (equal (file-symlink-p (expand-file-name "link copy" dir))
                     "missing-source")))))

(ert-deftest dired-clipboard-plain-directory-symlink ()
  "A trailing slash in a plain path should preserve the directory symlink."
  (dired-clipboard-tests--with-file
    (let ((real (expand-file-name "real" dir))
          (link (expand-file-name "link" dir))
          (dired-copy-dereference nil)
          (dired-clipboard-recursive-copies 'always))
      (make-directory real)
      (dired-clipboard-tests--symlink real link)
      (kill-new (file-name-as-directory link))
      (dired-clipboard-paste)
      (should (equal (file-symlink-p (expand-file-name "link copy" dir)) real)))))

(ert-deftest dired-clipboard-plain-directory-duplicates ()
  "Paste a directory only once with and without a trailing slash."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "src" dir))
          (dired-clipboard-recursive-copies 'always))
      (make-directory source)
      (kill-new (concat source "\n" (file-name-as-directory source)))
      (dired-clipboard-paste)
      (should (file-directory-p (expand-file-name "src copy" dir)))
      (should-not (file-exists-p (expand-file-name "src copy 2" dir))))))

(ert-deftest dired-clipboard-symlink-directory-uri ()
  "A trailing slash in a file URI should preserve the directory symlink."
  (dolist (operation '(copy cut))
    (dired-clipboard-tests--with-file
      (let* ((source (expand-file-name "other/link" dir))
             (target (expand-file-name "link" dir))
             (real (expand-file-name "real" dir))
             (first (expand-file-name "other/first" dir))
             (uris (concat (dired-clipboard--file-to-uri first) "\n"
                           (dired-clipboard--file-to-uri source) "/"))
             (dired-copy-dereference nil)
             (dired-clipboard-recursive-copies 'always))
        (make-directory real)
        (make-directory (file-name-directory source))
        (write-region "first" nil first)
        (dired-clipboard-tests--symlink real source)
        (cl-letf (((symbol-function 'gui-get-selection)
                   (lambda (_selection type)
                     (when (eq type 'x-special/gnome-copied-files)
                       (concat (symbol-name operation) "\n" uris)))))
          (if (and (eq operation 'cut) (eq system-type 'windows-nt)
                   (= emacs-major-version 30) (= emacs-minor-version 1))
              (progn
                (should-error (dired-clipboard-paste) :type 'user-error)
                (should (file-exists-p first))
                (should-not (file-exists-p (expand-file-name "first" dir)))
                (should (equal (file-symlink-p source) real))
                (should-not (file-exists-p target))
                (should-not (file-symlink-p target)))
            (dired-clipboard-paste)
            (should (equal (file-symlink-p target) real))
            (should (equal (file-symlink-p source) (and (eq operation 'copy) real)))))
        (should (file-directory-p real))))))

(ert-deftest dired-clipboard-symlink-live-overwrite ()
  "Replace a confirmed link itself, never the file or directory it names."
  (dolist (directory '(nil t))
    (dired-clipboard-tests--with-file
      (let* ((source (file-name-concat dir "other/item"))
             (target (file-name-concat dir "item"))
             (referent (file-name-concat dir "original"))
             (suffix (if directory "/child" ""))
             (dired-clipboard-existing-file-policy 'ask)
             (dired-clipboard-recursive-copies 'always)
             (dired-backup-overwrite nil))
        (make-directory (file-name-directory (concat source suffix)) t)
        (when directory (make-directory referent))
        (write-region "new" nil (concat source suffix))
        (write-region "old" nil (concat referent suffix))
        (dired-clipboard-tests--symlink referent target)
        (kill-new source)
        (dolist (answer '(?n ?y))
          (let ((prompts 0))
            (cl-letf (((symbol-function 'read-char-choice)
                       (lambda (&rest _) (cl-incf prompts) answer)))
              (dired-clipboard-paste))
            (should (= prompts 1)))
          (should (equal (with-temp-buffer
                           (insert-file-contents (concat referent suffix))
                           (buffer-string))
                         "old"))
          (if (= answer ?n)
              (should (file-symlink-p target))
            (should-not (file-symlink-p target))
            (should (equal (with-temp-buffer
                             (insert-file-contents (concat target suffix))
                             (buffer-string))
                           "new"))))))))

(ert-deftest dired-clipboard-symlink-directory-backup ()
  "Back up the link without moving its directory."
  (dired-clipboard-tests--with-file
    (let ((source (file-name-concat dir "other/item"))
          (target (file-name-concat dir "item"))
          (original (file-name-concat dir "original"))
          (dired-clipboard-existing-file-policy 'ask)
          (dired-backup-overwrite 'always)
          (backup-directory-alist nil)
          (version-control 'never))
      (make-directory original)
      (make-directory (file-name-directory source))
      (write-region "new" nil source)
      (dired-clipboard-tests--symlink original target)
      (kill-new source)
      (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?y)))
        (dired-clipboard-paste))
      (should (file-directory-p original))
      (if (and (eq system-type 'windows-nt)
               (= emacs-major-version 30) (= emacs-minor-version 1))
          (should (file-symlink-p target))
        (should (file-regular-p target))
        (should (file-symlink-p (make-backup-file-name target)))))))

(ert-deftest dired-clipboard-symlink-merge-conflict ()
  "Reject a directory merge before writing through a nested link."
  (dolist (kind '(file directory dangling))
    (dired-clipboard-tests--with-file
      (let* ((source (file-name-concat dir "other/folder"))
             (target (file-name-concat dir "folder"))
             (name (if (eq kind 'directory) "sub/item" "item"))
             (link (file-name-concat target name))
             (referent (file-name-concat dir "original"))
             (suffix (if (eq kind 'directory) "/child" ""))
             (dired-clipboard-existing-file-policy 'ask)
             (dired-clipboard-recursive-copies 'always)
             (dired-backup-overwrite nil))
        (make-directory source t)
        (make-directory (file-name-directory link) t)
        (when (eq kind 'directory)
          (make-directory (file-name-concat source name) t)
          (make-directory referent))
        (unless (eq kind 'dangling)
          (write-region "old" nil (concat referent suffix)))
        (dired-clipboard-tests--symlink referent link)
        (write-region "new" nil (concat (file-name-concat source name) suffix))
        (write-region "new" nil (file-name-concat source "first"))
        (kill-new source)
        (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?!)))
          (dired-clipboard-paste))
        (should (file-symlink-p link))
        (if (eq kind 'dangling)
            (should-not (file-exists-p referent))
          (should (equal (with-temp-buffer
                           (insert-file-contents (concat referent suffix))
                           (buffer-string))
                         "old")))
        (should-not (file-exists-p (file-name-concat target "first")))))))

(ert-deftest dired-clipboard-symlink-dangling-overwrite ()
  "Ask before replacing a dangling symlink and leave its referent alone."
  (dolist (operation '(copy cut))
    (dired-clipboard-tests--with-file
      (let ((source (expand-file-name "other/item" dir))
            (target (expand-file-name "item" dir))
            (dired-clipboard-existing-file-policy 'ask)
            (dired-backup-overwrite nil))
        (make-directory (file-name-directory source))
        (write-region "content" nil source)
        (dired-clipboard-tests--symlink "missing" target)
        (kill-new (propertize source 'dired-clipboard-operation operation))
        (dolist (accept '(nil t))
          (let (queried)
            (cl-letf (((symbol-function 'dired-query)
                       (lambda (_var _prompt path)
                         (setq queried path)
                         accept)))
              (dired-clipboard-paste))
            (should (equal queried target)))
          (should-not (file-exists-p (expand-file-name "missing" dir)))
          (should (eq (file-exists-p source) (or (not accept) (eq operation 'copy))))
          (if accept
              (progn
                (should-not (file-symlink-p target))
                (should (equal (with-temp-buffer
                                 (insert-file-contents target)
                                 (buffer-string))
                               "content")))
            (should (equal (file-symlink-p target) "missing"))))))))

(ert-deftest dired-clipboard-symlink-dangling-backup ()
  "Keep the replaced link itself when Dired backups are enabled."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/item" dir))
          (target (expand-file-name "item" dir))
          (dired-clipboard-existing-file-policy 'ask)
          (dired-backup-overwrite 'always)
          (backup-directory-alist nil)
          (version-control 'never)
          (dired-clipboard-recursive-copies 'always))
      (make-directory source t)
      (dired-clipboard-tests--symlink "missing" target)
      (kill-new source)
      (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?y)))
        (dired-clipboard-paste))
      (should (file-directory-p target))
      (should (equal (file-symlink-p (make-backup-file-name target)) "missing")))))

(ert-deftest dired-clipboard-symlink-dangling-copy-failure ()
  "Keep the destination link if the source disappears during confirmation."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "other/item" dir))
          (target (expand-file-name "item" dir))
          (dired-clipboard-existing-file-policy 'ask)
          (dired-backup-overwrite nil))
      (make-directory (file-name-directory source))
      (write-region "content" nil source)
      (dired-clipboard-tests--symlink "missing" target)
      (kill-new source)
      (cl-letf (((symbol-function 'read-char-choice)
                 (lambda (&rest _) (delete-file source) ?y)))
        (dired-clipboard-paste))
      (should-not (file-exists-p source))
      (should (equal (file-symlink-p target) "missing")))))

(ert-deftest dired-clipboard-newline-kill-roundtrip ()
  "Keep a path containing a newline intact without creating the file."
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "two\nlines.txt" dir)))
      (cl-letf (((symbol-function 'dired-get-marked-files)
                 (lambda (&rest _) (list source))))
        (dired-clipboard-copy))
      (should (equal (dired-clipboard--path-list-content (current-kill 0))
                     (list :operation 'copy :files (list source)))))))

(ert-deftest dired-clipboard-newline-filename-kill-ring ()
  "Preserve newlines inside a file name through the kill ring."
  (skip-when (eq system-type 'windows-nt))
  (dired-clipboard-tests--with-file
    (let ((source (expand-file-name "two\nlines.txt" dir)))
      (write-region "lines" nil source)
      (cl-letf (((symbol-function 'dired-get-marked-files)
                 (lambda (&rest _) (list source))))
        (dired-clipboard-copy))
      (dired-clipboard-paste)
      (should (file-exists-p (expand-file-name "two\nlines copy.txt" dir))))))

(ert-deftest dired-clipboard-region-keys ()
  "Respect Transient Mark mode and the user's empty region setting."
  (dired-clipboard-tests--with-file
    (dired-clipboard-mode 1)
    (let ((transient-mark-mode nil)
          (use-empty-active-region nil))
      (set-mark (point))
      (forward-char)
      (should (eq (key-binding (kbd "M-w")) 'dired-clipboard-copy))
      (should (eq (key-binding (kbd "C-w")) 'dired-clipboard-cut))
      (setq transient-mark-mode t)
      (should (eq (key-binding (kbd "M-w")) 'kill-ring-save))
      (should (eq (key-binding (kbd "C-w")) 'kill-region))
      (should (eq (key-binding (kbd "C-y")) 'dired-clipboard-paste))
      (should-error (dired-clipboard-cut) :type 'user-error)
      (goto-char (mark))
      (should (eq (key-binding (kbd "M-w")) 'dired-clipboard-copy))
      (setq use-empty-active-region t)
      (should (eq (key-binding (kbd "M-w")) 'kill-ring-save)))))

(ert-deftest dired-clipboard-wdired-keys ()
  "Keep editing keys in WDired and restore file keys on return."
  (dired-clipboard-tests--with-file
    (dired-clipboard-mode 1)
    (wdired-change-to-wdired-mode)
    (unwind-protect
        (progn
          (should (eq (key-binding (kbd "M-w")) 'kill-ring-save))
          (should (eq (key-binding (kbd "C-w")) 'kill-region))
          (should (eq (key-binding (kbd "C-y")) 'yank)))
      (wdired-abort-changes))
    (should (eq (key-binding (kbd "C-y")) 'dired-clipboard-paste))))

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

(provide 'dired-clipboard-tests)

;;; dired-clipboard-tests.el ends here
