;;; dired-clipboard-test-backends.el --- Backend selection, diagnostics and desktop integration -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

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

(ert-deftest dired-clipboard-wayland-target-detects-mate ()
  "MATE desktops use Caja's copied-files MIME target."
  (let ((dired-clipboard-wayland-target 'auto)
        (process-environment
         (cons "XDG_CURRENT_DESKTOP=MATE" process-environment)))
    (should (eq (dired-clipboard--wayland-target) 'mate))
    (should (equal (dired-clipboard--wayland-mime-and-data
                    "copy\nfile:///tmp/example" "file:///tmp/example\r\n")
                   '("x-special/mate-copied-files" . "copy\nfile:///tmp/example")))))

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

(provide 'dired-clipboard-test-backends)

;;; dired-clipboard-test-backends.el ends here
