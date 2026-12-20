;;; dired-clipboard-test-formats.el --- File URIs, plain paths and cut metadata -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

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

(provide 'dired-clipboard-test-formats)

;;; dired-clipboard-test-formats.el ends here
