;;; dired-clipboard-common.el --- Shared Dired clipboard utilities -*- lexical-binding: t; -*-

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)

(defgroup dired-clipboard nil
  "Copy and paste Dired files via the clipboard."
  :group 'dired
  :prefix "dired-clipboard-")

(defcustom dired-clipboard-debug nil
  "When non-nil, log clipboard backend failures in *Messages*.
Error messages from external programs may include file names."
  :type 'boolean
  :group 'dired-clipboard)

(defcustom dired-clipboard-use-native-file-clipboard t
  "Whether to use native file clipboard formats on Windows and macOS.
On Windows this uses the Explorer FileDrop clipboard format through
PowerShell/.NET.  On macOS this uses NSPasteboard file URLs through
osascript and AppleScriptObjC.

The enabled backend order is controlled by
`dired-clipboard-file-clipboard-backends'."
  :type 'boolean
  :group 'dired-clipboard)

(defconst dired-clipboard--file-uri-path-chars
  (append url-unreserved-chars '(?/ ?:))
  "Characters left unescaped in file URI paths.")

(defun dired-clipboard--debug (format-string &rest args)
  "Log FORMAT-STRING with ARGS when debugging and always return nil."
  (when dired-clipboard-debug
    (apply #'message (concat "dired-clipboard: " format-string) args))
  nil)

(defun dired-clipboard--find-executable (program)
  "Find PROGRAM or log its absence when debugging."
  (or (executable-find program)
      (dired-clipboard--debug "%s not found" program)))

(defun dired-clipboard--report-process-failure (program status stderr)
  "Log PROGRAM's exit STATUS and a short excerpt from the STDERR file."
  (let ((detail (with-temp-buffer
                  (insert-file-contents stderr nil 0 512)
                  (string-trim (buffer-string)))))
    (dired-clipboard--debug
     "%s %s%s" (file-name-nondirectory program)
     (if (integerp status) (format "exited with status %s" status) status)
     (if (string-empty-p detail) "" (concat ": " detail)))))

(defun dired-clipboard--call-process (program input &rest args)
  "Run PROGRAM with ARGS and optional INPUT, returning stdout on success."
  (when-let* ((executable (dired-clipboard--find-executable program)))
    (with-temp-buffer
      (let* ((stderr (when dired-clipboard-debug
                       (make-temp-file "dired-clipboard-stderr-")))
             (output (list (current-buffer) stderr)))
        (unwind-protect
            (let ((status
                   (apply #'call-process-region input nil
                          executable nil output nil args)))
              (cond ((equal status 0) (buffer-string))
                    (stderr (dired-clipboard--report-process-failure
                             program status stderr))))
          (when stderr (delete-file stderr)))))))

(defun dired-clipboard--lines (text)
  "Return non-empty lines from TEXT."
  (when (stringp text)
    (split-string text "\n" t "\r\\'")))

(defun dired-clipboard--file-to-uri (file)
  "Return a file URI for local FILE."
  (let ((path (expand-file-name file)))
    (if (and (eq system-type 'windows-nt)
             (string-match "\\`//\\([^/]+\\)\\(/.*\\)" path))
        (concat "file://"
                (match-string 1 path)
                (url-hexify-string
                 (match-string 2 path)
                 dired-clipboard--file-uri-path-chars))
      (concat "file://"
              (unless (string-prefix-p "/" path) "/")
              (url-hexify-string path dired-clipboard--file-uri-path-chars)))))

(defun dired-clipboard--local-path (name)
  "Return normalized NAME if local and absolute before and after expansion."
  (when (and (not (string-search "\0" name))
             (not (string-prefix-p "~" name))
             (file-name-absolute-p name)
             (not (file-remote-p name)))
    (let* ((path (directory-file-name (expand-file-name name)))
           ;; An added drive letter hides a TRAMP prefix after ../ expansion.
           (check (if (and (eq system-type 'windows-nt)
                           (string-prefix-p "/" name)
                           (string-match-p "\\`[[:alpha:]]:/" path))
                      (substring path 2)
                    path)))
      (unless (file-remote-p check)
        path))))

(defun dired-clipboard--uri-to-file (uri)
  "Return a local file name from file URI."
  (when (string-match-p "\\`file:" uri)
    (let* ((url (url-generic-parse-url uri))
           (host (url-host url))
           (path (url-filename url)))
      (when (and path
                 (or (eq system-type 'windows-nt)
                     (null host)
                     (string-empty-p host)
                     (string= host "localhost")))
        (setq path (decode-coding-string (url-unhex-string path t) 'utf-8-unix))
        (when (eq system-type 'windows-nt)
          (cond
           ((and host
                 (not (string-empty-p host))
                 (not (string= host "localhost")))
            (setq path (concat "//" host path)))
           ((string-match-p "\\`/[[:alpha:]]:" path)
            (setq path (substring path 1)))))
        (dired-clipboard--local-path path)))))

(defun dired-clipboard--parse-uri-list (text)
  "Return local file names from a text/uri-list TEXT."
  (seq-keep #'dired-clipboard--uri-to-file (dired-clipboard--lines text)))

(defun dired-clipboard--clipboard-content (files &optional operation)
  "Return a clipboard content plist for FILES and OPERATION."
  (list :operation (or operation 'copy)
        :files files))

(provide 'dired-clipboard-common)

;;; dired-clipboard-common.el ends here
