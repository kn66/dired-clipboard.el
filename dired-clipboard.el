;;; dired-clipboard.el --- Copy and paste Dired files via clipboard -*- lexical-binding: t; -*-

;; Author: kn66
;; Version: 0.1.0
;; Keywords: files, convenience
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; This package adds Dired file clipboard commands:
;;
;; - M-w copies marked files/directories to the clipboard, or the file at
;;   point when no files are marked.
;; - C-w cuts marked files/directories to the clipboard, or the file at
;;   point when no files are marked.
;; - C-y pastes files/directories from the clipboard into the current Dired directory.
;; - M-w/C-w fall back to the default bindings while the region is active.
;; - M-w/C-w/C-y fall back to the default bindings while editing file names in WDired.

;;; Code:

(require 'dired)
(require 'dired-aux)
(require 'select)
(require 'seq)
(require 'subr-x)
(require 'dired-clipboard-common)
(require 'dired-clipboard-windows)
(require 'dired-clipboard-macos)
(require 'dired-clipboard-wayland)

(declare-function xselect--encode-string "select"
                  (type str &optional can-modify prefer-string-to-c-string))

(defcustom dired-clipboard-recursive-copies 'inherit
  "How `dired-clipboard-paste' handles directory copies.
The default `inherit' uses `dired-recursive-copies' at paste time."
  :type '(choice (const :tag "Use Dired's recursive copy setting" inherit)
                 (const :tag "Ask for each top-level directory" top)
                 (const :tag "Ask for each directory" t)
                 (const :tag "Always" always)
                 (const :tag "Never" nil))
  :group 'dired-clipboard)

(defcustom dired-clipboard-keep-marker 'inherit
  "Marker used for files created by `dired-clipboard-paste'.
The default `inherit' uses `dired-keep-marker-copy' for copies and
`dired-keep-marker-rename' for moves at paste time.  A character marks
each pasted file.  The value t keeps the source mark when available,
and nil leaves pasted files unmarked."
  :type '(choice (const :tag "Use Dired's copy or rename setting" inherit)
                 (const :tag "Do not mark pasted files" nil)
                 (const :tag "Keep the source mark" t)
                 (character :tag "Marker character"))
  :group 'dired-clipboard)

(defcustom dired-clipboard-existing-file-policy 'rename
  "How `dired-clipboard-paste' handles existing destination files.
The value `rename' pastes using the first available name like
\"file copy.txt\" or \"file copy 2.txt\".

The value `ask' lets Dired prompt before overwriting an existing file.
The old value `error' has the same effect as `ask'."
  :type '(choice (const :tag "Paste with a unique name" rename)
                 (const :tag "Ask before overwriting" ask)
                 (const :tag "Ask before overwriting (legacy)" error))
  :group 'dired-clipboard)

(defcustom dired-clipboard-allow-plain-text-cut nil
  "Whether to honor Nautilus or MATE cut headers in plain text.
By default, pasting such text from the clipboard or kill ring copies
the files.  Dired cuts and file clipboard formats are unaffected."
  :type 'boolean
  :group 'dired-clipboard)

(defcustom dired-clipboard-file-clipboard-backends '(windows macos wayland)
  "OS/environment file clipboard backends tried in order.
Each symbol names an entry in
`dired-clipboard-file-clipboard-backend-alist'.  Unknown or
unavailable backends are skipped.  The generic Emacs selection and
kill-ring fallback is always used after these backends fail."
  :type '(repeat
          (choice
           (const :tag "Windows Explorer FileDrop" windows)
           (const :tag "macOS Finder NSPasteboard" macos)
           (const :tag "Wayland wl-copy" wayland)
           (symbol :tag "Custom backend")))
  :group 'dired-clipboard)

(defvar dired-clipboard--moved-paths (make-hash-table :test #'equal)
  "Source paths moved in this Emacs session since their last Dired cut.")

(defconst dired-clipboard--copied-files-targets
  '(x-special/gnome-copied-files
    x-special/mate-copied-files)
  "File-manager clipboard targets using copy/cut followed by file URIs.")

(defvar dired-clipboard-file-clipboard-backend-alist
  '((windows
     :label "Windows Explorer FileDrop"
     :available dired-clipboard--windows-backend-available-p
     :copy dired-clipboard--copy-windows-file-clipboard
     :paste-content dired-clipboard--windows-content-from-clipboard)
    (macos
     :label "macOS Finder NSPasteboard"
     :available dired-clipboard--macos-backend-available-p
     :copy dired-clipboard--copy-macos-file-clipboard
     :paste-content dired-clipboard--macos-content-from-clipboard)
    (wayland
     :label "Wayland wl-copy"
     :available dired-clipboard--wayland-backend-available-p
     :copy dired-clipboard--copy-wayland-file-clipboard))
  "Alist of OS/environment file clipboard backend definitions.
Each entry is (NAME . PLIST).  PLIST may contain these keys:

:label is a human-readable backend name.
:available is an optional predicate called with OPERATION and
  PAYLOAD.  OPERATION is `copy', `paste' or `paste-content'.  PAYLOAD
  is the file clipboard payload plist for copy operations and nil for
  paste operations.
:copy is a function called with the file clipboard payload plist.
:paste is a function called with no arguments and returning file
  names represented by the current OS clipboard.
:paste-content is a function called with no arguments and returning a
  plist with :operation and :files represented by the current OS clipboard.

Users can add entries here and include their names in
`dired-clipboard-file-clipboard-backends'.")

(defun dired-clipboard--selection-target-value (target value)
  "Return TARGET text property from selection VALUE."
  (and (stringp value)
       (get-text-property 0 target value)))

(defun dired-clipboard--clipboard-target-available-p (selection type value)
  "Return non-nil if VALUE provides TYPE for the CLIPBOARD SELECTION."
  (and (eq selection 'CLIPBOARD)
       (dired-clipboard--selection-target-value type value)))

(defun dired-clipboard--local-files (files)
  "Return local expanded file names from FILES."
  (seq-keep (lambda (file)
              (unless (file-remote-p file)
                (expand-file-name file)))
            files))

(defun dired-clipboard--convert-clipboard-target (selection type value)
  "Convert VALUE to clipboard target TYPE."
  (when-let* ((text (dired-clipboard--clipboard-target-available-p
                     selection type value)))
    (cons type (cdr (xselect--encode-string 'TEXT text t)))))

(defun dired-clipboard--install-selection-converters ()
  "Extend existing selection converters for Dired clipboard data."
  (dolist (target (cons 'text/uri-list dired-clipboard--copied-files-targets))
    (let* ((old (alist-get target selection-converter-alist))
           (pair (cond ((null old) '(ignore . ignore))
                       ((functionp old) (cons #'always old))
                       (t old)))
           (predicate (car pair))
           (convert (cdr pair)))
      (unless (advice-function-member-p #'dired-clipboard--convert-clipboard-target
                                        convert)
        (add-function :before-until (var predicate)
                      #'dired-clipboard--clipboard-target-available-p)
        (add-function :before-until (var convert)
                      #'dired-clipboard--convert-clipboard-target)
        (setf (alist-get target selection-converter-alist)
              (cons predicate convert))))))

(defun dired-clipboard--parse-copied-files-content (text &optional plain-text)
  "Return a plist for copy/cut plus file URI clipboard TEXT.
For PLAIN-TEXT, cut requires a file manager header and a non-nil
`dired-clipboard-allow-plain-text-cut'."
  (let* ((lines (dired-clipboard--lines text))
         (header (member (car lines) '("x-special/nautilus-clipboard"
                                       "x-special/mate-copied-files"))))
    (when header
      (setq lines (cdr lines)))
    (when (member (car lines) '("copy" "cut"))
      (list :operation
            (if (and (equal (car lines) "cut")
                     (or (not plain-text)
                         (and header dired-clipboard-allow-plain-text-cut)))
                'cut
              'copy)
            :files (seq-keep #'dired-clipboard--uri-to-file (cdr lines))))))

(defun dired-clipboard--parse-path-list (text)
  "Return local absolute file names from newline-separated TEXT."
  (seq-keep #'dired-clipboard--local-path (dired-clipboard--lines text)))

(defun dired-clipboard--selection (data-type)
  "Return clipboard data for DATA-TYPE, or nil if unavailable.
For TARGETS, return the advertised clipboard formats."
  (when (fboundp 'gui-get-selection)
    (ignore-errors
      (gui-get-selection 'CLIPBOARD data-type))))

(defun dired-clipboard--current-kill ()
  "Return the latest kill-ring entry, or nil."
  (let ((kill-ring-yank-pointer kill-ring))
    (ignore-errors
      (current-kill 0 t))))

(defun dired-clipboard--entry-exists-p (file)
  "Return non-nil if FILE exists, including dangling symbolic links."
  (or (file-exists-p file) (file-symlink-p file)))

(defun dired-clipboard--existing-clipboard-content (content)
  "Return CONTENT with only existing files, or nil when none exist.
Record the number of distinct missing paths in :missing-count if any."
  (when-let* ((paths (seq-uniq (plist-get content :files)))
              (files (seq-filter #'dired-clipboard--entry-exists-p paths)))
    (let ((result (plist-put (copy-sequence content) :files files))
          (missing (- (length paths) (length files))))
      (if (> missing 0)
          (plist-put result :missing-count missing)
        result))))

(defun dired-clipboard--path-list-content (text)
  "Recover original file names and operation from unmodified Dired TEXT."
  (when (and (stringp text) (> (length text) 0))
    (let ((files (get-text-property 0 'dired-clipboard-files text))
          (operation (get-text-property 0 'dired-clipboard-operation text)))
      (if (and files (equal text (string-join files "\n")))
          (dired-clipboard--clipboard-content files operation)
        (dired-clipboard--clipboard-content
         (dired-clipboard--parse-path-list text) (unless files operation))))))

(defun dired-clipboard--file-clipboard-payload (files &optional operation)
  "Return a file clipboard payload plist for FILES."
  (let* ((operation (or operation 'copy))
         (operation-name (symbol-name operation))
         (text (string-join files "\n"))
         (local-files (dired-clipboard--local-files files))
         (local-uris (mapcar #'dired-clipboard--file-to-uri local-files))
         (uri-list (when local-uris
                     (concat (string-join local-uris "\r\n") "\r\n")))
         (copied-files-list
          (when local-uris
            ;; Nautilus rejects empty lines in this MIME payload.
            (concat operation-name "\n"
                    (string-join local-uris "\n"))))
         (selection
          (if local-uris
              (propertize text 'text/uri-list uri-list
                          'x-special/gnome-copied-files copied-files-list
                          'x-special/mate-copied-files copied-files-list)
            text)))
    (list :operation operation
          :files files
          :text (propertize text 'dired-clipboard-operation operation
                            'dired-clipboard-files files)
          :local-files local-files
          :local-uris local-uris
          :uri-list uri-list
          :copied-files-list copied-files-list
          :gnome-list copied-files-list
          :selection selection)))

(defun dired-clipboard--file-clipboard-backend-handler (definition operation)
  "Return DEFINITION's handler for OPERATION."
  (let ((handler (plist-get definition
                            (pcase operation
                              ('copy :copy)
                              ('paste-content :paste-content)
                              ('paste :paste)))))
    (and (functionp handler) handler)))

(defun dired-clipboard--file-clipboard-backend-available-p
    (definition operation payload)
  "Return non-nil if DEFINITION can handle OPERATION with PAYLOAD."
  (let ((predicate (plist-get definition :available)))
    (if predicate
        (and (functionp predicate)
             (funcall predicate operation payload))
      t)))

(defun dired-clipboard--call-file-clipboard-backend
    (name operation &optional payload)
  "Call file clipboard backend NAME for OPERATION with optional PAYLOAD."
  (when-let* ((definition
               (alist-get name dired-clipboard-file-clipboard-backend-alist))
              (handler
               (dired-clipboard--file-clipboard-backend-handler
                definition operation)))
    (condition-case err
        (when (dired-clipboard--file-clipboard-backend-available-p
               definition operation payload)
          (if (eq operation 'copy)
              (funcall handler payload)
            (funcall handler)))
      (error
       (dired-clipboard--debug "%s %s failed: %s"
                               name operation (error-message-string err))))))

(defun dired-clipboard--copy-with-file-backends (payload)
  "Copy PAYLOAD through the first successful file clipboard backend.
Return the backend name that claimed the clipboard."
  (seq-find (lambda (name)
              (dired-clipboard--call-file-clipboard-backend name 'copy payload))
            dired-clipboard-file-clipboard-backends))

(defun dired-clipboard--content-from-file-backends (&optional missing)
  "Return clipboard content from the first backend with existing paths.
Return MISSING if backends supplied paths but none exist."
  (let* (fallback
         (filter (lambda (content)
                   (when (plist-get content :files)
                     (setq fallback missing)
                     (dired-clipboard--existing-clipboard-content content)))))
    (or (seq-some
         (lambda (name)
           (or (funcall filter (dired-clipboard--call-file-clipboard-backend
                                name 'paste-content))
               (when-let* ((files (dired-clipboard--call-file-clipboard-backend
                                   name 'paste)))
                 (funcall filter (dired-clipboard--clipboard-content files)))))
         dired-clipboard-file-clipboard-backends)
        fallback)))

(defun dired-clipboard--content-from-kill-ring (skip-cut)
  "Return existing files from the latest kill, ignoring cuts if SKIP-CUT."
  (let* ((text (dired-clipboard--current-kill))
         (content (or (dired-clipboard--existing-clipboard-content
                       (dired-clipboard--parse-copied-files-content text t))
                      (dired-clipboard--existing-clipboard-content
                       (dired-clipboard--path-list-content text)))))
    (unless (and skip-cut (eq (plist-get content :operation) 'cut))
      content)))

(defun dired-clipboard--content-from-clipboard ()
  "Return the first clipboard content with existing files.
Any advertised clipboard format supersedes an older kill-ring cut."
  (let* ((backend (dired-clipboard--content-from-file-backends 'missing))
         (selected (eq backend 'missing))
         (file-selection
          (lambda (target)
            (let ((value (dired-clipboard--selection target)))
              (when (and (stringp value) (not (string-empty-p value)))
                (setq selected t))
              value))))
    (or (unless selected backend)
        (seq-some
         (lambda (target)
           (dired-clipboard--existing-clipboard-content
            (dired-clipboard--parse-copied-files-content
             (funcall file-selection target))))
         dired-clipboard--copied-files-targets)
        (let ((text (or (dired-clipboard--selection 'UTF8_STRING)
                        (dired-clipboard--selection 'STRING))))
          (or (dired-clipboard--existing-clipboard-content
               (dired-clipboard--parse-copied-files-content text t))
              (dired-clipboard--existing-clipboard-content
               (dired-clipboard--uri-list-content
                (funcall file-selection 'text/uri-list)))
              (if text
                  (dired-clipboard--existing-clipboard-content
                   (dired-clipboard--path-list-content text))
                (dired-clipboard--content-from-kill-ring
                 (or selected
                     (not (seq-empty-p (dired-clipboard--selection 'TARGETS)))))))))))

(defun dired-clipboard--move-key (file)
  "Return the move key for FILE, resolving symlinks only in its parent."
  (let ((path (directory-file-name (expand-file-name file))))
    (concat (file-truename (file-name-directory path))
            (file-name-nondirectory path))))

(defun dired-clipboard--copy-files (files &optional operation)
  "Copy FILES to the kill ring and system clipboard.
OPERATION is either `copy' or `cut'."
  (let* ((payload (dired-clipboard--file-clipboard-payload files operation))
         (text (plist-get payload :text))
         (selection (plist-get payload :selection))
         (clipboard-owned
          (and (plist-get payload :local-uris)
               (dired-clipboard--copy-with-file-backends payload))))
    (if clipboard-owned
        (let ((interprogram-cut-function nil))
          (kill-new text))
      (dired-clipboard--stop-wl-copy)
      (kill-new text)
      (when (fboundp 'gui-set-selection)
        (when (plist-get payload :local-uris)
          (dired-clipboard--install-selection-converters))
        (ignore-errors
          (gui-set-selection 'CLIPBOARD selection))))
    (when (eq operation 'cut)
      (dolist (file files)
        (remhash (dired-clipboard--move-key file) dired-clipboard--moved-paths)))))

(defun dired-clipboard--ensure-not-wdired ()
  "Signal an error when called from WDired."
  (when (derived-mode-p 'wdired-mode)
    (user-error "M-w/C-w/C-y are disabled while editing Dired entries")))

(defun dired-clipboard--copy-name (file index)
  "Return a copy-style name for FILE at numeric INDEX."
  (let* ((directory-p (file-directory-p file))
         (name (file-name-nondirectory (directory-file-name file)))
         (root (if directory-p name (file-name-sans-extension name)))
         (extension (if directory-p "" (file-name-extension name t)))
         (suffix (if (= index 1) " copy" (format " copy %d" index))))
    (concat root suffix extension)))

(defun dired-clipboard--paste-destination (file directory &optional move-p)
  "Return the paste destination for FILE in DIRECTORY.
If FILE is already in DIRECTORY, return FILE unchanged so Dired skips
the operation, except when copying with the `rename' policy."
  (let* ((source (directory-file-name (expand-file-name file)))
         (destination (file-name-concat directory
                                        (file-name-nondirectory source)))
         (index 1))
    (cond
     ;; Compare parents so aliases match without following the final link.
     ((and (or move-p (not (eq dired-clipboard-existing-file-policy 'rename)))
           (file-equal-p (file-name-directory source) directory))
      file)
     ((eq dired-clipboard-existing-file-policy 'rename)
      (while (dired-clipboard--entry-exists-p destination)
        (setq destination (file-name-concat
                           directory (dired-clipboard--copy-name file index))
              index (1+ index)))
      destination)
     (t destination))))

(defun dired-clipboard--copy-marked-files (operation arg)
  "Put files selected by prefix ARG on the clipboard for OPERATION.
OPERATION is either `copy' or `cut'."
  (dired-clipboard--ensure-not-wdired)
  (when (use-region-p)
    (user-error "Dired file %s is disabled while the region is active" operation))
  (let* ((files (dired-get-marked-files nil arg nil nil "No file at point"))
         (count (length files)))
    (when (eq operation 'cut)
      (dolist (file files)
        (when (member (file-name-nondirectory (directory-file-name file)) '("." ".."))
          (user-error "Cannot cut `.' or `..'"))))
    (dired-clipboard--copy-files files operation)
    (message (if (eq operation 'cut)
                 (ngettext "%d item cut to clipboard"
                           "%d items cut to clipboard" count)
               (ngettext "%d item copied to clipboard"
                         "%d items copied to clipboard" count))
             count)))

;;;###autoload
(defun dired-clipboard-copy (&optional arg)
  "Copy marked Dired files or the file at point to the clipboard.
With a plain prefix ARG, use only the file at point.  With a numeric
ARG, select that many files as in `dired-get-marked-files'."
  (interactive "P" dired-mode)
  (dired-clipboard--copy-marked-files 'copy arg))

;;;###autoload
(defun dired-clipboard-cut (&optional arg)
  "Cut marked Dired files or the file at point to the clipboard.
With a plain prefix ARG, use only the file at point.  With a numeric
ARG, select that many files as in `dired-get-marked-files'."
  (interactive "P" dired-mode)
  (dired-clipboard--copy-marked-files 'cut arg))

(defun dired-clipboard--source-mark (file)
  "Return the first mark for FILE in an open Dired buffer."
  (seq-some (lambda (buffer)
              (with-current-buffer buffer (dired-file-marker file)))
            (dired-buffers-for-dir (file-name-directory file)
                                   (file-name-nondirectory file))))

(defun dired-clipboard--confirm-recursion (from)
  "Confirm recursive copying of FROM before changing an existing target."
  (unless (and dired-recursive-copies
               (or (eq dired-recursive-copies 'always)
                   (yes-or-no-p (format "Copy %s recursively? " from))))
    (signal 'file-error (list "Recursive copy declined" from)))
  'always)

(defun dired-clipboard--check-merge-links (from to)
  "Reject a merge of FROM into TO that would write through a symlink."
  (dolist (entry (directory-files-and-attributes
                  from nil directory-files-no-dot-files-regexp t))
    (let* ((name (car entry))
           (target (file-name-concat to name)))
      (when (file-symlink-p target)
        (signal 'file-error (list "Cannot merge over symbolic link" target)))
      (when (and (eq t (file-attribute-type (cdr entry)))
                 (file-directory-p target))
        (dired-clipboard--check-merge-links (file-name-concat from name) target)))))

;; Dired overwrite state
;;
;; `dired-create-files' binds these variables dynamically around its
;; callbacks.  Keep access here so the file operations only need Dired's
;; overwrite decision.
(defvar overwrite-query)
(defvar overwrite-backup-query)
(defvar dired-overwrite-confirmed)

(defun dired-clipboard--dired-prepare-overwrite (to overwrite &optional link)
  "Check Dired's OVERWRITE decision and handle any backup of TO.
Dired skips the prompt for a dangling LINK.  In that case, ask using
the batch's overwrite answer and recheck the link before backing it up."
  (unless (or overwrite
              (and link
                   (dired-query 'overwrite-query "Overwrite `%s'?" to)
                   (equal link (file-symlink-p to))
                   (not (file-exists-p to))))
    (signal 'file-already-exists (list "File exists" to)))
  (let ((dired-overwrite-confirmed t))
    (dired-handle-overwrite to)))

(defun dired-clipboard--single-file-paster (creator operation destination)
  "Return a function of FILE and MARK sharing answers within one paste."
  ;; Dired dynamically binds both answers per call.  Restore them before
  ;; the query and retain them even when CREATOR signals a file error.
  (let (answer backup)
    (lambda (file mark)
      (dired-create-files
       (lambda (from to overwrite)
         (unwind-protect
             (funcall creator from to overwrite)
           (setq answer overwrite-query
                 backup overwrite-backup-query)))
       operation (list file)
       (lambda (from)
         (setq overwrite-query answer
               overwrite-backup-query backup)
         (funcall destination from))
       mark))))

;; File operations

(defun dired-clipboard--copy-with-overwrite (from to overwrite)
  "Copy FROM to TO, applying Dired's OVERWRITE decision to TO."
  (let ((directory (eq t (file-attribute-type (file-attributes from)))))
    (when (and directory (file-in-directory-p to from))
      (user-error "Cannot copy `%s' into its subdirectory `%s'" from to))
    (if (and directory (file-directory-p to))
        ;; `copy-directory' appends the source name to an existing directory.
        ;; Back up the actual target, never its parent.
        (progn
          (dired-clipboard--dired-prepare-overwrite to overwrite)
          (when (file-directory-p to)
            (dired-clipboard--check-merge-links from to))
          (let ((dired-backup-overwrite nil))
            (dired-copy-file from (file-name-directory to) overwrite)))
      (dired-copy-file from to overwrite))))

(defun dired-clipboard--replace-link (creator from to link overwrite)
  "Replace LINK at TO using CREATOR on FROM, asking if Dired skipped OVERWRITE."
  (dired-clipboard--dired-prepare-overwrite to overwrite link)
  (unwind-protect
      (progn
        (when (equal link (file-symlink-p to))
          (delete-file to))
        (let ((dired-backup-overwrite nil))
          (funcall creator from to nil))
        (unless overwrite (dired-remove-file to)))
    (unless (dired-clipboard--entry-exists-p to)
      (make-symbolic-link link to))))

(defun dired-clipboard--unsafe-directory-link-rename-p ()
  "Return non-nil if renaming a directory link can move its referent."
  (and (eq system-type 'windows-nt)
       (= emacs-major-version 30) (= emacs-minor-version 1)))

(defun dired-clipboard--validate-paste (files target move-p)
  "Check FILES before copying or moving them into TARGET.
When MOVE-P is non-nil, also check for unsafe directory link moves."
  (let ((unsafe-links (and move-p
                           (dired-clipboard--unsafe-directory-link-rename-p))))
    (dolist (file files)
      (let ((path (directory-file-name file)))
        (when (file-directory-p path)
          (if (file-symlink-p path)
              (when (and unsafe-links
                         (not (file-equal-p (file-name-directory path) target)))
                (user-error "Emacs 30.1 on Windows cannot safely move directory link `%s'" path))
            (when (file-in-directory-p target path)
              (user-error "Cannot %s `%s' into itself or a subdirectory"
                          (if move-p "move" "copy") path))))))))

(defun dired-clipboard--file-creator (move-p)
  "Return a Dired file creator that moves files if MOVE-P, otherwise copies."
  (let ((creator
         (if move-p
             (lambda (from to overwrite)
               (dired-rename-file from to overwrite)
               (puthash (dired-clipboard--move-key from) t
                        dired-clipboard--moved-paths))
           #'dired-clipboard--copy-with-overwrite)))
    (lambda (from to overwrite)
      (when (and overwrite dired-backup-overwrite
                 (dired-clipboard--unsafe-directory-link-rename-p)
                 (file-symlink-p to) (file-directory-p to))
        (signal 'file-error (list "Cannot safely back up directory link" to)))
      (let* ((link (and (memq dired-clipboard-existing-file-policy '(ask error))
                        (if overwrite (not move-p) (not (file-exists-p to)))
                        (file-symlink-p to)))
             (dired-recursive-copies
              (if (and (not move-p) (or overwrite link)
                       (eq t (file-attribute-type (file-attributes from))))
                  (dired-clipboard--confirm-recursion from)
                dired-recursive-copies)))
        (if link
            (dired-clipboard--replace-link creator from to link overwrite)
          (funcall creator from to overwrite))))))

;;;###autoload
(defun dired-clipboard-paste (&optional repeat)
  "Paste files/directories represented by the clipboard into Dired.
If some sources are missing, report how many were skipped after pasting.
By default, skip cut paths already moved in this Emacs session.
With prefix REPEAT, include those paths in this paste.
Use this only after intentionally cutting those paths again."
  (interactive "P" dired-mode)
  (dired-clipboard--ensure-not-wdired)
  (let* ((content (dired-clipboard--content-from-clipboard))
         (paths (plist-get content :files))
         (move-p (eq (plist-get content :operation) 'cut))
         (files (if (and move-p (not repeat))
                    (seq-remove
                     (lambda (path)
                       (gethash (dired-clipboard--move-key path)
                                dired-clipboard--moved-paths))
                     paths)
                  paths))
         (marker (if (eq dired-clipboard-keep-marker 'inherit)
                     (if move-p dired-keep-marker-rename dired-keep-marker-copy)
                   dired-clipboard-keep-marker))
         (create-function (dired-clipboard--file-creator move-p))
         (description (if move-p "Move" "Paste"))
         (target (file-name-as-directory (dired-current-directory)))
         (destination (lambda (from)
                        (dired-clipboard--paste-destination from target move-p)))
         (dired-recursive-copies
          (if (eq dired-clipboard-recursive-copies 'inherit)
              dired-recursive-copies
            dired-clipboard-recursive-copies)))
    (unless (equal files paths)
      (if files
          (message "Skipping previously moved paths.  Use C-u C-y after a new cut")
        (user-error "Already moved.  Use C-u C-y if you cut these paths again")))
    (unless files
      (user-error "Clipboard does not contain pasteable files or directories"))
    (dired-clipboard--validate-paste files target move-p)
    (save-excursion
      (let* ((marks (when (eq marker t)
                      (mapcar #'dired-clipboard--source-mark files)))
             (first-mark (if marks (car marks) marker)))
        (if (seq-every-p (lambda (mark) (eq mark first-mark)) (cdr marks))
            (dired-create-files create-function description files destination
                                first-mark)
          (let ((paste (dired-clipboard--single-file-paster
                        create-function description destination)))
            (dolist (file files)
              (funcall paste file (pop marks)))))))
    (when-let* ((missing (plist-get content :missing-count)))
      (message (ngettext "Skipped %d missing source"
                         "Skipped %d missing sources" missing)
               missing))))

(defconst dired-clipboard--move-history-buffer-name "*Dired Clipboard Move History*")

(defun dired-clipboard--refresh-move-history (&rest _)
  "Replace the current buffer's contents with the session's move history."
  (let ((inhibit-read-only t)
        (print-escape-newlines t)
        (paths (hash-table-keys dired-clipboard--moved-paths)))
    (erase-buffer)
    (if paths
        (dolist (path (sort paths #'string<))
          (prin1 (substring-no-properties path) (current-buffer))
          (insert "\n"))
      (insert "Move history is empty.\n"))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

;;;###autoload
(defun dired-clipboard-list-move-history ()
  "List source paths skipped on repeated cut pastes in this Emacs session.
Press g in the history buffer to refresh the list."
  (interactive)
  (let ((buffer (get-buffer-create dired-clipboard--move-history-buffer-name)))
    (with-current-buffer buffer
      (special-mode)
      (setq-local revert-buffer-function #'dired-clipboard--refresh-move-history)
      (dired-clipboard--refresh-move-history))
    (pop-to-buffer buffer)))

;;;###autoload
(defun dired-clipboard-clear-move-history ()
  "Forget all moved source paths in this Emacs session after confirmation.
Pasting an old cut can then move files recreated at those paths."
  (interactive)
  (let ((count (hash-table-count dired-clipboard--moved-paths)))
    (if (and (> count 0)
             (not (yes-or-no-p
                   (format "An old cut could move new files.  Clear move history (%d)? "
                           count))))
        (message "Move history unchanged.")
      (clrhash dired-clipboard--moved-paths)
      (when-let* ((buffer (get-buffer dired-clipboard--move-history-buffer-name)))
        (with-current-buffer buffer
          (when (eq revert-buffer-function #'dired-clipboard--refresh-move-history)
            (dired-clipboard--refresh-move-history))))
      (if (zerop count)
          (message "Move history is empty.")
        (message "Cleared move history (%d)." count)))))

(defun dired-clipboard--key-binding (command)
  "Return COMMAND when the key should operate on files."
  (unless (or (derived-mode-p 'wdired-mode)
              (and (not (eq command #'dired-clipboard-paste))
                   (use-region-p)))
    command))

(defvar-keymap dired-clipboard-mode-map
  :doc "Keymap for `dired-clipboard-mode'."
  "M-w" '(menu-item "" dired-clipboard-copy :filter dired-clipboard--key-binding)
  "C-w" '(menu-item "" dired-clipboard-cut :filter dired-clipboard--key-binding)
  "C-y" '(menu-item "" dired-clipboard-paste :filter dired-clipboard--key-binding))

;;;###autoload
(define-minor-mode dired-clipboard-mode
  "Use M-w/C-w/C-y to copy, cut and paste files in Dired."
  :lighter nil
  :keymap dired-clipboard-mode-map)

(provide 'dired-clipboard)

;;; dired-clipboard.el ends here
