;;; dired-clipboard-test-helper.el --- Shared ERT fixtures -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'wdired)
(require 'cl-lib)
(require 'dired-clipboard)

;; Emacs 30.1 without a window system does not declare this variable special.
(defvar selection-converter-alist nil)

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

(provide 'dired-clipboard-test-helper)

;;; dired-clipboard-test-helper.el ends here
