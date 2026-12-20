;;; dired-clipboard-test-commands.el --- Dired selection, key bindings and WDired -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Code:

(require 'dired-clipboard-test-helper)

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

(provide 'dired-clipboard-test-commands)

;;; dired-clipboard-test-commands.el ends here
