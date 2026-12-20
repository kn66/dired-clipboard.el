;;; dired-clipboard-tests.el --- Load all dired-clipboard tests -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run the full suite from the repository root:
;;   emacs -Q --batch -L . -l dired-clipboard-tests.el -f ert-run-tests-batch-and-exit
;; Run one suite by adding test/ to the load path, for example:
;;   emacs -Q --batch -L . -L test -l dired-clipboard-test-paste -f ert-run-tests-batch-and-exit

;;; Code:

(let* ((root (file-name-directory (or load-file-name buffer-file-name)))
       (load-path (cons (expand-file-name "test" root) load-path)))
  (require 'dired-clipboard-test-backends)
  (require 'dired-clipboard-test-clipboard)
  (require 'dired-clipboard-test-formats)
  (require 'dired-clipboard-test-commands)
  (require 'dired-clipboard-test-paste)
  (require 'dired-clipboard-test-marks)
  (require 'dired-clipboard-test-symlinks)
  (require 'dired-clipboard-test-history))

(provide 'dired-clipboard-tests)

;;; dired-clipboard-tests.el ends here
