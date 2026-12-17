;;; dired-clipboard-wayland.el --- Wayland clipboard backend for Dired -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'dired-clipboard-common)

(defcustom dired-clipboard-use-wl-copy t
  "Whether to use wl-copy for file clipboard data under PGTK/Wayland.
The PGTK clipboard backend advertises plain text targets for
`gui-set-selection', but GNOME Files needs file clipboard MIME
types such as `x-special/gnome-copied-files'.  When this option is
non-nil and wl-copy is available, `dired-clipboard-copy' starts a
wl-copy process that owns the clipboard with file-copy MIME data.
The MIME type is controlled by `dired-clipboard-wayland-target'.
The plain path list is still kept in the Emacs kill ring for
Dired-to-Dired paste."
  :type 'boolean
  :group 'dired-clipboard)

(defcustom dired-clipboard-wayland-target 'auto
  "File clipboard MIME target used by wl-copy under PGTK/Wayland.
The value `auto' uses the GNOME/Nautilus format on GNOME-like
desktops, the MATE/Caja format on MATE, and `text/uri-list' on
KDE/LXQt and unknown desktops."
  :type '(choice (const :tag "Auto-detect desktop" auto)
                 (const :tag "GNOME/Nautilus format" gnome)
                 (const :tag "MATE/Caja format" mate)
                 (const :tag "text/uri-list" uri-list))
  :group 'dired-clipboard)

(defvar dired-clipboard--wl-copy-process nil
  "Current wl-copy process used to own the Wayland clipboard.")

(defun dired-clipboard--wl-copy-available-p ()
  "Return non-nil if wl-copy should be used for the current display."
  (and dired-clipboard-use-wl-copy
       (featurep 'pgtk)
       (getenv "WAYLAND_DISPLAY")
       (dired-clipboard--find-executable "wl-copy")))

(defun dired-clipboard--wayland-backend-available-p (operation _payload)
  "Return non-nil if the Wayland backend can handle OPERATION."
  (and (eq operation 'copy)
       (dired-clipboard--wl-copy-available-p)))

(defun dired-clipboard--desktop-match-p (&rest names)
  "Return non-nil if current desktop name matches any of NAMES."
  (let ((desktop (or (getenv "XDG_CURRENT_DESKTOP")
                     (getenv "DESKTOP_SESSION")
                     "")))
    (catch 'match
      (dolist (name names nil)
        (when (string-match-p (regexp-quote name) desktop)
          (throw 'match t))))))

(defun dired-clipboard--wayland-target ()
  "Return the wl-copy MIME target kind for the current desktop."
  (pcase dired-clipboard-wayland-target
    ('gnome 'gnome)
    ('mate 'mate)
    ('uri-list 'uri-list)
    (_ (cond
        ((dired-clipboard--desktop-match-p "MATE")
         'mate)
        ((dired-clipboard--desktop-match-p "GNOME" "Cinnamon" "XFCE"
                                           "Budgie" "Unity" "Pantheon")
         'gnome)
        ((dired-clipboard--desktop-match-p "KDE" "Plasma" "LXQt")
         'uri-list)
        (t 'uri-list)))))

(defun dired-clipboard--wayland-mime-and-data (copied-files-list uri-list)
  "Return a cons of MIME type and data.
COPIED-FILES-LIST is the copy/cut plus file URI payload used by
GNOME/Nautilus-style targets, including Caja's MATE target."
  (pcase (dired-clipboard--wayland-target)
    ('gnome (cons "x-special/gnome-copied-files" copied-files-list))
    ('mate (cons "x-special/mate-copied-files" copied-files-list))
    (_ (cons "text/uri-list" uri-list))))

(defun dired-clipboard--stop-wl-copy ()
  "Stop the wl-copy process owned by `dired-clipboard'."
  (when (process-live-p dired-clipboard--wl-copy-process)
    (set-process-sentinel dired-clipboard--wl-copy-process nil)
    (delete-process dired-clipboard--wl-copy-process))
  (setq dired-clipboard--wl-copy-process nil))

(defun dired-clipboard--wl-copy-sentinel (process event)
  "Report abnormal termination of the wl-copy PROCESS described by EVENT."
  (when (or (eq (process-status process) 'signal)
            (and (eq (process-status process) 'exit)
                 (not (zerop (process-exit-status process)))))
    (dired-clipboard--debug "wl-copy %s" (string-trim event))))

(defun dired-clipboard--set-wayland-file-clipboard
    (copied-files-list uri-list)
  "Set Wayland file clipboard data using wl-copy."
  (when (dired-clipboard--wl-copy-available-p)
    (dired-clipboard--stop-wl-copy)
    (pcase-let* ((`(,mime-type . ,data)
                  (dired-clipboard--wayland-mime-and-data
                   copied-files-list uri-list))
                 (process
                  (make-process
                   :name "dired-clipboard-wl-copy"
                   :command (list "wl-copy" "--foreground" "--type" mime-type)
                   :sentinel #'dired-clipboard--wl-copy-sentinel
                   :connection-type 'pipe
                   :noquery t)))
      (setq dired-clipboard--wl-copy-process process)
      (process-send-string process data)
      (process-send-eof process)
      process)))

(defun dired-clipboard--copy-wayland-file-clipboard (payload)
  "Copy PAYLOAD to the Wayland file clipboard."
  (when-let* ((copied-files-list
               (plist-get payload :copied-files-list))
              (uri-list (plist-get payload :uri-list)))
    (when-let* ((process (dired-clipboard--set-wayland-file-clipboard
                          copied-files-list uri-list)))
      (when (and (eq (plist-get payload :operation) 'cut)
                 (eq (dired-clipboard--wayland-target) 'uri-list))
        (process-put process 'dired-clipboard-cut-files
                     (plist-get payload :local-files)))
      process)))

(defun dired-clipboard--uri-list-content (uri-list)
  "Recover a cut only for the URI-LIST still owned by our wl-copy."
  (let ((files (dired-clipboard--parse-uri-list uri-list))
        (owner dired-clipboard--wl-copy-process))
    (dired-clipboard--clipboard-content
     files (when (and files (process-live-p owner)
                      (equal files (process-get owner 'dired-clipboard-cut-files)))
             'cut))))

(add-hook 'kill-emacs-hook #'dired-clipboard--stop-wl-copy)

(provide 'dired-clipboard-wayland)

;;; dired-clipboard-wayland.el ends here
