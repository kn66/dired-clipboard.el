;;; dired-clipboard-macos.el --- macOS clipboard backend for Dired -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'dired-clipboard-common)

(defcustom dired-clipboard-osascript-program "osascript"
  "osascript executable used for macOS file clipboard integration."
  :type 'string
  :group 'dired-clipboard)

(defconst dired-clipboard--macos-set-file-urls-script
  "use framework \"AppKit\"
use framework \"Foundation\"
use scripting additions

on run argv
  set op to item 1 of argv
  set fileArgs to rest of argv
  set pbItems to current application's NSMutableArray's array()
  set paths to current application's NSMutableArray's array()
  set firstItem to missing value
  repeat with filePath in fileArgs
    set fileURL to current application's NSURL's fileURLWithPath:(contents of filePath)
    set pbItem to current application's NSPasteboardItem's alloc()'s init()
    (pbItem's setString:(fileURL's absoluteString()) forType:(current application's NSPasteboardTypeFileURL))
    if firstItem is missing value then set firstItem to pbItem
    (pbItems's addObject:pbItem)
    (paths's addObject:(contents of filePath))
  end repeat

  -- macOS has no native copy/cut distinction on the pasteboard, so record it
  -- in a private type (the analog of Windows' Preferred DropEffect).  Stored
  -- on the first item; read back by dired-clipboard--macos-content-from-clipboard.
  if firstItem is not missing value then
    (firstItem's setString:op forType:\"org.gnu.emacs.dired-clipboard.operation\")
  end if

  set pasteboard to current application's NSPasteboard's generalPasteboard()
  pasteboard's clearContents()
  if not (pasteboard's writeObjects:pbItems) then error \"NSPasteboard writeObjects failed\"
  pasteboard's setPropertyList:paths forType:(current application's NSFilenamesPboardType)
  -- Force pasteboardd to materialize every item before this short-lived
  -- process exits.  Without this read-back, writeObjects: registers each
  -- NSURL as a promised provider tied to the osascript process and drops a
  -- random subset of items when the process exits, so copying several files
  -- pastes only one or two of them.
  (pasteboard's pasteboardItems()'s |count|())
end run"
  "AppleScriptObjC script that sets macOS file URLs on NSPasteboard.
The first argument is the operation name (\"copy\" or \"cut\"); the remaining
arguments are the file paths.  Writes one public.file-url item per file (for
Finder and modern apps), a legacy NSFilenamesPboardType property list, and a
private operation marker, then forces synchronization so all items survive
after osascript exits.")

(defconst dired-clipboard--macos-get-content-script
  "use framework \"AppKit\"
use framework \"Foundation\"
use scripting additions

set pasteboard to current application's NSPasteboard's generalPasteboard()
set op to pasteboard's stringForType:\"org.gnu.emacs.dired-clipboard.operation\"
if op is missing value then set op to \"\"
set header to \"operation:\" & op
set urlClass to current application's NSURL's class
set urlClasses to current application's NSArray's arrayWithObject:urlClass
set fileOnly to current application's NSNumber's numberWithBool:true
set options to current application's NSDictionary's dictionaryWithObject:fileOnly forKey:(current application's NSPasteboardURLReadingFileURLsOnlyKey)
set urls to pasteboard's readObjectsForClasses:urlClasses options:options
if urls is missing value then return header
if (urls's |count|()) is 0 then return header
set uriText to ((urls's valueForKey:\"absoluteString\")'s componentsJoinedByString:linefeed) as text
return header & linefeed & uriText"
  "AppleScriptObjC script that prints the macOS clipboard operation and files.
The first output line is \"operation:\" followed by the recorded operation,
if any.  Each remaining line is a percent-encoded file URI.")

(defun dired-clipboard--call-osascript (script &rest args)
  "Run AppleScript SCRIPT with ARGS, returning stdout on success."
  (apply #'dired-clipboard--call-process
         dired-clipboard-osascript-program nil
         "-e" script args))

(defun dired-clipboard--macos-backend-available-p (operation _payload)
  "Return non-nil if the macOS backend can handle OPERATION."
  (and (memq operation '(copy paste paste-content))
       dired-clipboard-use-native-file-clipboard
       (eq system-type 'darwin)
       (dired-clipboard--find-executable dired-clipboard-osascript-program)))

(defun dired-clipboard--set-macos-file-clipboard (files &optional operation)
  "Set the macOS Finder file clipboard to FILES.
OPERATION is either `copy' or `cut' and is recorded in a private
pasteboard marker so that `dired-clipboard-paste' can move instead of
copy.  macOS has no native cut concept, so external apps such as Finder
ignore the marker and always paste a copy."
  (when (and dired-clipboard-use-native-file-clipboard
             (eq system-type 'darwin)
             files
             (executable-find dired-clipboard-osascript-program))
    (apply #'dired-clipboard--call-osascript
           dired-clipboard--macos-set-file-urls-script
           (symbol-name (or operation 'copy))
           files)))

(defun dired-clipboard--copy-macos-file-clipboard (payload)
  "Copy PAYLOAD to the macOS Finder file clipboard."
  (when-let* ((files (plist-get payload :local-files)))
    (dired-clipboard--set-macos-file-clipboard
     files (plist-get payload :operation))))

(defun dired-clipboard--macos-content-from-clipboard ()
  "Return clipboard content from the macOS Finder file clipboard.
The returned plist carries the recorded `copy'/`cut' operation; files
placed by an external app without the marker default to `copy'."
  (when (and dired-clipboard-use-native-file-clipboard
             (eq system-type 'darwin)
             (executable-find dired-clipboard-osascript-program))
    (when-let* ((output (dired-clipboard--call-osascript
                        dired-clipboard--macos-get-content-script)))
      (let* ((lines (dired-clipboard--lines output))
             (header (car lines))
             (files (dired-clipboard--parse-uri-list
                     (string-join (cdr lines) "\n")))
             (operation
              (if (and (stringp header)
                       (string= header "operation:cut"))
                  'cut
                'copy)))
        (when files
          (dired-clipboard--clipboard-content files operation))))))

(provide 'dired-clipboard-macos)

;;; dired-clipboard-macos.el ends here
