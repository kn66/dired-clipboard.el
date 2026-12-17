;;; dired-clipboard-windows.el --- Windows clipboard backend for Dired -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)
(require 'dired-clipboard-common)

(defcustom dired-clipboard-powershell-program nil
  "PowerShell executable used for Windows file clipboard integration.
When nil, use the first available executable among powershell.exe,
powershell, pwsh.exe and pwsh."
  :type '(choice (const :tag "Auto-detect" nil)
                 (string :tag "Program"))
  :group 'dired-clipboard)

(defconst dired-clipboard--windows-set-file-drop-script
  "$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'
Add-Type -AssemblyName System.Windows.Forms
$files = New-Object System.Collections.Specialized.StringCollection
foreach ($line in ([Console]::In.ReadToEnd() -split \"`n\")) {
  $line = $line.Trim()
  if ($line.Length -gt 0) {
    if ($line -match '^effect=([0-9]+)$') {
      $effectValue = [UInt32]$Matches[1]
    } else {
      $path = [System.Text.Encoding]::UTF8.GetString([Convert]::FromBase64String($line))
      [void] $files.Add($path)
    }
  }
}
if ($files.Count -eq 0) { exit 1 }
if ($null -eq $effectValue) { $effectValue = [UInt32]1 }
$data = New-Object System.Windows.Forms.DataObject
$data.SetFileDropList($files)
$effect = New-Object System.IO.MemoryStream(,[BitConverter]::GetBytes($effectValue))
$data.SetData('Preferred DropEffect', $effect)
[System.Windows.Forms.Clipboard]::SetDataObject($data, $true)"
  "PowerShell script that sets the Windows FileDrop clipboard.")

(defconst dired-clipboard--windows-get-file-drop-script
  "$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'
Add-Type -AssemblyName System.Windows.Forms
$data = [System.Windows.Forms.Clipboard]::GetDataObject()
if ($null -ne $data -and $data.GetDataPresent('Preferred DropEffect')) {
  $effect = $data.GetData('Preferred DropEffect')
  if ($effect -is [System.IO.MemoryStream]) {
    $bytes = $effect.ToArray()
  } elseif ($effect -is [byte[]]) {
    $bytes = $effect
  } else {
    $bytes = $null
  }
  if ($null -ne $bytes -and $bytes.Length -ge 4) {
    [Console]::Out.WriteLine('__DROPEFFECT:' + [BitConverter]::ToUInt32($bytes, 0))
  }
}
if ([System.Windows.Forms.Clipboard]::ContainsFileDropList()) {
  foreach ($path in [System.Windows.Forms.Clipboard]::GetFileDropList()) {
    [Console]::Out.WriteLine(
      [Convert]::ToBase64String([System.Text.Encoding]::UTF8.GetBytes($path)))
  }
}"
  "PowerShell script that prints the Windows FileDrop clipboard.")

(defun dired-clipboard--base64-encode-utf8 (text)
  "Return TEXT encoded as one unwrapped base64 UTF-8 string."
  (base64-encode-string (encode-coding-string text 'utf-8) t))

(defun dired-clipboard--base64-decode-utf8 (text)
  "Return base64 TEXT decoded as UTF-8."
  (decode-coding-string (base64-decode-string text) 'utf-8))

(defun dired-clipboard--base64-lines (strings)
  "Return STRINGS encoded as newline-separated base64 UTF-8."
  (concat (mapconcat #'dired-clipboard--base64-encode-utf8 strings "\n")
          "\n"))

(defun dired-clipboard--decode-base64-lines (text)
  "Return newline-separated base64 UTF-8 TEXT as strings."
  (let (strings)
    (dolist (line (dired-clipboard--lines text) (nreverse strings))
      (when (and (zerop (% (length line) 4))
                 (string-match-p "\\`[[:alnum:]+/=]+\\'" line))
        (when-let* ((string (ignore-errors
                             (dired-clipboard--base64-decode-utf8 line))))
          (push string strings))))))

(defun dired-clipboard--powershell-program ()
  "Return the PowerShell executable used for Windows clipboard integration."
  (or dired-clipboard-powershell-program
      (executable-find "powershell.exe")
      (executable-find "powershell")
      (executable-find "pwsh.exe")
      (executable-find "pwsh")
      (dired-clipboard--debug "PowerShell not found")))

(defun dired-clipboard--powershell-encoded-command (script)
  "Return SCRIPT encoded for PowerShell -EncodedCommand."
  (base64-encode-string (encode-coding-string script 'utf-16le) t))

(defun dired-clipboard--call-powershell (script &optional input)
  "Run PowerShell SCRIPT with optional INPUT, returning stdout on success."
  (when-let* ((program (dired-clipboard--powershell-program)))
    (dired-clipboard--call-process
     program input
     "-NoLogo" "-NoProfile" "-NonInteractive" "-STA"
     "-OutputFormat" "Text" "-EncodedCommand"
     (dired-clipboard--powershell-encoded-command script))))

(defun dired-clipboard--windows-backend-available-p (operation _payload)
  "Return non-nil if the Windows backend can handle OPERATION."
  (and (memq operation '(copy paste paste-content))
       dired-clipboard-use-native-file-clipboard
       (eq system-type 'windows-nt)
       (dired-clipboard--powershell-program)))

(defun dired-clipboard--windows-drop-effect (operation)
  "Return the Windows DROPEFFECT value for OPERATION."
  (if (eq operation 'cut) 2 1))

(defun dired-clipboard--windows-operation-from-drop-effect (effect)
  "Return the clipboard operation represented by Windows DROPEFFECT."
  (if (and effect
           (not (zerop (logand effect 2))))
      'cut
    'copy))

(defun dired-clipboard--windows-drop-effect-from-output (output)
  "Return the Windows DROPEFFECT marker from OUTPUT, or nil."
  (when (stringp output)
    (catch 'effect
      (dolist (line (dired-clipboard--lines output))
        (when (string-match "\\`__DROPEFFECT:\\([0-9]+\\)\\'" line)
          (throw 'effect (string-to-number (match-string 1 line))))))))

(defun dired-clipboard--set-windows-file-clipboard (files &optional operation)
  "Set the Windows Explorer file clipboard to FILES.
OPERATION is either `copy' or `cut'."
  (when (and dired-clipboard-use-native-file-clipboard
             (eq system-type 'windows-nt)
             files)
    (dired-clipboard--call-powershell
     dired-clipboard--windows-set-file-drop-script
     (concat "effect="
             (number-to-string
              (dired-clipboard--windows-drop-effect operation))
             "\n"
             (dired-clipboard--base64-lines files)))))

(defun dired-clipboard--copy-windows-file-clipboard (payload)
  "Copy PAYLOAD to the Windows Explorer file clipboard."
  (when-let* ((files (plist-get payload :local-files)))
    (dired-clipboard--set-windows-file-clipboard
     files
     (plist-get payload :operation))))

(defun dired-clipboard--windows-content-from-clipboard ()
  "Return clipboard content from the Windows Explorer file clipboard."
  (when (and dired-clipboard-use-native-file-clipboard
             (eq system-type 'windows-nt))
    (when-let* ((output (dired-clipboard--call-powershell
                        dired-clipboard--windows-get-file-drop-script)))
      (dired-clipboard--clipboard-content
       (dired-clipboard--decode-base64-lines output)
       (dired-clipboard--windows-operation-from-drop-effect
        (dired-clipboard--windows-drop-effect-from-output output))))))

(provide 'dired-clipboard-windows)

;;; dired-clipboard-windows.el ends here
