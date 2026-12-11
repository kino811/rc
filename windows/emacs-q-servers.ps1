# emacs-q-servers.ps1 - list the servers of running emacs-q instances.
#
# Each emacs-q started by hand serves q-FOLDER (q-FOLDER-2 ... when taken), see
# .emacs.d/lisp/emacs-q-server.el.  This asks every q-* server for its process id and start
# folder, so a person or an AI agent can pick the one to reach with
#   emacsclient --server-file=NAME -n FILE      or      --eval "(...)"
# A server file whose Emacs is gone is reported as stale (the next emacs-q reuses the name).
#
# Usage: emacs-q-servers   (windows/bin/emacs-q-servers.cmd or the sh script of that name)

$home_ = if ($env:HOME) { $env:HOME } else { $env:USERPROFILE }
$dir = Join-Path $home_ ".emacs.d\server"
$files = @(Get-ChildItem -Path $dir -Filter "q-*" -File -ErrorAction SilentlyContinue | Sort-Object Name)
if ($files.Count -eq 0) {
    Write-Output "No emacs-q server is running."
    exit 0
}

Write-Output ("{0,-26} {1,-7} {2}" -f "SERVER", "PID", "FOLDER")
foreach ($f in $files) {
    $name = $f.Name
    $first = Get-Content -Path $f.FullName -TotalCount 1 -ErrorAction SilentlyContinue
    $filePid = ("$first" -split '\s+')[-1]
    if (-not ($filePid -match '^\d+$') -or -not (Get-Process -Id ([int]$filePid) -ErrorAction SilentlyContinue)) {
        Write-Output ("{0,-26} {1,-7} (stale server file: that Emacs is gone)" -f $name, $filePid)
        continue
    }
    $out = & emacsclient "--server-file=$name" "--timeout=3" --eval "(my/emacs-q-server-describe)" 2>$null
    $text = "$out".Trim()
    if ($text -match '^"(.*)"$') {
        $text = $Matches[1] -replace '\\"', '"' -replace '\\\\', '\'
        $parts = $text -split ' ', 3
        Write-Output ("{0,-26} {1,-7} {2}" -f $parts[0], $parts[1], $parts[2])
    } else {
        Write-Output ("{0,-26} {1,-7} (not responding)" -f $name, $filePid)
    }
}
