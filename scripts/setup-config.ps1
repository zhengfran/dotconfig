# setup-config.ps1 — Symlink dotconfig files on Windows
# Run as Administrator (needed for New-Item -ItemType SymbolicLink on some systems)

Set-StrictMode -Version Latest
$ErrorActionPreference = "Stop"

Write-Host "[INFO] Starting setup-config.ps1..." -ForegroundColor Cyan

$dotconfig = "$HOME\dotconfig"

# Clone if not present
if (-not (Test-Path $dotconfig)) {
    Write-Host "[INFO] Cloning dotconfig repository..."
    git clone --recurse-submodules "git@github.com:zhengfran/dotconfig.git" $dotconfig
} else {
    Write-Host "[INFO] dotconfig directory already exists."
}

# Helper: create a symlink if the target doesn't already exist
function New-ConfigLink {
    param(
        [string]$Source,
        [string]$Target,
        [switch]$IsDirectory
    )

    if (-not (Test-Path $Source)) {
        Write-Host "[WARN] Source not found: $Source"
        return
    }
    if (Test-Path $Target) {
        Write-Host "[INFO] $Target already exists. Skipping."
        return
    }

    # Ensure parent directory exists
    $parent = Split-Path $Target -Parent
    if (-not (Test-Path $parent)) {
        New-Item -ItemType Directory -Path $parent -Force | Out-Null
    }

    if ($IsDirectory) {
        New-Item -ItemType SymbolicLink -Path $Target -Target $Source | Out-Null
    } else {
        New-Item -ItemType SymbolicLink -Path $Target -Target $Source | Out-Null
    }
    Write-Host "[INFO] Symlinked: $Source -> $Target"
}

# --- PowerShell profile ---
$pwshProfile = "$dotconfig\basic\shell\powershell\Microsoft.PowerShell_profile.ps1"
if (Test-Path $pwshProfile) {
    $profileDir = Split-Path $PROFILE -Parent
    New-ConfigLink -Source $pwshProfile -Target $PROFILE
} else {
    Write-Host "[WARN] PowerShell profile not found in dotconfig."
}

# --- git ---
# ~/.gitconfig carries no identity: work identity + credential helpers live in
# the untracked ~/.gitconfig-local, personal identity in gitconfig-personal,
# picked per-repo by [includeIf] rules on the remote URL.
New-ConfigLink -Source "$dotconfig\basic\git\gitconfig" `
               -Target "$HOME\.gitconfig"
New-ConfigLink -Source "$dotconfig\basic\git\gitconfig-personal" `
               -Target "$HOME\.gitconfig-personal"

if (-not (Test-Path "$HOME\.gitconfig-local")) {
    Write-Host "[WARN] ~/.gitconfig-local not found - git has no default identity on this machine."
    Write-Host "[WARN] Create it with a [user] block (and any credential.helper / safe.directory entries)."
}

# --- yazi ---
New-ConfigLink -Source "$dotconfig\tools\yazi" `
               -Target "$env:APPDATA\yazi\config" -IsDirectory

# --- emacs ---
# Initialize only this submodule: do not roll back unrelated local submodule work.
git -C $dotconfig submodule update --init --recursive -- basic/editor/emacs
if ($LASTEXITCODE -ne 0) {
    throw "Failed to initialize the Emacs configuration submodule."
}

# chemacs2
if (-not (Test-Path "$HOME\.emacs.d")) {
    Write-Host "[INFO] Cloning chemacs2 into ~/.emacs.d..."
    git clone --depth 1 "https://github.com/plexus/chemacs2.git" "$HOME\.emacs.d"
} else {
    Write-Host "[INFO] ~/.emacs.d already exists. Skipping chemacs2 clone."
}

New-ConfigLink -Source "$dotconfig\basic\editor\emacs" `
               -Target "$HOME\.config\emacs" -IsDirectory

$emacsProfiles = "$dotconfig\basic\editor\emacs\chemacs\.emacs-profiles.el"
if (Test-Path $emacsProfiles) {
    New-ConfigLink -Source $emacsProfiles -Target "$HOME\.emacs-profiles.el"
}

# --- nvim (LazyVim starter) ---
$nvimTarget = "$env:LOCALAPPDATA\nvim"
if (-not (Test-Path $nvimTarget)) {
    Write-Host "[INFO] Cloning LazyVim starter into $nvimTarget..."
    git clone "https://github.com/LazyVim/starter" $nvimTarget
} else {
    Write-Host "[INFO] $nvimTarget already exists. Skipping."
}

# --- AI tools ---
# agents
New-ConfigLink -Source "$dotconfig\tools\ai\agents" `
               -Target "$HOME\.agents" -IsDirectory

# Claude Code settings
$claudeSettings = "$dotconfig\tools\ai\claude\settings.json"
if (Test-Path $claudeSettings) {
    $claudeDir = "$HOME\.claude"
    if (-not (Test-Path $claudeDir)) {
        New-Item -ItemType Directory -Path $claudeDir -Force | Out-Null
    }
    New-ConfigLink -Source $claudeSettings -Target "$claudeDir\settings.json"
}

# Claude Code skills
$claudeSkills = "$dotconfig\tools\ai\agents\skills"
if (Test-Path $claudeSkills) {
    $claudeDir = "$HOME\.claude"
    if (-not (Test-Path $claudeDir)) {
        New-Item -ItemType Directory -Path $claudeDir -Force | Out-Null
    }
    New-ConfigLink -Source $claudeSkills -Target "$claudeDir\skills" -IsDirectory
}

# --- common shell config ---
New-ConfigLink -Source "$dotconfig\basic\shell\common" `
               -Target "$HOME\.config\common" -IsDirectory

# --- AHK smart-launcher auto-start at login ---
# Symlink the script into the user's Startup folder so Windows runs it
# automatically each login. Requires AutoHotkey v2 to be installed
# (winget install AutoHotkey.AutoHotkey) and registered as the .ahk handler.
$ahkScript = "$dotconfig\tools\automation\ahk\smart-launcher.ahk"
if (Test-Path $ahkScript) {
    $startupFolder = "$env:APPDATA\Microsoft\Windows\Start Menu\Programs\Startup"
    New-ConfigLink -Source $ahkScript `
                   -Target "$startupFolder\smart-launcher.ahk"
} else {
    Write-Host "[WARN] AHK script not found at $ahkScript"
}

Write-Host "[INFO] setup-config.ps1 completed." -ForegroundColor Cyan
