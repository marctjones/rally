# NVDA reads Rally's window (rally #13), on a machine whose desktop nobody uses:   rally-tests/screen-readers/nvda.ps1 OUT [more]
# A portable copy of NV Access's own release, checked by its hash, that makes no sound and changes nothing of the system.
param([string]$out, [string]$more)
$ErrorActionPreference = 'Stop'
if ($env:GITHUB_ACTIONS -ne 'true') { throw 'This takes the keyboard and the desktop, so it runs on GitHub''s machines only.' }
$here = $PSScriptRoot
$work = Join-Path $env:RUNNER_TEMP 'nvda'
New-Item -ItemType Directory -Force $work | Out-Null
$setup = Join-Path $work 'nvda.exe'
Invoke-WebRequest 'https://github.com/nvaccess/nvda/releases/download/release-2026.3.3/nvda_2026.3.3.exe' -OutFile $setup
if ((Get-FileHash $setup).Hash -ne '30825468FF67AFA161C7BE0BA28560FAA5A93A16A99F7E374A0F966612AEEB8E') { throw 'NVDA is not the file that was expected' }
$portable = Join-Path $work 'portable'
$making = Start-Process $setup -ArgumentList '--create-portable-silent', "--portable-path=$portable" -PassThru
foreach ($i in 1..90) { if ($making.HasExited) { break }; Start-Sleep 1 }
"portable copy: exited $($making.HasExited) $($making.ExitCode)"
Get-ChildItem $portable | Select-Object -First 12 -ExpandProperty Name
New-Item -ItemType Directory -Force "$portable\userConfig" | Out-Null
@'
[general]
	showWelcomeDialogAtStartup = False
	askToExit = False
	playStartAndExitSounds = False
[update]
	autoCheck = False
	startupNotification = False
	askedAllowUsageStats = True
[speech]
	synth = silence
[braille]
	display = noBraille
'@ | Set-Content -Encoding utf8NoBOM "$portable\userConfig\nvda.ini"
$log = Join-Path $work 'heard.log'
Start-Process "$portable\nvda.exe" -ArgumentList '-l', '12', '-f', $log
foreach ($i in 1..60) { if ((Test-Path $log) -and (Select-String -Quiet 'NVDA initialized' $log)) { break }; Start-Sleep 1 }
$racket = Start-Process racket -ArgumentList "`"$here\window.rkt`" $more" -PassThru -NoNewWindow
Start-Sleep 12
# a program that is started in the background may not take the front by itself: a key first lets this one give it
Add-Type @'
using System; using System.Runtime.InteropServices;
public static class Front {
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern IntPtr FindWindow(string c, string t);
  [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr w);
  [DllImport("user32.dll")] public static extern IntPtr GetForegroundWindow();
  [DllImport("user32.dll")] public static extern void keybd_event(byte k, byte s, uint f, IntPtr e);
}
'@
$window = [Front]::FindWindow([NullString]::Value, 'Rally screen reader check')
if ([Front]::GetForegroundWindow() -ne $window) {
  [Front]::keybd_event(0x87, 0, 0, 0); [Front]::keybd_event(0x87, 0, 2, 0)   # F24
  "to the front: $([Front]::SetForegroundWindow($window))"
}
"window $window, in front $([Front]::GetForegroundWindow())"
python "$here\read.py" nvda $log "$here\steps$(if ($more) { '-more' }).txt" $out
Copy-Item $log "$out.log"
Add-Type -AssemblyName System.Windows.Forms, System.Drawing
$all = [System.Windows.Forms.SystemInformation]::VirtualScreen
$picture = New-Object System.Drawing.Bitmap $all.Width, $all.Height
[System.Drawing.Graphics]::FromImage($picture).CopyFromScreen($all.Location, [System.Drawing.Point]::Empty, $all.Size)
$picture.Save((Join-Path (Get-Location) "$out.png"))
Stop-Process $racket -ErrorAction SilentlyContinue
Start-Process "$portable\nvda.exe" -ArgumentList '-q'
