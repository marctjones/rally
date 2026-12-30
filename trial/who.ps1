# TRIAL. Who may connect: the same user and another one, by the folder's and the file's permissions. The other user exists only on this machine of GitHub's.
$ErrorActionPreference = 'Continue'
$trial = $PSScriptRoot; $racket = (Get-Command racket).Source
function Say($what, $v) { Write-Output "${what}: $v" }
Say 'windows' ([Environment]::OSVersion.VersionString + ' ' + (Get-ItemProperty 'HKLM:\SOFTWARE\Microsoft\Windows NT\CurrentVersion').ProductName)
Say 'whoami' (whoami)
$pub = 'C:\ls-pub'; New-Item -ItemType Directory -Force $pub | Out-Null
icacls $pub /grant 'Everyone:(OI)(CI)M' | Out-Null
# the client: .NET's own, so no code of ours
@'
param($sock, $out)
try {
  $s = [System.Net.Sockets.Socket]::new([System.Net.Sockets.AddressFamily]::Unix, [System.Net.Sockets.SocketType]::Stream, [System.Net.Sockets.ProtocolType]::Unspecified)
  $s.Connect([System.Net.Sockets.UnixDomainSocketEndPoint]::new($sock))
  $s.ReceiveTimeout = 4000
  [void]$s.Send([Text.Encoding]::ASCII.GetBytes("GET / HTTP/1.1`r`nHost: localhost`r`n`r`n"))
  $b = [byte[]]::new(500); $n = 0; do { $k = $s.Receive($b, $n, 400 - $n, 'None'); $n += $k } while ($k -gt 0)
  $r = "CONNECTED, " + [Text.Encoding]::ASCII.GetString($b, 0, $n).Split("`n")[-1]
} catch { $e = $_.Exception; while ($e.InnerException) { $e = $e.InnerException }; $r = "REFUSED: " + $e.Message }
if ($out) { Set-Content $out ((whoami) + ' ' + $r) } else { $r }
'@ | Set-Content "$pub\client.ps1"
$pass = 'Tr1-' + [guid]::NewGuid().ToString('N').Substring(0, 9)   # over 14 characters net user asks a question
net user lsother $pass /add | Out-Null
$cred = [pscredential]::new("$env:COMPUTERNAME\lsother", (ConvertTo-SecureString $pass -AsPlainText -Force))
$pwsh = (Get-Command pwsh).Source
function Other($sock) {
  $o = "$pub\out-" + [guid]::NewGuid().ToString('N') + '.txt'
  try { $p = Start-Process $pwsh -Credential $cred -WorkingDirectory $pub -ArgumentList '-NoProfile', '-File', "$pub\client.ps1", $sock, $o -PassThru -ErrorAction Stop; [void]$p.WaitForExit(20000) } catch { return "could not start as the other user: $_" }
  if (Test-Path $o) { Get-Content $o } else { "no result, exit $($p.ExitCode)" }
}
function Serve($sock) {
  $p = Start-Process $racket -ArgumentList "`"$trial\local-socket-trial.rkt`"", 'serve', $sock -PassThru -RedirectStandardOutput "$env:TEMP\srv-$([guid]::NewGuid()).txt"
  for ($i = 0; $i -lt 60 -and -not [IO.File]::Exists($sock); $i++) { Start-Sleep -Milliseconds 200 }; Start-Sleep 1; $p }
$me = whoami
function Case($name, $dir, $prepare, $after) {
  New-Item -ItemType Directory -Force $dir | Out-Null; & $prepare $dir | Out-Null
  $sock = Join-Path $dir 's'; $p = Serve $sock
  if ($after) { & $after $sock | Out-Null }
  Say "$name | same user" (& $pwsh -NoProfile -File "$pub\client.ps1" $sock)
  Say "$name | other user" (Other $sock)
  Say "$name | socket's list" ((icacls $sock) -join ' ')
  Stop-Process $p -Force }
Case 'folder open to all' 'C:\ls-open' { param($d) icacls $d /grant 'Everyone:(OI)(CI)M' } $null
Case 'folder others may read' 'C:\ls-read' { param($d) icacls $d /inheritance:r /grant:r "${me}:(OI)(CI)F" 'Users:(OI)(CI)RX' } $null
Case 'folder of the owner alone' 'C:\ls-mine' { param($d) icacls $d /inheritance:r /grant:r "${me}:(OI)(CI)F" } $null
Case 'open folder, socket file of the owner alone' 'C:\ls-file' { param($d) icacls $d /grant 'Everyone:(OI)(CI)M' } { param($s) icacls $s /inheritance:r /grant:r "${me}:F" }
Case 'untouched folder in the profile' "$env:LOCALAPPDATA\ls-trial" { } $null
$p = Serve 'C:\ls-mine\c'
Say 'curl.exe of Windows' ((& "$env:SystemRoot\System32\curl.exe" -sS -m 5 --unix-socket 'C:\ls-mine\c' http://localhost/ 2>&1) -join ' ')
Say 'curl features' ((& "$env:SystemRoot\System32\curl.exe" -V)[-1])
Say 'python' ((& python -c "import socket,sys; print(sys.version.split()[0], hasattr(socket,'AF_UNIX'))" 2>&1) -join ' ')
Say 'node to the socket' ((& node -e "const s=require('net').connect('C:\\\\ls-mine\\\\c');s.on('error',e=>console.log(process.version,'error',e.code));s.on('connect',()=>{console.log(process.version,'connected');process.exit()})" 2>&1) -join ' ')
Stop-Process $p -Force
$job = Start-Job { $s = [IO.Pipes.NamedPipeServerStream]::new('ls-trial', 'InOut', 1, 'Byte', 'Asynchronous'); $s.WaitForConnection(); $r = [IO.StreamReader]::new($s); $l = $r.ReadLine(); $b = [Text.Encoding]::ASCII.GetBytes("got $l`n"); $s.Write($b, 0, $b.Length); $s.Flush(); Start-Sleep 5; $l }
Start-Sleep 3
Say 'Racket file ports on a named pipe, a read under way while it writes' ((& racket "$trial\pipe.rkt" 2>&1) -join ' ')
net user lsother /delete | Out-Null
