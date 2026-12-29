#!/bin/bash
# VoiceOver reads Rally's window (rally #13):   rally-tests/screen-readers/voiceover.sh OUT
# Only for a machine that is thrown away, such as GitHub's: it lets scripts control VoiceOver and the keyboard in macOS's privacy
# database, and it refuses to run anywhere else. The settings are those that Guidepup's setup (MIT, github.com/guidepup/setup) found.
set -u
[ "${GITHUB_ACTIONS:-}" = true ] || { echo "This changes macOS's privacy settings, so it runs on GitHub's machines only."; exit 1; }
here=$(cd "$(dirname "$0")" && pwd)
out=$1
work=$(mktemp -d); trap 'kill $(jobs -p) 2>/dev/null' EXIT
sw_vers; csrutil status

now=$(date +%s)
allow() {       # service, who, and whom it may control, or nothing
  local to=${3:-UNUSED} type=NULL; [ -z "${3:-}" ] || type=0
  echo "INSERT OR REPLACE INTO access (service,client,client_type,auth_value,auth_reason,auth_version,indirect_object_identifier_type,indirect_object_identifier,flags,last_modified,boot_uuid,last_reminded) VALUES ('$1','$2',1,2,3,1,$type,'$to',0,$now,'UNUSED',$now);"
}
{ for who in /bin/bash /usr/bin/osascript /usr/local/opt/runner/runprovisioner.sh /usr/local/opt/runner/provisioner/provisioner /opt/hca/hosted-compute-agent /opt/hca/start_hca.sh; do
    allow kTCCServicePostEvent $who; allow kTCCServiceAccessibility $who; allow kTCCServiceScreenCapture $who
    allow kTCCServiceAppleEvents $who com.apple.systemevents; allow kTCCServiceAppleEvents $who com.apple.VoiceOver
  done; } >"$work/allow.sql"
for db in "$HOME/Library/Application Support/com.apple.TCC/TCC.db" "/Library/Application Support/com.apple.TCC/TCC.db"; do
  sudo sqlite3 -bail "$db" ".read $work/allow.sql" && echo "allowed in $db"
done
sleep 2
defaults write com.apple.VoiceOver4/default SCREnableAppleScript -bool true
defaults write com.apple.VoiceOverTraining doNotShowSplashScreen -bool true
sudo sh -c 'printf a >/private/var/db/Accessibility/.VoiceOverAppleScriptEnabled' && echo "scripts may control VoiceOver"

/System/Library/CoreServices/VoiceOver.app/Contents/MacOS/VoiceOverStarter &
for _ in $(seq 30); do
  osascript -e 'tell application "VoiceOver" to return content of last phrase' 2>"$work/err.txt" && break
  sleep 2
done
cat "$work/err.txt"
# each phrase that is new, a line each: VoiceOver tells only the last one
osascript -e 'set old to ""
repeat
  try
    tell application "VoiceOver" to set p to content of last phrase
    if p is not old then
      log p
      set old to p
    end if
  end try
  delay 0.03
end repeat' 2>"$work/heard.txt" &
sleep 3
racket "$here/window.rkt" &
sleep 12
osascript -e 'tell application "System Events" to set frontmost of (first process whose name contains "racket") to true'
python3 "$here/read.py" voiceover "$work/heard.txt" "$here/steps.txt" "$out"
# the same keys in an application of Apple's, to know what VoiceOver says of a text there
printf 'Dear Ada,\nhere are the prices.\nYours, Grace\n' >"$work/letter.txt"
open -a TextEdit "$work/letter.txt"; sleep 6
printf 'A letter on\tRight\nSecond line\tDown\nA letter back\tLeft\nTyped\tx\nThird line\tDown\nTo the top\tctrl+Home\nA letter chosen\tshift+Right\n' >"$work/steps.txt"
echo "== TextEdit"
python3 "$here/read.py" voiceover "$work/heard.txt" "$work/steps.txt" "$out.textedit"
screencapture -x "$out.png" || true
cp "$work/heard.txt" "$out.heard"
pkill -f VoiceOver.app/Contents/MacOS/VoiceOver
true
