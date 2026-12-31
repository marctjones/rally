#!/bin/bash
# Runs the trial app in the emulator that adb sees, does what a person would, and says what came of it: run.sh APP.apk PICTURES
# A step whose words don't come in the log fails, and the rest goes on.
set -uo pipefail
apk=$1 out=$2; mkdir -p "$out"; failed=
log() { adb logcat -d -s RallyTrial:V AndroidRuntime:E DEBUG:F libc:F; }
said() {      # said SECONDS WORDS: waits until the program has said so
  for _ in $(seq $(($1 * 5))); do log | grep -qE -- "$2" && { echo "ok: $2"; return; }; sleep 0.2; done
  echo "FAILED: nothing says: $2"; failed=1
}
shot() { sleep "${2:-1}"; adb exec-out screencap -p > "$out/$1.png"; }
at() { log | sed -nE "s/.*trial: at $1 ([0-9]+) ([0-9]+).*/\1 \2/p" | tail -1 | awk -v d="$density" '{ printf "%d %d", $1 * d / 160, $2 * d / 160 }'; }

adb install -r "$apk" > /dev/null || exit 1
density=$(adb shell wm density | grep -oE '[0-9]+' | tail -1)
echo "$(adb shell getprop ro.build.version.release), $(adb shell wm size), density $density"
adb logcat -c
adb shell am start -W -n rally.phone.trial/.TrialActivity
said 90 'trial: at list'
shot 1-started
adb shell input tap $(at press); said 10 'trial: pressed 1'
adb shell input tap $(at field); shot 2-keyboard 3
adb shell input text Rally; said 10 'trial: typed "Rally"'
adb shell input keyevent KEYCODE_DEL; said 10 'trial: typed "Rall"'
shot 3-typed
adb shell input keyevent KEYCODE_BACK; sleep 1          # the keyboard takes this one
read -r x y <<< "$(at list)"
adb shell input swipe "$x" "$y" "$x" $((y - 2 * density)) 200
said 10 'trial: first row at -[0-9]{3}'
shot 4-scrolled 2
adb shell input tap $(at second); said 10 'trial: second window'
shot 5-second
adb shell input keyevent KEYCODE_BACK; shot 6-back
adb shell input tap $(at press); said 10 'trial: pressed 2'
adb shell input keyevent KEYCODE_HOME; sleep 2; adb shell am start -W -n rally.phone.trial/.TrialActivity > /dev/null
shot 7-again 2
adb shell input tap $(at press); said 10 'trial: pressed 3'
adb shell settings put system accelerometer_rotation 0; adb shell settings put system user_rotation 1; shot 8-turned 3
adb shell settings put system user_rotation 0; sleep 2
adb shell cmd uimode night yes; shot 9-dark 2
adb shell am force-stop rally.phone.trial; adb shell am start -W -n rally.phone.trial/.TrialActivity     # a start with everything unpacked
sleep 6
echo "== memory"; adb shell dumpsys meminfo rally.phone.trial | grep -E 'TOTAL|Native Heap|Unknown' | head -5
echo "== the log"; adb logcat -d -v time -s RallyTrial:V AndroidRuntime:E DEBUG:F libc:F | cut -c1-240
[ -z "$failed" ]
