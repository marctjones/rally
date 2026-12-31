#!/bin/bash
# Builds the trial app: build.sh KIT RACKET-COLLECTS SKIA-LIBRARY OUT.apk
#   KIT: libracketcs.a, its headers and boot/, for x86_64 Android; RACKET-COLLECTS: the collects/ of the same Racket, compiled;
#   SKIA-LIBRARY: librally_skia.so for x86_64 Android. Rally is compiled already, by a Racket of the same version for Linux on x86-64,
#   whose machine type is Android's too. Needs ANDROID_HOME with the NDK, platform 35 and build-tools, and a JDK.
set -euo pipefail
kit=$(realpath "$1") collects=$(realpath "$2") skia=$(realpath "$3") apk=$(realpath -m "$4")
here=$(dirname "$(realpath "$0")"); phone=$(dirname "$here"); rally=$(realpath "$phone/../..")
ndk=$(ls -d "$ANDROID_HOME"/ndk/* | sort -V | tail -1)/toolchains/llvm/prebuilt/linux-x86_64/bin
tools=$(ls -d "$ANDROID_HOME"/build-tools/* | sort -V | tail -1)
platform=$ANDROID_HOME/platforms/android-35/android.jar
work=$(mktemp -d); trap 'rm -rf "$work"' EXIT
libs=$work/apk/lib/x86_64; mkdir -p "$libs" "$work/apk/assets" "$work/classes" "$work/program/collects"
cc=("$ndk/x86_64-linux-android30-clang" -std=gnu11 -O2 -Wall -Wextra -fPIC -shared -Wl,-z,max-page-size=16384)

"${cc[@]}" "$phone/core.c" "$phone/android/host.c" -landroid -Wl,-soname,librally_phone.so -o "$libs/librally_phone.so"
"${cc[@]}" -Wno-unused-parameter -I"$kit" "$here/main.c" "$kit/libracketcs.a" -llog -lz -lm -ldl -Wl,-soname,librally_trial.so -o "$libs/librally_trial.so"
cp "$skia" "$libs/librally_skia.so"
"$ndk/llvm-strip" "$libs/librally_skia.so"

# what is unpacked at the first run
cp -r "$kit/boot" "$work/program/"
mkdir "$work/program/etc"; echo '#hash()' > "$work/program/etc/config.rktd"
cp -r "$collects/." "$work/program/collects/"
for c in rally rally-text; do cp -r "$rally/$c" "$work/program/collects/"; done
mkdir "$work/program/collects/rally-trial"
cp -r "$here/start.rkt" "$here/trial.rkt" "$here/compiled" "$work/program/collects/rally-trial/"
find "$work/program" \( -name scribblings -o -name tests -o -name '*.dep' \) -prune -exec rm -rf {} +
(cd "$work/program" && zip -qr "$work/apk/assets/program.zip" .)

javac --release 11 -Xlint:-options -cp "$platform" -d "$work/classes" $(find "$phone/android/java" "$here/java" -name '*.java')
"$tools/d8" --release --min-api 30 --lib "$platform" --output "$work/apk" $(find "$work/classes" -name '*.class')
"$tools/aapt2" link --manifest "$here/AndroidManifest.xml" -I "$platform" -o "$work/bare.apk"
(cd "$work/apk" && zip -qr "$work/bare.apk" classes.dex lib assets)
"$tools/zipalign" -f 4 "$work/bare.apk" "$work/aligned.apk"
keytool -genkeypair -keystore "$work/key" -storepass trial0 -alias trial -keyalg RSA -dname CN=trial -validity 30 2> /dev/null     # for an emulator, once
"$tools/apksigner" sign --ks "$work/key" --ks-pass pass:trial0 --out "$apk" "$work/aligned.apk"
ls -l "$apk" "$libs" "$work/apk/assets"
