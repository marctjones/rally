#!/bin/sh
# TRIAL: SkiaSharp's and HarfBuzzSharp's own Mac libraries, out of their NuGet packages (zip files). No .NET is needed.
set -e
cd "$(dirname "$0")"; mkdir -p libs
get() { curl -sSf -o "libs/$1.zip" "https://api.nuget.org/v3-flatcontainer/$1/$2/$1.$2.nupkg"; unzip -q -o -j "libs/$1.zip" "runtimes/osx/native/*" LICENSE.txt THIRD-PARTY-NOTICES.txt -d "libs"; rm "libs/$1.zip"; }
get skiasharp.nativeassets.macos 4.159.0
get harfbuzzsharp.nativeassets.macos 15.0.0.100
