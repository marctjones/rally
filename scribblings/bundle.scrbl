#lang scribble/manual

@title{An application people can install}

@tt{raco rally-bundle} makes a macOS application and a disk image of a program, from a file that says what the
application is. Racket goes inside the application, so the person who gets it needs none. It runs on macOS only; there is
no Windows or Linux installer yet.

@section{The description}

The file is data, read and never run. Paths in it are relative to its folder.

@verbatim|{((program    "tasks.rkt")           ; the program, with a main submodule or a body that opens its window
 (name       "Tasks")               ; the application's name, and its file name
 (identifier "org.example.tasks")   ; a reverse domain name that stays the same from version to version
 (version    "1.0")                 ; one to three numbers
 (icon       "tasks.icns")          ; optional
 (file-type  "Task list" "tasks"))  ; optional, once for each type: a title, then extensions without the dot}|

@section{Making it}

@verbatim|{raco rally-bundle tasks.rktd              # writes dist/Tasks.app and dist/Tasks-1.0.dmg
raco rally-bundle -o out tasks.rktd       # into another folder
raco rally-bundle --no-image tasks.rktd   # the application alone}|

@filepath{demo/apps/notepad-bundle.rktd} is an example. The application is made for the kind of Mac the command runs on.
The libraries Rally uses are copied in when they are built or installed at that moment (Skia, AccessKit).

Declaring a file type makes the system offer the application for files of that kind. Rally does not yet hand a
double-clicked file to the program.

An icon is an @tt{.icns} file. macOS makes one from a folder of PNG files named as Apple asks, with
@tt{iconutil -c icns Tasks.iconset}.

@section{Signing it yourself}

The application and the disk image are unsigned. A Mac that downloads them says it cannot check them, and by default
does not open them. To give an application to other people, sign it with your own certificate from the Apple Developer
Program, and have Apple notarize it. The certificate and the password stay in your keychain, never in the description or
the repository.

Sign the application, then make the image again from the signed application, sign the image, send it to Apple and attach
the answer:

@verbatim|{raco rally-bundle --no-image tasks.rktd
codesign --force --deep --options runtime --timestamp \
         --sign "Developer ID Application: Your Name (TEAMID)" dist/Tasks.app
hdiutil create -ov -format UDZO -volname Tasks -srcfolder dist/Tasks.app dist/Tasks-1.0.dmg
codesign --timestamp --sign "Developer ID Application: Your Name (TEAMID)" dist/Tasks-1.0.dmg
xcrun notarytool submit dist/Tasks-1.0.dmg --keychain-profile your-profile --wait
xcrun stapler staple dist/Tasks-1.0.dmg}|

@tt{xcrun notarytool store-credentials your-profile} saves the password once. Racket's compiler makes machine code while
a program runs, so with the hardened runtime the application may also need the entitlement
@tt{com.apple.security.cs.allow-unsigned-executable-memory}, given to @tt{codesign} with @tt{--entitlements}. These steps
have not been tried.
