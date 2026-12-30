#lang scribble/manual
@(require (for-label racket/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "bundle"]{An application people can install}

@tt{raco rally-bundle} makes an application of a program, and a file that people install it from: a disk image on macOS, a
@tt{.deb} and a Flatpak on Linux, an installer on Windows. A file says what the application is. Racket goes inside, so the person who gets it
needs none. The command makes what fits the system and the kind of processor it runs on, so run it once on each.

@section{The description}

The file is data, read and never run. Paths in it are relative to its folder.

@verbatim|{((program    "tasks.rkt")           ; the program, with a main submodule or a body that opens its window
 (name       "Tasks")               ; the application's name, and its file name
 (identifier "org.example.tasks")   ; a reverse domain name that stays the same from version to version
 (version    "1.0")                 ; one to three numbers
 (summary    "A list of what to do")  ; optional: one line, which Linux shows under the name
 (icon       "tasks.icns" "tasks.ico" "tasks.svg")  ; optional: macOS, Windows, Linux
 (file-type  "Task list" "tasks")   ; optional, once for each type: a title, then extensions without the dot
 (file-type  "Plain text" "text/plain" "txt" "text")  ; with a MIME type first, for a type that others have too
 (link       "tasks")               ; optional: links such as tasks:today open the program
 (scripting  #t)                    ; only for a program with a scripting prompt: see below
 (door       #t)                    ; only for a program that can open a door: see below
 (extensions #t)                    ; only for a program that starts extensions: see below
 (flatpak    "--share=network"))     ; optional: what more the Flatpak may do
 (deb        "Depends: libsecret-1-0"))  ; optional: fields for the .deb}|

@itemlist[
@item{@bold{Identifier.} Give @racket[run-application] the same one, as its @racket[#:id].}
@item{@bold{Icons.} Each system takes the file made for it: @tt{.icns}, @tt{.ico}, and on Linux @tt{.svg} or a square @tt{.png} of at
most 512 pixels. GNOME Software shows the icon of a Flatpak that is not installed yet only when it is a @tt{.png} of 64 or 128
pixels. One that is not there leaves the application with Racket's icon, or on Linux with none. macOS makes an
@tt{.icns} file from a folder of PNG files named as Apple asks, with @tt{iconutil -c icns Tasks.iconset}.}
@item{@bold{File types.} The system offers the application for files of these types, and hands it the ones a person opens.
@racket[run-application] gives them to the program. On Linux a type without a MIME type gets one of the application's own.}
@item{@bold{Links.} A link that begins with the name and a colon opens the application, or goes to the one that runs, from a web page, a mail or another program. Take a name that nobody else has: where two
programs declare the same, the system picks one. The identifier is the safest, as in @tt{org.example.tasks:today}. Give @racket[run-application] the same names as its @racket[#:link-schemes], and read there what a link may do. On
Windows a link works once the application is installed, and on Linux with the @tt{.deb} or the Flatpak. On macOS it works once the application is in Applications.}
@item{@bold{Scripting.} A program that has a scripting prompt for its users (@racketidfont{rally-kit/scripting}) is made only when its description says @tt{(scripting #t)}, so that no
application has one unnoticed. The prompt of @exec{rally/live} and the door for developing are never packed: a program that requires them is refused.}
@item{@bold{Doors.} A program that can open a door (@secref["door"]), itself or by a library that it requires, is made only when its description says @tt{(door #t)}. A door that the application opens for other programs works in the application, the @tt{.deb} and the installers, and not in the Flatpak, whose files and network a program outside does not
reach.}
@item{@bold{Extensions.} A program that can start extensions written by others (@racketmodname[rally/extensions]) is made only when its description says @tt{(extensions #t)}. The application then carries a second
Racket that they run in, and the modules that they may require (@secref["extension-modules"]): about 55 MB more on disk, and 10 MB in a download. It takes no memory until an extension starts.}]

@section{Making it}

@verbatim|{raco rally-bundle tasks.rktd                 # into the folder dist
raco rally-bundle -o out tasks.rktd          # into another folder
raco rally-bundle --no-installer tasks.rktd  # the application alone}|

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ()) #:style 'boxed
(list (list @bold{System} @bold{The application} @bold{What people install} @bold{Needs})
      (list "macOS" @filepath{Tasks.app} @filepath{Tasks-1.0.dmg} "nothing more")
      (list "Linux" @elem{@filepath{Tasks}, laid out as @filepath{/usr} is} @elem{@filepath{org.example.tasks_1.0_amd64.deb}, @filepath{Tasks-1.0.flatpak}} @elem{@tt{dpkg-deb} for the one; @tt{flatpak}, with GNOME's runtime, for the other})
      (list "Windows" @elem{@filepath{Tasks}, with @filepath{Tasks.exe}} @filepath{Tasks-1.0-setup.exe} "Inno Setup 6.3 or later"))]

@filepath{rally-demo/apps/notepad-bundle.rktd} is an example. The libraries Rally uses are copied in when they are built or installed
at that moment (Skia, AccessKit). For a program that searches (@racketmodname[rally/platform/search]) or shows web pages (@racketmodname[rally/web-page]), install the package that brings that part first. When it is missing,
@exec{raco rally-bundle} says so and makes the application without it.

@bold{The program's modules} are compiled files in a folder of the application, and not packed into the executable as @exec{raco exe} does it. The program starts sooner so and takes less memory, since Racket reads a module only when something
requires it. What the program requires late has to be named in a way that can be found: @racket[lazy-require], @racket[define-runtime-path] or @racket[define-runtime-module-path-index]. A module whose name is only computed while the program
runs is not in the application, as with @exec{raco exe}. The folder has no source. What @exec{raco exe} alone makes is only for the computer
it was made on: until @exec{raco distribute} has put it in a folder with its libraries, it names those by their place on that computer.

@bold{Licences.} The application carries the licence texts of what Rally put into it: Rally's own with its icons and font, Racket's, and those of everything linked into the
native libraries. They are in @filepath{share/doc/<identifier>/licenses} on Linux, which the @tt{.deb} puts under @filepath{/usr}, in @filepath{licenses} beside the program on Windows, and in
@filepath{Contents/Resources/licenses} on macOS, with a @filepath{README.txt} that says which is which. For a library that you built yourself the command asks @tt{cargo} and @tt{rustc} what is in it. The
licences of what else your program brings, such as other packages, their libraries and your pictures, are yours to add.

On Linux the command makes the package whose tool is there, and both when both are. It says which one it could not make.

The @tt{.deb} is for Debian 13, Ubuntu 24.04 and later, and what is made from them: @tt{sudo apt install ./org.example.tasks_1.0_amd64.deb}.
It uses the system's GTK 4, may do what any program may, and puts the application in @filepath{/opt}. It asks for the C library that
Rally's libraries were built for, or a later one. A @tt{deb} clause gives fields of the package's control file, such as
@tt{"Maintainer: Your Name <you at example.org>"} and @tt{"Homepage: https://example.org"}. What a @tt{Depends} field names is added to
what Rally needs: a program that keeps passwords with @racketidfont{rally/platform/credentials} needs @tt{libsecret-1-0}.

The Flatpak is for every distribution. It takes GTK 4 from GNOME's runtime, which is downloaded from Flathub when the person has it not yet. It runs apart from
the rest of the system: it may show windows, draw on the graphics card and send notifications, and gets the files that a person
opens or chooses. A program that needs more says so with @tt{flatpak} clauses, whose strings are options of
@tt{flatpak build-finish}: @tt{--share=network}, @tt{--filesystem=home}, or @tt{--talk-name=org.freedesktop.secrets} for passwords.
A tray icon needs @tt{--talk-name=org.kde.StatusNotifierWatcher}, and progress on the icon in the dock
@tt{--talk-name=com.canonical.Unity}.

On Windows the program's file gets a manifest of its own, which says that it draws its own pixels on every monitor and takes today's
dialogs, UTF-8 and long paths.

When the program fails while it starts, the application says what went wrong in a box, on each system, since the person who opened
it sees no terminal. Then the error goes where it always does. Started from a terminal, it is told there alone. An error in a program
that is running, such as in an action, shows no box.

The Windows installer is for the person who runs it, and asks for no administrator's password. An administrator installs for
everybody with @tt{/ALLUSERS}. Inno Setup's makers ask those who use it for business to buy a licence.

The Windows installer and the Mac's disk image have been tried, with the example.

@section{Signing it yourself}

What the command makes is signed by nobody, and it takes no certificate and no password: they stay in your keychain or your system's
store, never in the description or the repository. These steps have not been tried.

@bold{macOS.} A Mac that downloads such an application says that it cannot check it, and does not open it until the person allows it
in System Settings, under Privacy & Security. For an application that opens at once, sign it with a
certificate from the Apple Developer Program, first the libraries inside it, make the image again from the signed application, sign
the image, send it to Apple and attach the answer:

@verbatim|{raco rally-bundle --no-installer tasks.rktd
find dist/Tasks.app/Contents/Resources -name '*.dylib' -exec codesign --force --timestamp \
         --sign "Developer ID Application: Your Name (TEAMID)" {} +
codesign --force --deep --options runtime --timestamp \
         --sign "Developer ID Application: Your Name (TEAMID)" dist/Tasks.app
mkdir dist/image && ditto dist/Tasks.app dist/image/Tasks.app && ln -s /Applications dist/image/Applications
hdiutil create -ov -format UDZO -volname Tasks -srcfolder dist/image dist/Tasks-1.0.dmg
codesign --timestamp --sign "Developer ID Application: Your Name (TEAMID)" dist/Tasks-1.0.dmg
xcrun notarytool submit dist/Tasks-1.0.dmg --keychain-profile your-profile --wait
xcrun stapler staple dist/Tasks-1.0.dmg}|

@tt{xcrun notarytool store-credentials your-profile} saves the password once. Racket's compiler makes machine code while
a program runs, so with the hardened runtime the application may also need the entitlement
@tt{com.apple.security.cs.allow-unsigned-executable-memory}, given to @tt{codesign} with @tt{--entitlements}.

@bold{Windows.} Windows warns of an unsigned installer that few people have run. With a code signing certificate in the system's store,
sign the program, make the installer again from the script beside it, and sign the installer:

@verbatim|{raco rally-bundle --no-installer tasks.rktd
signtool sign /a /fd SHA256 /tr http://timestamp.digicert.com /td SHA256 dist\Tasks\Tasks.exe
ISCC dist\Tasks.iss
signtool sign /a /fd SHA256 /tr http://timestamp.digicert.com /td SHA256 dist\Tasks-1.0-setup.exe}|

@bold{Linux.} A @tt{.deb} or a Flatpak file needs no signature to be installed. One that comes from a repository, such as Flathub, is signed there.

@section{New versions}

Installing a newer version replaces the older one and keeps the person's settings, as long as the identifier is the same. To tell
people that there is one, a program asks @racketidfont{rally/platform/updates} and shows the page to get it from. The Flatpak needs
@tt{--share=network} for that; one from a repository is updated by the system. A newer @tt{.deb} is installed the same way as the first.
