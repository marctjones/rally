#lang info
;; Rally (owner's name, 2026-12-20): a widget toolkit for Racket, drawn with Skia. It requires nothing of
;; Rackmac; Rackmac depends on it.
;; One package of several collections (#455): each folder here is one. rally/ is the toolkit, with its public modules on top and the rest
;; in rally/private/, and rally/platform/ the services that need no window; rally-text/ the text model; rally-kit/, rally-racket-draw/
;; and rally-bundle/ what is made on top. An install compiles those. It leaves out rally-tests/, rally-demo/, rally-tools/, native/ and the
;; tests inside the others, each by its own info.rkt, because Racket does not read what to leave out here.
(define collection 'multi)
;; Beta until the owner says that it is 1.0 (2026-12-22)
(define version "0.56")
;; The libraries that Rally loads come built, a package for each kind of computer (rally-tools/native-packages.rkt), by address, as they
;; are in no catalog (rally #338). An installed package is updated from the address it came from and never from a new one here,
;; so other libraries need other names: of the package, and of the library file in it, which two packages cannot both have.
;; The number and the release in the addresses are those of rally/platform/private/native-set.rktd; rally-tests/rally-native-packages-test.rkt
;; compares them, because an info.rkt cannot read a file.
;; Racket 9: slow work runs on a parallel thread (thread's #:pool)
(define deps '(("base" #:version "9.0")
               "rackunit-lib"   ; rally/test, the kit for an application's tests
               "unix-socket-lib"
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-skia-aarch64-macosx-20.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-skia-x86_64-macosx-20.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-skia-x86_64-linux-20.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-skia-aarch64-linux-20.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-skia-win32-x86_64-20.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-skia-win32-arm64-20.zip" #:platform "win32\\arm64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-accesskit-x86_64-linux-20.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-accesskit-aarch64-linux-20.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-accesskit-win32-x86_64-20.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-accesskit-win32-arm64-20.zip" #:platform "win32\\arm64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-sandbox-x86_64-linux-20.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-sandbox-aarch64-linux-20.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-sandbox-win32-x86_64-20.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-sandbox-win32-arm64-20.zip" #:platform "win32\\arm64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-webpage-aarch64-macosx-20.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-webpage-x86_64-macosx-20.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-webpage-x86_64-linux-20.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-webpage-aarch64-linux-20.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-webpage-win32-x86_64-20.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-webpage-win32-arm64-20.zip" #:platform "win32\\arm64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-aarch64-macosx-20.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-x86_64-macosx-20.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-x86_64-linux-20.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-aarch64-linux-20.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-win32-x86_64-20.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-win32-arm64-20.zip" #:platform "win32\\arm64")))
(define build-deps '("scribble-lib" "racket-doc" "draw-lib" "draw-doc"   ; the manual links to racket/draw
                     "rackunit-doc"))   ; the tutorial's tests link to rackunit's checks
(define pkg-desc "A GUI toolkit with its own windows on macOS, GTK 4 and Windows, drawn by Rally itself")
(define pkg-authors '("marctjones"))
(define license 'MIT)
