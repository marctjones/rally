#lang info
;; Rally (owner's name, 2026-12-20): a widget toolkit for Racket, drawn with Skia. It requires nothing of
;; Rackmac; Rackmac depends on it.
(define collection "rally")
;; Beta until the owner says that it is 1.0 (2026-12-22)
(define version "0.12")
;; The libraries that Rally loads come built, a package for each kind of computer (tools/native-packages.rkt), by address, as they
;; are in no catalog (rally #338). An installed package is updated from the address it came from and never from a new one here,
;; so other libraries need other names: of the package, and of the library file in it, which two packages cannot both have.
;; Racket 9: slow work runs on a parallel thread (thread's #:pool)
(define deps '(("base" #:version "9.0")
               "rackunit-lib"   ; rally/test, the kit for an application's tests
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-skia-aarch64-macosx-10.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-skia-x86_64-macosx-10.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-skia-x86_64-linux-10.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-skia-aarch64-linux-10.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-skia-win32-x86_64-10.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-skia-win32-arm64-10.zip" #:platform "win32\\arm64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-accesskit-x86_64-linux-10.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-accesskit-aarch64-linux-10.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-accesskit-win32-x86_64-10.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-accesskit-win32-arm64-10.zip" #:platform "win32\\arm64")))
(define build-deps '("compiler-lib" "rackcheck-lib" "scribble-lib" "racket-doc" "draw-lib" "draw-doc"   ; the manual links to racket/draw
                     "rackunit-doc"))   ; the tutorial's tests link to rackunit's checks
(define scribblings '(("scribblings/rally.scrbl" (multi-page) ("GUI Libraries"))))
(define pkg-desc "A GUI toolkit with its own windows on macOS, GTK 4 and Windows, drawn by Rally itself")
(define pkg-authors '("marctjones"))
(define license 'MIT)
;; rally-platform/ is a package of its own (rally #46), installed beside this one; until the split into
;; packages (#1) this repository's root is also the rally package, so it leaves that folder alone. rally-racket-draw/ (#353)
;; is left out because it needs pict-lib, plot-lib and syntax-color-lib, which rally does not.
(define compile-omit-paths '("rally-platform" "rally-racket-draw"))
(define test-omit-paths '("rally-platform" "rally-racket-draw"))
