#lang info
;; rally-platform (rally #46): the non-GUI platform services, collection rally/platform. One
;; contracted interface per service, a backend per OS chosen once at start-up, and a test backend.
;; It needs only Racket's base libraries and the FFI, so a program without a GUI can install and use it alone.
(define collection 'multi)
(define version "0.13")   ; beta, as Rally is
;; SQLite with FTS5, for rally/platform/search: built, for each kind of computer. New ones need new names (Rally's info.rkt says why).
(define deps '("base" "unix-socket-lib"
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-platform-sqlite-aarch64-macosx-10.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-platform-sqlite-x86_64-macosx-10.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-platform-sqlite-x86_64-linux-10.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-platform-sqlite-aarch64-linux-10.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-platform-sqlite-win32-x86_64-10.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.12/rally-platform-sqlite-win32-arm64-10.zip" #:platform "win32\\arm64")))
(define build-deps '("rackunit-lib" "scribble-lib" "racket-doc"))
(define pkg-desc "Rally's platform services without a GUI: files, watching, search, processes, paths, copies of unsaved work, credentials, spelling, number and date formats, news of updates")
(define pkg-authors '("marctjones"))
(define license 'MIT)
