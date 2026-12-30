#lang info
;; What rally/platform/search needs besides Rally: SQLite with FTS5 (#737). The modules are the package rally's; a program that uses them names this
;; package in its dependencies, by this folder's address. rally-tests/rally-native-packages-test.rkt compares the addresses with the published set.
(define collection 'multi)
(define version "0.72")
(define deps '("base"
               ("https://github.com/marctjones/rally.git#v0.72" #:version "0.72")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-aarch64-macosx-20.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-x86_64-macosx-20.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-x86_64-linux-20.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-aarch64-linux-20.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-win32-x86_64-20.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.56/rally-platform-sqlite-win32-arm64-20.zip" #:platform "win32\\arm64")))
(define pkg-desc "SQLite with full-text search, for rally/platform/search")
(define pkg-authors '("marctjones"))
(define license 'MIT)
