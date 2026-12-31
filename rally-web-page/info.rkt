#lang info
;; What rally/web-page needs besides Rally: the program that shows a page in a window of its own (#737). The modules are the package rally's; a program that uses them names this
;; package in its dependencies, by this folder's address. rally-tests/rally-native-packages-test.rkt compares the addresses with the published set.
(define collection 'multi)
(define version "0.82")
(define deps '("base"
               ("https://github.com/marctjones/rally.git#v0.82" #:version "0.82")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.82/rally-webpage-aarch64-macosx-25.zip" #:platform "aarch64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.82/rally-webpage-x86_64-macosx-25.zip" #:platform "x86_64-macosx")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.82/rally-webpage-x86_64-linux-25.zip" #:platform "x86_64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.82/rally-webpage-aarch64-linux-25.zip" #:platform "aarch64-linux")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.82/rally-webpage-win32-x86_64-25.zip" #:platform "win32\\x86_64")
               ("https://github.com/marctjones/rally/releases/download/rally-native-0.82/rally-webpage-win32-arm64-25.zip" #:platform "win32\\arm64")))
(define pkg-desc "The program that shows a web page in a window, for rally/web-page")
(define pkg-authors '("marctjones"))
(define license 'MIT)
