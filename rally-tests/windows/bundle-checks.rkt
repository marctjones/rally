#lang racket/base
;; An application that raco rally-bundle makes on Windows (rally #349), from the notepad demo: its manifest (#103), its installer
;; where Inno Setup is, and a second start, which hands its file to the copy that runs (#344). It opens windows and installs the
;; demo for the person who runs it, then removes it, so it is run by itself:
;;   raco test rally-tests/windows/bundle-checks.rkt
(require "../temp.rkt" rackunit racket/file racket/port racket/runtime-path racket/string racket/system ffi/unsafe
         (submod "../../rally-bundle/windows.rkt" checks) "../../rally/platform/files.rkt")
(define-runtime-path command "../../rally-bundle/command.rkt")
(define-runtime-path description "../../rally-demo/apps/notepad-bundle.rktd")

(define user32 (ffi-lib "user32"))
(define-syntax-rule (defu name type) (define name (get-ffi-obj 'name user32 type)))
(defu EnumWindows (_fun (_fun _pointer _intptr -> _int) _intptr -> _int))
(defu GetWindowThreadProcessId (_fun _pointer (pid : (_ptr o _uint32)) -> _uint32 -> pid))
(defu GetWindowTextW (_fun _pointer _pointer _int -> _int))
(defu IsWindowVisible (_fun _pointer -> _int))
(defu PostMessageW (_fun _pointer _uint32 _uintptr _intptr -> _int))
(defu GetWindowDpiAwarenessContext (_fun _pointer -> _intptr))
(defu AreDpiAwarenessContextsEqual (_fun _intptr _intptr -> _int))
(define per-monitor-v2 -4) (define WM_CLOSE #x0010)

(define (title-of hwnd)
  (define p (malloc 'raw 1024))
  (define n (GetWindowTextW hwnd p 512))
  (define bs (make-bytes (* 2 n)))
  (memcpy bs p (* 2 n))
  (free p)
  (let ([c (bytes-open-converter "platform-UTF-16" "platform-UTF-8")])
    (define-values (out _n _status) (bytes-convert c bs))
    (bytes-close-converter c)
    (bytes->string/utf-8 out #\?)))
;; the windows a process shows
(define (windows-of pid)
  (define found '())
  (EnumWindows (lambda (hwnd _)
                 (when (and (= pid (GetWindowThreadProcessId hwnd)) (not (zero? (IsWindowVisible hwnd)))) (set! found (cons hwnd found)))
                 1)
               0)
  found)
(define (window-titled pid part)
  (for/or ([hwnd (in-list (windows-of pid))]) (and (string-contains? (title-of hwnd) part) hwnd)))
(define (wait-for seconds get) (for/or ([_ (in-range (* 10 seconds))]) (or (get) (begin (sleep 0.1) #f))))

(define dist (build-path test-temp-dir "dist"))
(define installer? (and (find-inno-setup) #t))
(define (file name) (define p (build-path test-temp-dir name)) (display-to-file (string-append "This is " name) p) p)
(define (start exe path) (let-values ([(p out in err) (subprocess #f #f #f exe path)]) (close-output-port in) p))
(define (ended? p) (not (eq? (subprocess-status p) 'running)))

(test-case "raco rally-bundle makes the application, with a manifest of its own"
  (parameterize ([current-command-line-arguments
                  (list->vector (append (if installer? '() '("--no-installer")) (list "-o" (path->string dist) (path->string description))))])
    (dynamic-require `(submod ,command run) #f))
  (define bs (file->bytes (build-path dist "Notepad" "Notepad.exe")))
  (check-equal? (length (regexp-match* #rx#"PerMonitorV2" bs)) 1)
  (check-equal? (length (regexp-match* #rx#"<assembly " bs)) 1 "and no other beside it")
  (check-true (file-exists? (build-path dist "Notepad" "licenses" "skia" "skia" "LICENSE.skia")) "with its licence texts (#508)"))

;; it opens a file, is per-monitor DPI aware, and takes the file of a second start; installed, a link of its own too (#641)
(define (check-program exe #:link? [link? #f])
  (define first (start exe (file "one.txt")))
  (dynamic-wind
   void
   (lambda ()
     (define one (wait-for 30 (lambda () (window-titled (subprocess-pid first) "one.txt"))))
     (check-true (cpointer? one) "a window with the file")
     (when one
       (check-equal? (AreDpiAwarenessContextsEqual (GetWindowDpiAwarenessContext one) per-monitor-v2) 1))
     (define second (start exe (file "two.txt")))
     (check-true (cpointer? (wait-for 30 (lambda () (window-titled (subprocess-pid first) "two.txt")))) "the running copy opens it")
     (check-true (wait-for 10 (lambda () (ended? second))) "and the second one ends")
     (unless (ended? second) (subprocess-kill second #t))
     (when link?
       (define before (length (windows-of (subprocess-pid first))))
       (open-url "rally-notepad:Buy%20milk")
       (check-true (wait-for 30 (lambda () (= (add1 before) (length (windows-of (subprocess-pid first)))))) "Windows hands a link to the running copy"))
     (for ([hwnd (in-list (windows-of (subprocess-pid first)))]) (PostMessageW hwnd WM_CLOSE 0 0))
     (check-true (wait-for 10 (lambda () (ended? first))) "it ends with its last window"))
   (lambda ()
     (unless (ended? first) (subprocess-kill first #t))
     (for ([name '("one.txt" "two.txt")]) (delete-directory/files (build-path test-temp-dir name) #:must-exist? #f)))))

(test-case "the application runs from its folder"
  (check-program (build-path dist "Notepad" "Notepad.exe")))

(test-case "a program that fails while it starts says so in a box (#398)"
  (define folder (build-path test-temp-dir "broken"))
  (make-directory folder)
  (display-to-file "#lang racket/base\n(module+ main (error \"no such luck\"))\n" (build-path folder "broken.rkt"))
  (write-to-file '((program "broken.rkt") (name "Broken") (identifier "org.rally.broken") (version "1")) (build-path folder "broken.rktd"))
  (parameterize ([current-command-line-arguments
                  (vector "--no-installer" "-o" (path->string folder) (path->string (build-path folder "broken.rktd")))]
                 [current-namespace (make-base-namespace)])     ; the command runs when its module is new
    (dynamic-require `(submod ,command run) #f))
  (define-values (p out in err) (subprocess #f #f #f (build-path folder "Broken" "Broken.exe")))
  (close-output-port in)
  (define box (wait-for 30 (lambda () (window-titled (subprocess-pid p) "Something went wrong in Broken"))))
  (check-true (cpointer? box) "the box")
  (when box (PostMessageW box WM_CLOSE 0 0))
  (check-true (wait-for 10 (lambda () (ended? p))) "it ends once the box is closed")
  (unless (ended? p) (subprocess-kill p #t))
  (check-equal? (subprocess-status p) 1))

(define (registered? key name)
  (parameterize ([current-output-port (open-output-nowhere)] [current-error-port (open-output-nowhere)])
    (system* (find-executable-path "reg.exe") "query" (string-append "HKCU\\Software\\Classes\\" key) "/v" name)))
(cond
  [(not installer?) (eprintf "bundle checks: no Inno Setup, so no installer is checked\n")]
  [else
   (test-case "its installer installs it, offers it for its files, and leaves nothing of it"
     (define to (build-path test-temp-dir "installed"))
     (check-true (system* (build-path dist "Notepad-0.1-setup.exe") "/VERYSILENT" "/SUPPRESSMSGBOXES" "/NORESTART"
                          (format "/DIR=~a" (path->string to))))
     (define exe (build-path to "Notepad.exe"))
     (check-true (file-exists? exe))
     (check-true (registered? ".txt\\OpenWithProgids" "org.rally.notepad.txt"))
     (check-true (registered? "rally-notepad" "URL Protocol"))
     (check-program exe #:link? #t)
     (check-true (system* (build-path to "unins000.exe") "/VERYSILENT" "/SUPPRESSMSGBOXES" "/NORESTART"))
     ;; the uninstaller goes on in a copy of itself
     (check-true (wait-for 30 (lambda () (not (file-exists? exe)))))
     (check-false (registered? ".txt\\OpenWithProgids" "org.rally.notepad.txt"))
     (check-false (registered? "rally-notepad" "URL Protocol")))])
