#lang racket/base
;; An application that raco rally-bundle makes on macOS (rally #349), from the notepad demo: its seal, its disk image, and files
;; that the desktop hands it, also while it runs (#344); and the news of a newer version, from a real address. It opens windows
;; and reads the web, so it is run by itself, on a Mac that nobody is using:
;;   RALLY_ON_SCREEN=1 raco test rally-tests/macos/bundle-checks.rkt
;; The application gets a home folder of its own, so it finds nothing of the person's, and what the checks install is removed at the end.
(require "../temp.rkt" rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         ffi/unsafe ffi/unsafe/objc "../on-screen.rkt" "../../rally/platform/updates.rkt")
(unless (on-screen? "the check of a packaged application" #:hidden? #f) (exit 0))
(define-runtime-path command "../../rally-bundle/command.rkt")
(define-runtime-path description "../../rally-demo/apps/notepad-bundle.rktd")

(define (tool program . args) (apply system* program args))
(define (output program . args)
  (with-output-to-string (lambda () (apply system* program args))))
(define (wait-for seconds get) (for/or ([_ (in-range (* 10 seconds))]) (or (get) (begin (sleep 0.1) #f))))

(define dist (build-path test-temp-dir "dist"))
(define home (build-path test-temp-dir "home"))
;; in the person's home folder for as long as the checks run: macOS opens no links with an application in a temporary folder
(define applications (make-temporary-directory "rally-checks-~a" #:base-dir (find-system-path 'home-dir)))
(define installed (build-path applications "Notepad.app"))
(define register "/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister")
(void (plumber-add-flush! (current-plumber)
                          (lambda (handle)
                            (when (directory-exists? applications)
                              (tool register "-u" (path->string installed))
                              (delete-directory/files applications #:must-exist? #f)))))
(make-directory* home)
(define (file name) (define p (build-path test-temp-dir name)) (display-to-file (string-append "This is " name) p) p)

;; ---- the application's processes and windows ----
(define (processes)
  (map string->number
       (string-split (output "/usr/bin/pgrep" "-f" (regexp-quote (path->string (build-path installed "Contents" "MacOS" "Notepad")))))))
(ffi-lib "/System/Library/Frameworks/Foundation.framework/Foundation")
(import-class NSString)
(define CGWindowListCopyWindowInfo
  (get-ffi-obj "CGWindowListCopyWindowInfo" (ffi-lib "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics")
               (_fun _uint32 _uint32 -> _id)))
(define kCGWindowListOptionOnScreenOnly 1) (define kCGWindowListExcludeDesktopElements 16)
;; how many ordinary windows of the process are on the screen; their titles would need the person's leave
(define (window-count pid)
  (define all (CGWindowListCopyWindowInfo (+ kCGWindowListOptionOnScreenOnly kCGWindowListExcludeDesktopElements) 0))
  (define (field window key)
    (tell #:type _long (tell window objectForKey: (tell NSString stringWithUTF8String: #:type _string/utf-8 key)) longValue))
  (begin0
    (for/sum ([i (in-range (tell #:type _ulong all count))])
      (define window (tell all objectAtIndex: #:type _ulong i))
      (if (and (= pid (field window "kCGWindowOwnerPID")) (zero? (field window "kCGWindowLayer"))) 1 0))
    (tellv all release)))
;; the notepad notes each file it opens
(define (opened? name)
  (define settings (build-path home "Library" "Application Support" "Rally Notepad" "settings.rktd"))
  (and (file-exists? settings) (string-contains? (file->string settings) name)))
(define (open-with-application file)
  (tool "/usr/bin/open" "--env" (format "HOME=~a" home) "-a" (path->string installed) (path->string file)))

;; ---- the checks ----
(test-case "raco rally-bundle makes the application, sealed as a whole, and its disk image"
  (parameterize ([current-command-line-arguments (vector "-o" (path->string dist) (path->string description))])
    (dynamic-require `(submod ,command run) #f))
  (check-true (tool "/usr/bin/codesign" "--verify" "--deep" "--strict" (path->string (build-path dist "Notepad.app"))))
  (check-true (file-exists? (build-path dist "Notepad.app" "Contents" "Resources" "licenses" "skia" "skia" "LICENSE.skia")) "with its licence texts (#508)"))

(test-case "the disk image holds the application and the way to Applications"
  (define volume (build-path test-temp-dir "volume"))
  (make-directory* volume)
  ;; not -quiet: it has failed on GitHub's machines now and then, and only its message says why
  (check-true (tool "/usr/bin/hdiutil" "attach" "-nobrowse" "-readonly" "-mountpoint" (path->string volume)
                    (path->string (build-path dist "Notepad-0.1.dmg"))))
  (dynamic-wind
   void
   (lambda ()
     (check-equal? (resolve-path (build-path volume "Applications")) (string->path "/Applications"))
     (check-true (tool "/usr/bin/ditto" (path->string (build-path volume "Notepad.app")) (path->string installed))))
   (lambda () (tool "/usr/bin/hdiutil" "detach" "-quiet" (path->string volume))))
  (check-true (tool "/usr/bin/codesign" "--verify" "--deep" "--strict" (path->string installed)) "still sealed"))

(test-case "the application opens a file from the desktop, and the next one in the copy that runs"
  (dynamic-wind
   void
   (lambda ()
     (check-true (open-with-application (file "one.txt")))
     (check-true (wait-for 30 (lambda () (opened? "one.txt"))) "it opens the file it was started with")
     (define running (processes))
     (check-equal? (length running) 1)
     (check-true (wait-for 10 (lambda () (= 1 (window-count (car running))))) "in one window, with no empty one beside it")
     (check-true (open-with-application (file "two.txt")))
     (check-true (wait-for 30 (lambda () (opened? "two.txt"))) "and one that comes while it runs")
     (check-equal? (processes) running "in the same copy")
     (check-true (wait-for 10 (lambda () (= 2 (window-count (car running))))) "in a window of its own")
     ;; a link of its own (#641), by its scheme alone
     (check-true (tool register "-f" (path->string installed)))
     (check-true (tool "/usr/bin/open" "--env" (format "HOME=~a" home) "rally-notepad:Buy%20milk"))
     (check-true (wait-for 30 (lambda () (= 3 (window-count (car running))))) "a link opens a note in the copy that runs")
     ;; a second copy of the application, as the one on the disk image is
     (define second-copy (build-path test-temp-dir "Second" "Notepad.app"))
     (make-directory* (build-path test-temp-dir "Second"))
     (check-true (tool "/usr/bin/ditto" (path->string installed) (path->string second-copy)))
     (check-true (tool "/usr/bin/open" "-n" "--env" (format "HOME=~a" home) "-a" (path->string second-copy) (path->string (file "three.txt"))))
     (check-true (wait-for 30 (lambda () (opened? "three.txt"))) "a file opened with another copy comes to the one that runs (#580)")
     (check-true (wait-for 10 (lambda () (= 4 (window-count (car running))))))
     (check-equal? (processes) running))
   (lambda () (for ([pid (in-list (processes))]) (tool "/bin/kill" (number->string pid))))))

(test-case "news of a newer version comes from a real address"
  (define address "https://raw.githubusercontent.com/marctjones/rally/develop/rally-demo/apps/notepad-release.json")
  (define newer (newer-release "0.0.1" address))
  (check-true (release? newer))
  (when newer (check-equal? (release-version newer) "0.1"))
  (check-false (newer-release "0.1" address)))
