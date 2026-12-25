#lang racket/base
;; The files service on the system's own backend (FSEvents, inotify or ReadDirectoryChangesW; the
;; Trash, the freedesktop trash or the Recycle Bin), the same checks on every OS, plus the test backend.
(require "temp.rkt" rackunit racket/file racket/list racket/async-channel net/url-string rally/platform/files)

(define (temp-dir) (make-temporary-directory "rally-platform-~a"))

;; A watch that queues its batches; (next-changes) waits for the next one.
(define (call-with-watch dir proc)
  (define ch (make-async-channel))
  (define w (watch-folder dir (lambda (changes) (async-channel-put ch changes)) #:debounce 0.2))
  (define (next-changes [timeout 10])
    (or (sync/timeout timeout ch) (error 'next-changes "no change reported within ~a s" timeout)))
  ;; collect batches until `done?` holds of everything seen so far
  (define (changes-until done? [timeout 10])
    (define deadline (+ (current-inexact-milliseconds) (* 1000 timeout)))
    (let loop ([seen '()])
      (if (done? seen)
          seen
          (let ([b (sync/timeout (max 0 (/ (- deadline (current-inexact-milliseconds)) 1000)) ch)])
            (if b (loop (append seen b)) (fail-check (format "saw only ~s" seen)))))))
  (dynamic-wind void (lambda () (proc w next-changes changes-until)) (lambda () (stop-watch! w))))

(define (kinds-of changes path)
  (for/list ([c (in-list changes)] #:when (equal? (file-change-path c) path)) (file-change-kind c)))
(define (saw? kind path) (lambda (seen) (memq kind (kinds-of seen path))))

(test-case "a watch reports files added, rewritten and removed, below the root too"
  (define dir (temp-dir))
  (define start (live-watch-count))
  (call-with-watch dir
    (lambda (w next-changes changes-until)
      (check-equal? (live-watch-count) (add1 start))
      (check-equal? (folder-watch-root w) (path->complete-path dir))
      (define f (build-path dir "a.md"))
      (display-to-file "one" f)
      (changes-until (saw? 'added f))
      (sleep 0.3)
      (display-to-file "two, longer" f #:exists 'truncate)
      (changes-until (saw? 'modified f))
      (define sub (build-path dir "sub"))
      (make-directory sub)
      (define g (build-path sub "b.md"))
      (display-to-file "below" g)
      (changes-until (saw? 'added g))
      (delete-file f)
      (changes-until (saw? 'removed f))
      (define h (build-path sub "c.md"))
      (rename-file-or-directory g h)
      (define seen (changes-until (lambda (s) (and ((saw? 'removed g) s) ((saw? 'added h) s)))))
      (check-not-false (memq 'added (kinds-of seen h)))))
  (check-equal? (live-watch-count) start)
  (delete-directory/files dir))

(test-case "a batch folds a file made and changed in one burst into one 'added"
  (define dir (temp-dir))
  (call-with-watch dir
    (lambda (w next-changes changes-until)
      (define f (build-path dir "burst.txt"))
      (for ([i 5]) (display-to-file (make-string i #\x) f #:exists 'truncate))
      (define seen (changes-until (saw? 'added f)))
      (check-equal? (kinds-of seen f) '(added))))
  (delete-directory/files dir))

(test-case "a directory moved in reports what it holds"
  (define dir (temp-dir))
  (define outside (temp-dir))
  (define inner (build-path outside "moved"))
  (make-directory inner)
  (display-to-file "x" (build-path inner "x.md"))
  (call-with-watch dir
    (lambda (w next-changes changes-until)
      (define target (build-path dir "moved"))
      (rename-file-or-directory inner target)
      (changes-until (saw? 'added target))
      ;; a file made in it afterwards is seen: the new directory is watched too
      (define y (build-path target "y.md"))
      (display-to-file "y" y)
      (changes-until (saw? 'added y))))
  (delete-directory/files dir)
  (delete-directory/files outside))

(test-case "a stopped watch reports nothing more and is no longer live"
  (define dir (temp-dir))
  (define ch (make-async-channel))
  (define w (watch-folder dir (lambda (c) (async-channel-put ch c)) #:debounce 0.05))
  (check-true (folder-watch-live? w))
  (stop-watch! w)
  (stop-watch! w)                                   ; twice is harmless
  (check-false (folder-watch-live? w))
  (display-to-file "late" (build-path dir "late.md"))
  (check-false (sync/timeout 1 ch))
  (delete-directory/files dir))

(test-case "many watches started and stopped leave none live"
  (define dirs (for/list ([i 20]) (temp-dir)))
  (define start (live-watch-count))
  (for ([round 3])
    (define ws (for/list ([d dirs]) (watch-folder d void)))
    (check-equal? (live-watch-count) (+ start (length dirs)))
    (for-each stop-watch! ws))
  (check-equal? (live-watch-count) start)
  (for-each delete-directory/files dirs))

(test-case "watching something that is not a directory is an error"
  (define dir (temp-dir))
  (check-exn exn:fail:contract? (lambda () (watch-folder (build-path dir "nope") void)))
  (delete-directory/files dir))

(test-case "trash! moves a file and a folder out of place"
  (define dir (temp-dir))
  (define f (build-path dir "to-trash.txt"))
  (display-to-file "bye" f)
  (define d (build-path dir "folder"))
  (make-directory d)
  (display-to-file "inside" (build-path d "in.txt"))
  (define (go)
    (trash! f)
    (check-false (file-exists? f))
    (trash! d)
    (check-false (directory-exists? d))
    (check-exn exn:fail:filesystem? (lambda () (trash! f))))
  (if (eq? (system-type) 'unix)
      ;; on Linux, a trash of its own: the spec's home trash under XDG_DATA_HOME
      (let ([data (temp-dir)])
        (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
          (putenv "XDG_DATA_HOME" (path->string data))
          (go)
          (define info (directory-list (build-path data "Trash" "info")))
          (check-equal? (sort (map path->string info) string<?) '("folder.trashinfo" "to-trash.txt.trashinfo"))
          (check-true (file-exists? (build-path data "Trash" "files" "to-trash.txt")))
          (check-regexp-match #px"^\\[Trash Info\\]\nPath=/.*to-trash.txt\nDeletionDate=[0-9]{4}-[0-9]{2}-[0-9]{2}T"
                              (file->string (build-path data "Trash" "info" "to-trash.txt.trashinfo"))))
        (delete-directory/files data))
      (go))
  (delete-directory/files dir))

(test-case "an ordinary local file is not a cloud placeholder"
  (define f (make-temporary-file))
  (check-false (cloud-only? f))
  (delete-file f))

(test-case "a document is opened; what would run is not, by path or by url"
  (define-values (b ctl) (make-test-files-backend))
  (parameterize ([current-files-backend b])
    (define dir (temp-dir))
    (define (file! name) (define f (build-path dir name)) (display-to-file "a" f) f)
    (define note (file! "a note.txt"))
    (define program (file! "program.jar"))             ; one that every system runs
    (define (url f) (url->string (path->url f)))
    (open-file note)
    (open-url (url note))
    (check-exn #rx"would run it" (lambda () (open-file program)))
    (check-exn #rx"would run it" (lambda () (open-url (url program))))
    (check-exn #rx"with its scheme" (lambda () (open-url (path->string program))))
    (check-exn #rx"with its scheme" (lambda () (open-url "-a Terminal")))
    (check-exn #rx"of this computer" (lambda () (open-url "file://elsewhere/share/a.txt")))
    (when (eq? (system-type 'os) 'windows)
      (check-exn #rx"of this computer" (lambda () (open-url "file:////elsewhere/share/a.txt"))))
    (check-true (runs-when-opened? program))
    (check-false (runs-when-opened? note))
    (check-equal? (test-files-calls ctl) (list (list 'open-file note) (list 'open-file note)))
    (delete-directory/files dir)))

(test-case "the test backend records calls and delivers changes"
  (define-values (b ctl) (make-test-files-backend))
  (parameterize ([current-files-backend b])
    (define dir (temp-dir))
    (define f (build-path dir "a.md"))
    (display-to-file "a" f)
    (trash! f)
    (reveal! dir)
    (open-url "https://racket-lang.org")
    (set-test-files-cloud-only! ctl (lambda (p) #t))
    (check-true (cloud-only? f))
    (check-true (file-exists? f) "the test backend touches nothing")
    (define ch (make-async-channel))
    (define w (watch-folder dir (lambda (c) (async-channel-put ch c)) #:debounce 0.01))
    (check-equal? (test-files-watched ctl) (list (path->complete-path dir)))
    (test-files-emit! ctl dir (list (file-change 'added f 'file) (file-change 'modified f 'file)))
    (check-equal? (sync/timeout 5 ch) (list (file-change 'added f 'file)))
    (stop-watch! w)
    (check-equal? (test-files-watched ctl) '())
    (check-equal? (map car (test-files-calls ctl))
                  '(trash! reveal! open-url cloud-only? watch unwatch))
    (delete-directory/files dir)))

(test-case "on the headless host nothing reaches the person's desktop unless a backend was picked (#487)"
  (define dir (temp-dir))
  (define f (build-path dir "a.txt"))
  (display-to-file "a" f)
  (define env (make-environment-variables #"RALLY_HOST" #"headless"))
  (parameterize ([current-environment-variables env])
    (for ([ask (list (lambda () (open-file f)) (lambda () (open-url "rally-test-no-such-scheme:x")) (lambda () (reveal! (build-path dir "none"))) (lambda () (trash! f)))])
      (check-exn #rx"RALLY_HOST is headless.*current-files-backend.*make-test-files-backend" ask))
    (check-true (file-exists? f))
    ;; what shows nothing goes on
    (check-false (cloud-only? f))
    (stop-watch! (watch-folder dir void))
    (define-values (b ctl) (make-test-files-backend))
    (parameterize ([current-files-backend b]) (open-file f))
    (check-equal? (test-files-calls ctl) (list (list 'open-file f))))
  (delete-directory/files dir))
