#lang racket/base
;; Files (rally #48): move to the trash, show in the file manager, open with the system's handler,
;; tell a cloud placeholder from a local file, and watch a folder tree for changes.
;;
;; One interface, a backend per OS (private/files-macos.rkt, -windows.rkt, -unix.rkt) chosen once
;; on first use, and a test backend that records calls and lets a test deliver changes. A backend is
;; a `files-backend`: plain procedures. `current-files-backend` picks the one in use.
;;
;; Watching. `watch-folder` watches a folder and everything below it. The backend reports raw
;; changes as the OS gives them (FSEvents on macOS, inotify on Linux, ReadDirectoryChangesW on
;; Windows: none of them needs a descriptor per directory); this module collects them until the
;; folder has been quiet for #:debounce seconds (at most #:max-delay after the first), folds each
;; path's changes into one, and calls on-change with the batch, sorted by path. Each watch owns a
;; custodian; `stop-watch!` shuts it down, which frees the OS resources whatever state they are in.
;; `live-watch-count` counts watches started and not yet stopped, so tests check behaviour, not how
;; one OS implements it (rackmac #712).
(require racket/contract/base racket/list racket/match racket/lazy-require net/url-string net/url-structs "private/os.rkt"
         (prefix-in system: "private/programs.rkt"))

(provide
 (struct-out file-change)
 (contract-out
  [trash! (-> path-string? void?)]
  [reveal! (-> path-string? void?)]
  [open-file (-> path-string? void?)]
  [open-url (-> string? void?)]
  [runs-when-opened? (-> path-string? boolean?)]
  [cloud-only? (-> path-string? boolean?)]
  [watch-folder (->* (path-string? (-> (listof file-change?) any))
                     (#:debounce (>=/c 0) #:max-delay (>=/c 0))
                     folder-watch?)]
  [stop-watch! (-> folder-watch? void?)]
  [folder-watch? (-> any/c boolean?)]
  [folder-watch-root (-> folder-watch? complete-path?)]
  [folder-watch-live? (-> folder-watch? boolean?)]
  [live-watch-count (-> exact-nonnegative-integer?)]
  [change-kind/c flat-contract?]
  [entry-kind/c flat-contract?]
  [fold-changes (-> (listof file-change?) (listof file-change?))]
  [files-backend? (-> any/c boolean?)]
  [make-files-backend
   (->* (#:name symbol?
         #:trash! (-> complete-path? any)
         #:reveal! (-> complete-path? any)
         #:open-file (-> complete-path? any)
         #:open-url (-> string? any)
         #:cloud-only? (-> complete-path? any/c)
         #:watch (-> complete-path? (-> (listof file-change?) any) (-> any)))
        files-backend?)]
  [files-backend-name (-> files-backend? symbol?)]
  [current-files-backend (parameter/c (or/c #f files-backend?))]
  [system-files-backend (-> files-backend?)]
  [make-test-files-backend (-> (values files-backend? test-files-control?))]
  [test-files-control? (-> any/c boolean?)]
  [test-files-calls (-> test-files-control? (listof (cons/c symbol? (listof any/c))))]
  [test-files-emit! (-> test-files-control? path-string? (listof file-change?) void?)]
  [test-files-watched (-> test-files-control? (listof complete-path?))]
  [set-test-files-cloud-only! (-> test-files-control? (-> complete-path? boolean?) void?)]))

(lazy-require ["private/files-macos.rkt" (macos-files-backend)]
              ["private/files-windows.rkt" (windows-files-backend)]
              ["private/files-unix.rkt" (unix-files-backend)])

;; ---- data -----------------------------------------------------------------------------------

(define change-kind/c (or/c 'added 'removed 'modified 'rescan))
(define entry-kind/c (or/c 'file 'directory 'unknown))

;; kind: 'added, 'removed or 'modified, or 'rescan when the OS dropped events under path (a
;; queue overflow, or the folder itself was moved): the receiver lists path again. A rename is
;; 'removed for the old path and 'added for the new one. entry says what path is, when the OS told.
(struct file-change (kind path entry) #:transparent
  #:guard (lambda (kind path entry name)
            (unless (change-kind/c kind) (raise-argument-error name "change-kind/c" kind))
            (unless (complete-path? path) (raise-argument-error name "complete-path?" path))
            (unless (entry-kind/c entry) (raise-argument-error name "entry-kind/c" entry))
            (values kind path entry)))

(struct files-backend (name trash! reveal! open-file open-url cloud-only? watch))

(define (make-files-backend #:name name #:trash! trash #:reveal! reveal #:open-file open-f
                            #:open-url open-u #:cloud-only? cloud #:watch watch)
  (files-backend name trash reveal open-f open-u cloud watch))

(define system-backend #f)
(define (system-files-backend)
  ;; chosen once: the OS does not change under a running program
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-files-backend)]
            [(windows) (windows-files-backend)]
            [else (unix-files-backend)])))
  system-backend)

;; #f means the system's backend, loaded on first use, so loading this module loads no OS backend
(define current-files-backend (make-parameter #f))
(define (backend) (or (current-files-backend) (system-files-backend)))
;; The four that act on the person's desktop. On the headless host they raise unless a stand-in is set,
;; so a test that forgot one fails instead of opening a file, a page, a folder or the trash.
;; Watching a folder and cloud-only? show nothing, and still use the system's backend.
;; A test of a real backend asks for it on purpose: (parameterize ([current-files-backend (system-files-backend)]) ...).
;; The check is on each call: the backend is kept after its first use.
(define (desktop-backend who)
  (or (current-files-backend)
      (begin
        (when (equal? (getenv "RALLY_HOST") "headless")
          (raise-arguments-error who
                                 "the headless host opens nothing of its own; set current-files-backend, for a test with make-test-files-backend"))
        (system-files-backend))))

;; ---- the services ---------------------------------------------------------------------------

(define (full p) (path->complete-path (simplify-path (if (string? p) (string->path p) p))))

(define (trash! p)
  (define f (full p))
  (unless (or (file-exists? f) (directory-exists? f) (link-exists? f))
    (raise (exn:fail:filesystem:errno (format "trash!: no such file or directory\n  path: ~a" f)
                                      (current-continuation-marks) '(2 . posix))))
  ((files-backend-trash! (desktop-backend 'trash!)) f)
  (void))

(define (reveal! p) ((files-backend-reveal! (desktop-backend 'reveal!)) (full p)) (void))

;; The system would run a program or a script as gladly as show a document, mostly without a word, so neither goes
;; to a backend, a test's included.
(define (runs-when-opened? p) (system:runs-when-opened? (full p)))
(define (open-file p)
  (define f (full p))
  (when (runs-when-opened? f)
    (raise-arguments-error 'open-file "opening this file would run it" "path" f))
  ((files-backend-open-file (desktop-backend 'open-file)) f)
  (void))
;; A url with no scheme is a path to `open` and to ShellExecute, and a file: one is a file.
(define (open-url u)
  (unless (regexp-match? #px"^[a-zA-Z][a-zA-Z0-9+.-]+:" u)       ; one letter is a disk of Windows
    (raise-argument-error 'open-url "a url with its scheme" u))
  (if (regexp-match? #rx"^(?i:file):" u)
      (open-file (file-of u))
      ((files-backend-open-url (desktop-backend 'open-url)) u))
  (void))
(define (file-of u)
  (define parsed (with-handlers ([exn:fail? (lambda (_) #f)]) (string->url u)))
  (unless (and parsed (member (url-host parsed) '(#f "" "localhost")))
    (raise-argument-error 'open-url "a file: url of this computer" u))
  (define p (url->path parsed))
  (when (on-another-computer? (path->bytes p)) (raise-argument-error 'open-url "a file: url of this computer" u))
  p)
;; Windows signs in to the computer that such a path names, with the person's own name and a proof of the password.
(define (on-another-computer? p)
  (and (regexp-match? #rx#"^[\\/][\\/]" p) (not (regexp-match? #rx#"^[\\][\\][?][\\][a-zA-Z]:" p))))
(define (cloud-only? p) (and ((files-backend-cloud-only? (backend)) (full p)) #t))

;; ---- folding a batch ------------------------------------------------------------------------

;; One change per path, in path order, 'rescan first. Folding a path's kinds in arrival order:
;; added then removed is nothing; removed then added is modified; added then modified stays added;
;; anything then removed is removed.
(define (fold-changes changes)
  (define-values (order by-path)
    (for/fold ([order '()] [by-path (hash)]) ([c (in-list changes)])
      (define key (file-change-path c))
      (define prev (hash-ref by-path key #f))
      (values (if (hash-has-key? by-path key) order (cons key order))
              (hash-set by-path key (combine prev c)))))
  (define folded (filter-map (lambda (k) (hash-ref by-path k)) order))
  (define (rank c) (if (eq? (file-change-kind c) 'rescan) 0 1))
  (sort folded (lambda (a b)
                 (or (< (rank a) (rank b))
                     (and (= (rank a) (rank b))
                          (string<? (path->string (file-change-path a))
                                    (path->string (file-change-path b))))))))

(define (combine prev c)
  (define (entry) (if (and prev (eq? (file-change-entry c) 'unknown)) (file-change-entry prev) (file-change-entry c)))
  (define (as kind) (file-change kind (file-change-path c) (entry)))
  (match* ((and prev (file-change-kind prev)) (file-change-kind c))
    [(#f _) c]
    [('rescan _) prev]
    [(_ 'rescan) c]
    [('added 'removed) #f]
    [('added _) (as 'added)]
    [('removed 'added) (as 'modified)]
    [('removed _) (as 'removed)]
    [('modified k) (as k)]))

;; ---- watching -------------------------------------------------------------------------------

(struct folder-watch (root custodian stop [live? #:mutable]))

(define live-count 0)
(define count-lock (make-semaphore 1))
(define (adjust-count! d) (call-with-semaphore count-lock (lambda () (set! live-count (+ live-count d)))))
(define (live-watch-count) live-count)

(define (watch-folder root on-change #:debounce [debounce 0.1] #:max-delay [max-delay 1.0])
  (define dir (full root))
  (unless (directory-exists? dir)
    (raise-arguments-error 'watch-folder "not a directory" "root" dir))
  (define cust (make-custodian))
  (parameterize ([current-custodian cust])
    (define collector
      (thread (lambda () (collect-loop dir on-change debounce max-delay))))
    (define deliver! (lambda (changes) (unless (null? changes) (thread-send collector changes #f))))
    (define stop
      (with-handlers ([(lambda (e) #t) (lambda (e) (custodian-shutdown-all cust) (raise e))])
        ((files-backend-watch (backend)) dir deliver!)))
    (adjust-count! 1)
    (folder-watch dir cust stop #t)))

(define (stop-watch! w)
  (when (folder-watch-live? w)
    (set-folder-watch-live?! w #f)
    (adjust-count! -1)
    (with-handlers ([exn:fail? (lambda (e) (log-error "rally/platform: stopping a watch: ~a" (exn-message e)))])
      ((folder-watch-stop w)))
    (custodian-shutdown-all (folder-watch-custodian w))))

;; Waits for a first change, then for the folder to be quiet; delivers the folded batch.
(define (collect-loop dir on-change debounce max-delay)
  (let loop ()
    (define first-batch (thread-receive))
    (define deadline (+ (current-inexact-milliseconds) (* 1000 max-delay)))
    (define batch
      (let gather ([acc (reverse first-batch)])
        (define left (/ (- deadline (current-inexact-milliseconds)) 1000))
        (define more (and (> left 0) (sync/timeout (min debounce left) (thread-receive-evt))))
        (if more
            (gather (append (reverse (thread-receive)) acc))
            (reverse acc))))
    (define folded (fold-changes batch))
    (unless (null? folded)
      (with-handlers ([exn:fail? (lambda (e)
                                   (log-error "rally/platform: a watch's on-change for ~a failed: ~a"
                                              dir (exn-message e)))])
        (on-change folded)))
    (loop)))

;; ---- the test backend -----------------------------------------------------------------------

(struct test-files-control ([calls #:mutable] [watches #:mutable] [cloud #:mutable]))

(define (make-test-files-backend)
  (define ctl (test-files-control '() (hash) (lambda (p) #f)))
  (define (record! name . args)
    (set-test-files-control-calls! ctl (cons (cons name args) (test-files-control-calls ctl))))
  (values
   (make-files-backend
    #:name 'test
    #:trash! (lambda (p) (record! 'trash! p))
    #:reveal! (lambda (p) (record! 'reveal! p))
    #:open-file (lambda (p) (record! 'open-file p))
    #:open-url (lambda (u) (record! 'open-url u))
    #:cloud-only? (lambda (p) (record! 'cloud-only? p) ((test-files-control-cloud ctl) p))
    #:watch (lambda (dir deliver!)
              (record! 'watch dir)
              (set-test-files-control-watches! ctl (hash-set (test-files-control-watches ctl) dir deliver!))
              (lambda ()
                (record! 'unwatch dir)
                (set-test-files-control-watches! ctl (hash-remove (test-files-control-watches ctl) dir)))))
   ctl))

(define (test-files-calls ctl) (reverse (test-files-control-calls ctl)))
(define (test-files-watched ctl) (hash-keys (test-files-control-watches ctl)))
(define (set-test-files-cloud-only! ctl f) (set-test-files-control-cloud! ctl f))
(define (test-files-emit! ctl root changes)
  (define deliver! (hash-ref (test-files-control-watches ctl) (full root)
                             (lambda () (raise-arguments-error 'test-files-emit! "no watch on this folder"
                                                               "root" root))))
  (deliver! changes))

(module+ test
  (require rackunit)
  ;; complete on every OS: "/a" is not complete on Windows
  (define root (find-system-path 'temp-dir))
  (define (c k p [e 'file]) (file-change k (build-path root (substring p 1)) e))
  (check-equal? (fold-changes (list (c 'added "/a") (c 'modified "/a"))) (list (c 'added "/a")))
  (check-equal? (fold-changes (list (c 'added "/a") (c 'removed "/a"))) '())
  (check-equal? (fold-changes (list (c 'removed "/a") (c 'added "/a"))) (list (c 'modified "/a")))
  (check-equal? (fold-changes (list (c 'modified "/b") (c 'rescan "/z" 'directory) (c 'added "/a")))
                (list (c 'rescan "/z" 'directory) (c 'added "/a") (c 'modified "/b")))
  (check-equal? (fold-changes (list (c 'added "/a" 'directory) (c 'modified "/a" 'unknown)))
                (list (c 'added "/a" 'directory))))
