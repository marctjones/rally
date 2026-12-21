#lang racket/base
;; The files backend for Linux and the BSDs: freedesktop.org conventions, written in Racket.
;; - trash!: the FreeDesktop.org Trash specification 1.0, natively (no gio): the home trash, or the
;;   trash at the top of the file's own mount ($topdir/.Trash/$uid or $topdir/.Trash-$uid).
;; - reveal!: org.freedesktop.FileManager1.ShowItems over D-Bus (through gdbus or dbus-send), and
;;   the folder opened when no file manager answers it.
;; - open-file, open-url: xdg-open.
;; - cloud-only?: always #f; Linux has no system placeholder files.
;; - watching: inotify, one descriptor for the whole tree (a watch per directory, no descriptor
;;   each), read through a Racket port so a waiting watch blocks no other thread.
(require (rename-in racket/contract/base [-> c->]) racket/file racket/list racket/path
         ffi/unsafe ffi/unsafe/port
         "../files.rkt" "spawn.rkt" "file-url.rkt")
(provide (contract-out [unix-files-backend (c-> files-backend?)]
                       [trash-directory-for (c-> complete-path? path?)]
                       [inotify-watch (c-> complete-path? (c-> (listof file-change?) any) (c-> any))]))

(define (unix-files-backend)
  (make-files-backend #:name 'unix
                      #:trash! trash-file!
                      #:reveal! reveal-file!
                      #:open-file (lambda (p) (xdg-open (path->string p)))
                      #:open-url xdg-open
                      #:cloud-only? (lambda (p) #f)
                      #:watch inotify-watch))

;; ---- trash ----------------------------------------------------------------------------------

(define getuid (get-ffi-obj "getuid" #f (_fun -> _uint32) (lambda () (lambda () 0))))

(define (xdg-data-home)
  (define v (getenv "XDG_DATA_HOME"))
  (if (and v (absolute-path? v)) (string->path v) (build-path (find-system-path 'home-dir) ".local" "share")))

(define (device-of p) (hash-ref (file-or-directory-stat p #t) 'device-id))

;; The mount point holding p: the highest ancestor on p's device.
(define (top-directory p)
  (define dev (device-of p))
  (let loop ([dir p])
    (define-values (base name must-be-dir?) (split-path dir))
    (if (and (path? base) (= (device-of base) dev)) (loop base) dir)))

;; Where p goes: the home trash if it is on the home trash's device, else its mount's trash.
(define (trash-directory-for p)
  (define home-trash (build-path (xdg-data-home) "Trash"))
  (define home-dev (device-of (let loop ([d home-trash]) (if (directory-exists? d) d (loop (simplify-path (build-path d 'up)))))))
  (define-values (parent name must-be-dir?) (split-path p))
  (cond
    [(= (device-of parent) home-dev) home-trash]
    [else
     (define top (top-directory parent))
     (define shared (build-path top ".Trash"))
     (define uid (number->string (getuid)))
     ;; $topdir/.Trash is used only if it is a real directory with the sticky bit (spec, "(1)")
     (if (and (directory-exists? shared) (not (link-exists? shared))
              (bitwise-bit-set? (file-or-directory-permissions shared 'bits) 9))
         (build-path shared uid)
         (build-path top (string-append ".Trash-" uid)))]))

(define (deletion-date)
  (define d (seconds->date (current-seconds) #t))
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (format "~a-~a-~aT~a:~a:~a" (date-year d) (two (date-month d)) (two (date-day d))
          (two (date-hour d)) (two (date-minute d)) (two (date-second d))))

(define (trash-file! p)
  (define trash (trash-directory-for p))
  (define home? (equal? trash (build-path (xdg-data-home) "Trash")))
  (define files (build-path trash "files"))
  (define info (build-path trash "info"))
  (for ([d (list trash files info)])
    (unless (directory-exists? d)
      (make-directory d #o700)))
  (define-values (parent name must-be-dir?) (split-path p))
  ;; the path recorded: absolute in the home trash, relative to the mount's top elsewhere
  (define recorded
    (if home? p (find-relative-path (top-directory parent) p)))
  (define base (path->string name))
  ;; claim a name by creating its .trashinfo exclusively, so two programs never pick the same one
  (define-values (trashed-name info-file)
    (let loop ([n 1])
      (define candidate (if (= n 1) base (format "~a.~a" base n)))
      (define f (build-path info (string-append candidate ".trashinfo")))
      (define created?
        (with-handlers ([exn:fail:filesystem:exists? (lambda (e) #f)])
          (call-with-output-file f #:exists 'error
            (lambda (o)
              (fprintf o "[Trash Info]\nPath=~a\nDeletionDate=~a\n"
                       (percent-encode-path recorded) (deletion-date))))
          #t))
      (if (and created? (not (or (file-exists? (build-path files candidate))
                                 (directory-exists? (build-path files candidate))
                                 (link-exists? (build-path files candidate)))))
          (values candidate f)
          (begin (when created? (delete-file f)) (loop (add1 n))))))
  (with-handlers ([exn:fail? (lambda (e) (delete-file info-file) (raise e))])
    (rename-file-or-directory p (build-path files trashed-name))))

;; ---- reveal and open ------------------------------------------------------------------------

(define (xdg-open target)
  (define exe (find-program "xdg-open" '("/usr/bin/xdg-open" "/usr/local/bin/xdg-open")))
  (unless exe (raise (exn:fail:unsupported "open: xdg-open was not found" (current-continuation-marks))))
  (start-program exe (list target)))

(define (reveal-file! p)
  (define uri (path->file-url p))
  (define gdbus (find-program "gdbus" '("/usr/bin/gdbus")))
  (define dbus-send (find-program "dbus-send" '("/usr/bin/dbus-send")))
  (define shown?
    (cond
      [gdbus (zero? (run-program gdbus (list "call" "--session" "--timeout" "5"
                                             "--dest" "org.freedesktop.FileManager1"
                                             "--object-path" "/org/freedesktop/FileManager1"
                                             "--method" "org.freedesktop.FileManager1.ShowItems"
                                             (format "['~a']" uri) "")))]
      [dbus-send (zero? (run-program dbus-send (list "--session" "--print-reply" "--reply-timeout=5000"
                                                     "--dest=org.freedesktop.FileManager1"
                                                     "/org/freedesktop/FileManager1"
                                                     "org.freedesktop.FileManager1.ShowItems"
                                                     (string-append "array:string:" uri) "string:")))]
      [else #f]))
  ;; no file manager implements ShowItems: open the folder that holds it
  (unless shown?
    (define-values (parent name must-be-dir?) (split-path p))
    (xdg-open (path->string parent))))

;; ---- inotify --------------------------------------------------------------------------------

(define IN_MODIFY #x2) (define IN_ATTRIB #x4) (define IN_CLOSE_WRITE #x8)
(define IN_MOVED_FROM #x40) (define IN_MOVED_TO #x80) (define IN_CREATE #x100) (define IN_DELETE #x200)
(define IN_DELETE_SELF #x400) (define IN_MOVE_SELF #x800) (define IN_Q_OVERFLOW #x4000)
(define IN_IGNORED #x8000) (define IN_ONLYDIR #x01000000) (define IN_DONT_FOLLOW #x02000000)
(define IN_EXCL_UNLINK #x04000000) (define IN_ISDIR #x40000000)
(define IN_NONBLOCK #o4000) (define IN_CLOEXEC #o2000000)
(define watch-mask
  (bitwise-ior IN_MODIFY IN_ATTRIB IN_CLOSE_WRITE IN_MOVED_FROM IN_MOVED_TO IN_CREATE IN_DELETE
               IN_DELETE_SELF IN_MOVE_SELF IN_ONLYDIR IN_DONT_FOLLOW IN_EXCL_UNLINK))

(define-values (inotify-init1 inotify-add-watch inotify-rm-watch)
  (if (eq? (system-type 'os*) 'linux)
      (values (get-ffi-obj "inotify_init1" #f (_fun #:save-errno 'posix _int -> _int))
              (get-ffi-obj "inotify_add_watch" #f (_fun #:save-errno 'posix _int _path _uint32 -> _int))
              (get-ffi-obj "inotify_rm_watch" #f (_fun _int _int -> _int)))
      (values #f #f #f)))

;; Arms a watch on root and every directory below it before returning. deliver! gets raw changes
;; from a thread of the current custodian; the returned thunk stops the watch.
(define (inotify-watch root deliver!)
  (unless inotify-init1
    (raise (exn:fail:unsupported "watch-folder: inotify is not available on this system"
                                 (current-continuation-marks))))
  (define fd (inotify-init1 (bitwise-ior IN_NONBLOCK IN_CLOEXEC)))
  (when (< fd 0)
    (raise (exn:fail:filesystem:errno (format "watch-folder: inotify_init1 failed (errno ~a)" (saved-errno))
                                      (current-continuation-marks) (cons (saved-errno) 'posix))))
  (define in (unsafe-file-descriptor->port fd 'inotify '(read)))
  (define dirs (make-hasheqv))          ; watch descriptor -> directory path
  ;; watches dir and the directories below it; returns the paths found (for 'added after a move-in)
  (define (add-tree! dir)
    (define wd (inotify-add-watch fd dir watch-mask))
    (cond
      [(< wd 0)
       (log-warning "rally/platform: inotify cannot watch ~a (errno ~a)" dir (saved-errno))
       '()]
      [else
       (hash-set! dirs wd dir)
       (define entries (with-handlers ([exn:fail:filesystem? (lambda (e) '())]) (directory-list dir #:build? #t)))
       (append* entries
                (for/list ([e (in-list entries)]
                           #:when (and (directory-exists? e) (not (link-exists? e))))
                  (add-tree! e)))]))
  (define (forget-tree! dir)
    (define prefix (path->bytes (path->directory-path dir)))
    (for ([pr (in-list (hash->list dirs))] #:do [(define wd (car pr)) (define d (cdr pr))]
          #:when (or (equal? d dir)
                     (let ([b (path->bytes d)])
                       (and (> (bytes-length b) (bytes-length prefix))
                            (equal? (subbytes b 0 (bytes-length prefix)) prefix)))))
      (inotify-rm-watch fd wd)
      (hash-remove! dirs wd)))
  (add-tree! root)
  (define (entry-of path dir?)
    (cond [dir? 'directory] [else 'file]))
  (define (changes-of buf n)
    (let loop ([i 0] [acc '()])
      (cond
        [(>= i n) (reverse acc)]
        [else
         (define (u32 k) (integer-bytes->integer buf #f (system-big-endian?) (+ i k) (+ i k 4)))
         (define wd (integer-bytes->integer buf #t (system-big-endian?) i (+ i 4)))
         (define mask (u32 4))
         (define len (u32 12))
         (define raw-name (subbytes buf (+ i 16) (+ i 16 len)))
         (define name (let ([z (for/first ([k (in-naturals)] [b (in-bytes raw-name)] #:when (zero? b)) k)])
                        (if z (subbytes raw-name 0 z) raw-name)))
         (define dir (hash-ref dirs wd #f))
         (define path (and dir (positive? (bytes-length name)) (build-path dir (bytes->path name))))
         (define dir? (bitwise-bit-set? mask 30))
         (define (has? bit) (not (zero? (bitwise-and mask bit))))
         (define new
           (cond
             [(has? IN_Q_OVERFLOW) (list (file-change 'rescan root 'directory))]
             [(has? IN_IGNORED) (hash-remove! dirs wd) '()]
             [(not dir) '()]
             [(and (or (has? IN_DELETE_SELF) (has? IN_MOVE_SELF)) (equal? dir root))
              (list (file-change 'rescan root 'directory))]
             [(not path) '()]
             [(or (has? IN_CREATE) (has? IN_MOVED_TO))
              (cons (file-change 'added path (entry-of path dir?))
                    (if dir?
                        (for/list ([p (in-list (add-tree! path))])
                          (file-change 'added p (if (directory-exists? p) 'directory 'file)))
                        '()))]
             [(or (has? IN_DELETE) (has? IN_MOVED_FROM))
              ;; a directory moved elsewhere keeps its watches: drop them, or they report old paths
              (when (and dir? (has? IN_MOVED_FROM)) (forget-tree! path))
              (list (file-change 'removed path (entry-of path dir?)))]
             [(and (not dir?) (or (has? IN_MODIFY) (has? IN_CLOSE_WRITE) (has? IN_ATTRIB)))
              (list (file-change 'modified path 'file))]
             [else '()]))
         (loop (+ i 16 len) (append (reverse new) acc))])))
  (define reader
    (thread
     (lambda ()
       (define buf (make-bytes 65536))
       (let loop ()
         (define n (read-bytes-avail! buf in))
         (unless (eof-object? n)
           (deliver! (changes-of buf n))
           (loop))))))
  (lambda ()
    (kill-thread reader)
    (close-input-port in)))
