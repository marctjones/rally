#lang racket/base
;; The files backend for macOS.
;; - trash!: NSFileManager trashItemAtURL:resultingItemURL:error: (the Finder's Put Back works).
;; - reveal!, open-file, open-url: /usr/bin/open (-R to reveal), which LaunchServices answers.
;; - cloud-only?: the SF_DATALESS file flag, set on iCloud Drive and File Provider placeholders.
;; - watching: FSEvents with per-file events on a dispatch queue: one stream for the whole tree,
;;   no descriptor per directory. Its callback runs on a dispatch thread; it only copies the event
;;   out into an OS async channel, which a Racket thread reads. The stream is stopped from an OS
;;   thread, because stopping waits for a callback in flight, which needs Racket's thread free.
(require racket/list
         ffi/unsafe (only-in "system-library.rkt" define-abi-fact c-type) "system-objc.rkt" ffi/unsafe/os-thread ffi/unsafe/os-async-channel
         "../files.rkt" "spawn.rkt")
(provide macos-files-backend)

(define (macos-files-backend)
  (make-files-backend #:name 'macos
                      #:trash! trash-item!
                      #:reveal! (lambda (p) (open! (list "-R" (path->string p))))
                      #:open-file (lambda (p) (open! (list (path->string p))))
                      #:open-url (lambda (u) (open! (list u)))
                      #:cloud-only? dataless?
                      #:watch fsevents-watch))

(define (open! args)
  (define code (run-program "/usr/bin/open" args))
  (unless (zero? code)
    (raise (exn:fail (format "open: /usr/bin/open ~s failed with exit code ~a" args code)
                     (current-continuation-marks)))))

;; ---- trash ----------------------------------------------------------------------------------

(define foundation (ffi-lib "/System/Library/Frameworks/Foundation.framework/Foundation" #:fail (lambda () #f)))
(import-class NSFileManager NSURL)

(define (trash-item! p)
  (define problem      ; a string, or #f
    (with-autorelease  ; atomic: see spelling-macos.rkt
      (define url (tell NSURL fileURLWithPath: #:type _NSString (path->string p)))
      (define err (malloc _pointer 'raw))
      (ptr-set! err _pointer #f)
      (define ok? (tell #:type _BOOL (tell NSFileManager defaultManager)
                        trashItemAtURL: #:type _id url resultingItemURL: #:type _pointer #f
                        error: #:type _pointer err))
      (define e (ptr-ref err _pointer))
      (free err)
      (cond [ok? #f]
            [e (tell #:type _NSString (cast e _pointer _id) localizedDescription)]
            [else "unknown error"])))
  (when problem
    (raise (exn:fail:filesystem (format "trash!: ~a\n  path: ~a" problem p) (current-continuation-marks)))))

;; ---- cloud placeholders ---------------------------------------------------------------------

;; struct stat (64-bit inodes)
(define-abi-fact stat-size 144 #:c "sizeof(struct stat)")
(define-abi-fact flags-offset 116 #:c "offsetof(struct stat, st_flags)")
(define SF_DATALESS #x40000000)
(define lstat
  (get-ffi-obj (if (eq? (system-type 'arch) 'x86_64) "lstat$INODE64" "lstat") #f
               (_fun #:save-errno 'posix _path _pointer -> _int)
               (lambda () #f)))

(define (dataless? p)
  (define buf (malloc stat-size 'atomic-interior))
  (and lstat
       (zero? (lstat p buf))
       (not (zero? (bitwise-and (ptr-ref buf _uint32 'abs flags-offset) SF_DATALESS)))))

;; ---- FSEvents -------------------------------------------------------------------------------

(define core-services (ffi-lib "/System/Library/Frameworks/CoreServices.framework/CoreServices" #:fail (lambda () #f)))
(define cf (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation" #:fail (lambda () #f)))
(define-syntax-rule (define-c name lib type)
  (define name (get-ffi-obj (symbol->string 'name) lib type (lambda () #f))))

(define kCFStringEncodingUTF8 #x08000100)
(define-c CFStringCreateWithCString cf (_fun _pointer _bytes/nul-terminated _uint32 -> _pointer))
(define-c CFArrayCreate cf (_fun _pointer _pointer _long _pointer -> _pointer))
(define-c CFRelease cf (_fun _pointer -> _void))
(define kCFTypeArrayCallBacks (and cf (ffi-obj-ref "kCFTypeArrayCallBacks" cf (lambda () #f))))

(define-c dispatch_queue_create #f (_fun _bytes/nul-terminated _pointer -> _pointer))
(define-c dispatch_release #f (_fun _pointer -> _void))
(define-c realpath #f (_fun _path _pointer -> _pointer))

(define callback-type
  (c-type "FSEventStreamCallback"
          (_fun #:async-apply (lambda (thunk) (thunk))
                _pointer _pointer _size _pointer _pointer _pointer -> _void)))
(define-c FSEventStreamCreate core-services
  (_fun _pointer _fpointer _pointer _pointer _uint64 _double _uint32 -> _pointer))
(define-c FSEventStreamSetDispatchQueue core-services (_fun _pointer _pointer -> _void))
(define-c FSEventStreamStart core-services (_fun _pointer -> _stdbool))
(define-c FSEventStreamStop core-services (_fun #:blocking? #t _pointer -> _void))
(define-c FSEventStreamInvalidate core-services (_fun #:blocking? #t _pointer -> _void))
(define-c FSEventStreamRelease core-services (_fun #:blocking? #t _pointer -> _void))

(define kFSEventStreamEventIdSinceNow #xFFFFFFFFFFFFFFFF)
(define kFSEventStreamCreateFlagNoDefer #x2)
(define kFSEventStreamCreateFlagWatchRoot #x4)
(define kFSEventStreamCreateFlagFileEvents #x10)
(define MustScanSubDirs #x1) (define UserDropped #x2) (define KernelDropped #x4) (define RootChanged #x20)
(define ItemCreated #x100) (define ItemRemoved #x200) (define ItemInodeMetaMod #x400)
(define ItemRenamed #x800) (define ItemModified #x1000) (define ItemIsDir #x20000)

;; The canonical spelling FSEvents reports (/private/var for /var).
(define (canonical p)
  (define r (and realpath (realpath p #f)))
  (cond
    [r (begin0 (bytes->path (cast r _pointer _bytes)) (free r))]
    [else p]))

;; The callbacks of live streams: FSEvents holds only a C pointer, so Racket must keep each one
;; reachable until its stream is released.
(define live-callbacks (make-hasheq))

(define (fsevents-watch root deliver!)
  (unless (and core-services cf)
    (raise (exn:fail:unsupported "watch-folder: FSEvents is not available" (current-continuation-marks))))
  (define real-root (canonical root))
  (define real-prefix (path->bytes real-root))
  (define root-bytes (path->bytes root))
  (define (as-given b)
    ;; map /private/var/... back to the spelling the caller used
    (define n (bytes-length real-prefix))
    (bytes->path
     (if (and (>= (bytes-length b) n) (equal? (subbytes b 0 n) real-prefix))
         (bytes-append root-bytes (subbytes b n))
         b)))
  (define ch (make-os-async-channel))
  (define callback
    (function-ptr
     (lambda (stream info n paths flags ids)
       ;; on a dispatch thread, by way of Racket's: copy the events out, nothing more
       (os-async-channel-put
        ch
        (for/list ([i (in-range n)])
          (cons (cast (ptr-ref paths _pointer i) _pointer _bytes)
                (ptr-ref flags _uint32 i)))))
     callback-type))
  ;; #f for a name that is not UTF-8
  (define cf-path (CFStringCreateWithCString #f (path->bytes real-root) kCFStringEncodingUTF8))
  (unless cf-path
    (raise (exn:fail:filesystem (format "watch-folder: FSEvents takes no such name: ~a" root) (current-continuation-marks))))
  (hash-set! live-callbacks callback #t)
  (define values-ptr (malloc _pointer 'raw))
  (ptr-set! values-ptr _pointer cf-path)
  (define paths (CFArrayCreate #f values-ptr 1 kCFTypeArrayCallBacks))
  (free values-ptr)
  (define stream
    (FSEventStreamCreate #f callback #f paths kFSEventStreamEventIdSinceNow 0.03
                         (bitwise-ior kFSEventStreamCreateFlagNoDefer kFSEventStreamCreateFlagWatchRoot
                                      kFSEventStreamCreateFlagFileEvents)))
  (CFRelease paths)
  (CFRelease cf-path)
  (define queue (dispatch_queue_create #"org.racket-lang.rally.platform.watch" #f))
  (FSEventStreamSetDispatchQueue stream queue)
  (unless (FSEventStreamStart stream)
    (FSEventStreamInvalidate stream)
    (FSEventStreamRelease stream)
    (dispatch_release queue)
    (raise (exn:fail:filesystem (format "watch-folder: FSEvents could not watch ~a" root)
                                (current-continuation-marks))))
  ;; FSEvents' item flags are sticky: once a file is created, later events for it within the
  ;; coalescing window still carry ItemCreated (and a rewrite can arrive as Created|Modified). So
  ;; the kind comes from what this watch already reported, not from the flags alone: a path seen
  ;; to exist is 'modified when it changes again, and 'added only the first time.
  (define known (make-hash))                ; paths this watch reported as existing
  (define (change-of b flags)
    (define path (as-given b))
    (define (has? bit) (not (zero? (bitwise-and flags bit))))
    (define entry (if (has? ItemIsDir) 'directory 'file))
    (define exists? (or (file-exists? path) (directory-exists? path) (link-exists? path)))
    (cond
      [(or (has? MustScanSubDirs) (has? UserDropped) (has? KernelDropped))
       (file-change 'rescan (if (has? MustScanSubDirs) path root) 'directory)]
      [(has? RootChanged) (file-change 'rescan root 'directory)]
      [(not exists?)
       (hash-remove! known path)
       (and (or (has? ItemRemoved) (has? ItemRenamed) (has? ItemCreated)) (file-change 'removed path entry))]
      [(hash-ref known path #f)
       (and (not (has? ItemIsDir))
            (or (has? ItemModified) (has? ItemInodeMetaMod) (has? ItemCreated) (has? ItemRenamed))
            (file-change 'modified path 'file))]
      [(or (has? ItemCreated) (has? ItemRenamed))
       (hash-set! known path #t)
       (file-change 'added path entry)]
      [(and (not (has? ItemIsDir)) (or (has? ItemModified) (has? ItemInodeMetaMod)))
       (hash-set! known path #t)
       (file-change 'modified path 'file)]
      [else #f]))
  (define reader
    (thread (lambda ()
              (let loop ()
                (define events (sync ch))
                (deliver! (filter-map (lambda (e) (change-of (car e) (cdr e))) events))
                (loop)))))
  (lambda ()
    (kill-thread reader)
    ;; stopping waits for a callback in flight, and that callback waits for Racket's OS thread:
    ;; stop from another OS thread so Racket's stays free to run it
    (define done (make-os-async-channel))
    (call-in-os-thread
     (lambda ()
       (FSEventStreamStop stream)
       (FSEventStreamInvalidate stream)
       (FSEventStreamRelease stream)
       (os-async-channel-put done #t)))
    (sync done)
    (dispatch_release queue)
    (hash-remove! live-callbacks callback)))
