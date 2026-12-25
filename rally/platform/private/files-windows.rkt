#lang racket/base
;; The files backend for Windows.
;; - trash!: SHFileOperationW with FOF_ALLOWUNDO, which moves to the Recycle Bin.
;; - reveal!: SHOpenFolderAndSelectItems, an Explorer window with the item selected.
;; - open-file, open-url: ShellExecuteW with the "open" verb.
;; - cloud-only?: the recall-on-access attributes OneDrive and other cloud files set on placeholders.
;; - watching: ReadDirectoryChangesW over the whole tree (one handle, subtree on), overlapped. Its
;;   first read is queued before watch returns, so nothing made after it is missed. An OS thread
;;   waits for each result, copies the buffer and queues the next read; a Racket thread decodes.
(require (rename-in racket/contract/base [-> c->]) racket/list
         ffi/unsafe ffi/unsafe/os-thread ffi/unsafe/os-async-channel
         "../files.rkt" "utf16.rkt")
(provide (contract-out [windows-files-backend (c-> files-backend?)]))

(define (windows-files-backend)
  (make-files-backend #:name 'windows
                      #:trash! recycle!
                      #:reveal! select-in-explorer!
                      #:open-file (lambda (p) (shell-open! (path->string p)))
                      #:open-url shell-open!
                      #:cloud-only? placeholder?
                      #:watch directory-changes-watch))

(define windows? (eq? (system-type) 'windows))
(define kernel32 (and windows? (ffi-lib "kernel32.dll")))
(define shell32 (and windows? (ffi-lib "shell32.dll")))
(define ole32 (and windows? (ffi-lib "ole32.dll")))
(define-syntax-rule (define-win name lib type)
  (define name (and lib (get-ffi-obj (symbol->string 'name) lib type (lambda () #f)))))
(define _HANDLE _intptr)
(define INVALID_HANDLE_VALUE -1)


(define (win-error who what code)
  (raise (exn:fail:filesystem (format "~a: ~a failed (Windows error ~a)" who what code)
                              (current-continuation-marks))))

;; ---- trash ----------------------------------------------------------------------------------

(define FO_DELETE 3)
(define FOF_SILENT #x4) (define FOF_NOCONFIRMATION #x10) (define FOF_ALLOWUNDO #x40)
(define FOF_NOERRORUI #x400)
;; The shell hands out window messages while it works, and a window's procedure may collect: nothing given to it may move (rally #113).
(define-cstruct _SHFILEOPSTRUCTW
  ([hwnd _pointer] [wFunc _uint] [pFrom _pointer] [pTo _pointer] [fFlags _uint16]
   [fAnyOperationsAborted _int] [hNameMappings _pointer] [lpszProgressTitle _pointer])
  #:malloc-mode 'atomic-interior)
(define-win SHFileOperationW shell32 (_fun _SHFILEOPSTRUCTW-pointer -> _int))

(define (recycle! p)
  ;; pFrom is a list of names, each NUL-terminated, ended by an empty one
  (define from (utf16-pointer (path->string p) #:extra-nul? #t))
  (define op (make-SHFILEOPSTRUCTW #f FO_DELETE from #f
                                   (bitwise-ior FOF_ALLOWUNDO FOF_NOCONFIRMATION FOF_SILENT FOF_NOERRORUI)
                                   0 #f #f))
  (define r (SHFileOperationW op))
  (free from)
  (unless (and (zero? r) (zero? (SHFILEOPSTRUCTW-fAnyOperationsAborted op)))
    (win-error 'trash! (format "SHFileOperationW on ~a" p) r)))

;; ---- reveal and open ------------------------------------------------------------------------

(define-win CoInitializeEx ole32 (_fun _pointer _uint32 -> _int32))
(define-win ILCreateFromPathW shell32 (_fun #:save-errno 'windows _pointer -> _pointer))
(define-win ILFree shell32 (_fun _pointer -> _void))
(define-win SHOpenFolderAndSelectItems shell32 (_fun _pointer _uint _pointer _uint32 -> _int32))
(define-win ShellExecuteW shell32
  (_fun _pointer _pointer _pointer _pointer _pointer _int -> _intptr))
(define COINIT_APARTMENTTHREADED #x2)
(define SW_SHOWNORMAL 1)

(define (call-with-wide s proc)
  (define p (utf16-pointer s))
  (begin0 (proc p) (free p)))
(define (select-in-explorer! p)
  (CoInitializeEx #f COINIT_APARTMENTTHREADED)   ; S_FALSE when already initialised: fine
  (define pidl (call-with-wide (path->string p) ILCreateFromPathW))
  (unless pidl (win-error 'reveal! (format "ILCreateFromPathW on ~a" p) (saved-errno)))
  (define hr (SHOpenFolderAndSelectItems pidl 0 #f 0))
  (ILFree pidl)
  (unless (zero? hr) (win-error 'reveal! "SHOpenFolderAndSelectItems" hr)))

(define (shell-open! target)
  (define r (call-with-wide "open" (lambda (verb) (call-with-wide target (lambda (t) (ShellExecuteW #f verb t #f #f SW_SHOWNORMAL))))))
  ;; ShellExecute returns a value above 32 on success
  (unless (> r 32) (win-error 'open (format "ShellExecuteW on ~a" target) r)))

;; ---- cloud placeholders ---------------------------------------------------------------------

(define-win GetFileAttributesW kernel32 (_fun _string/utf-16 -> _uint32))
(define FILE_ATTRIBUTE_OFFLINE #x1000)
(define FILE_ATTRIBUTE_RECALL_ON_OPEN #x40000)
(define FILE_ATTRIBUTE_RECALL_ON_DATA_ACCESS #x400000)
(define INVALID_FILE_ATTRIBUTES #xFFFFFFFF)

(define (placeholder? p)
  (define a (GetFileAttributesW (path->string p)))
  (and (not (= a INVALID_FILE_ATTRIBUTES))
       (not (zero? (bitwise-and a (bitwise-ior FILE_ATTRIBUTE_OFFLINE FILE_ATTRIBUTE_RECALL_ON_OPEN
                                               FILE_ATTRIBUTE_RECALL_ON_DATA_ACCESS))))))

;; ---- ReadDirectoryChangesW ------------------------------------------------------------------

(define-win CreateFileW kernel32
  (_fun #:save-errno 'windows _string/utf-16 _uint32 _uint32 _pointer _uint32 _uint32 _pointer -> _HANDLE))
(define-win CreateEventW kernel32 (_fun _pointer _int _int _pointer -> _HANDLE))
(define-win ResetEvent kernel32 (_fun _HANDLE -> _int))
(define-win CloseHandle kernel32 (_fun _HANDLE -> _int))
(define-win CancelIoEx kernel32 (_fun _HANDLE _pointer -> _int))
(define-win ReadDirectoryChangesW kernel32
  (_fun #:save-errno 'windows _HANDLE _pointer _uint32 _int _uint32 _pointer _pointer _pointer -> _int))
(define-win GetOverlappedResult kernel32
  (_fun #:blocking? #t _HANDLE _pointer _pointer _int -> _int))

(define FILE_LIST_DIRECTORY 1)
(define FILE_SHARE_ALL 7)                 ; read, write, delete
(define OPEN_EXISTING 3)
(define FILE_FLAG_BACKUP_SEMANTICS #x02000000)
(define FILE_FLAG_OVERLAPPED #x40000000)
(define notify-filter #x5B)               ; file name, dir name, size, last write, creation
(define buffer-size 65536)                ; the most a network share accepts
(define overlapped-size 32)               ; OVERLAPPED on 64-bit Windows
(define hEvent-offset 24)

(define (directory-changes-watch root deliver!)
  (define h (CreateFileW (path->string root) FILE_LIST_DIRECTORY FILE_SHARE_ALL #f OPEN_EXISTING
                         (bitwise-ior FILE_FLAG_BACKUP_SEMANTICS FILE_FLAG_OVERLAPPED) #f))
  (when (= h INVALID_HANDLE_VALUE) (win-error 'watch-folder (format "CreateFileW on ~a" root) (saved-errno)))
  (define event (CreateEventW #f 1 0 #f))
  ;; raw memory: the OS writes into it while Racket's collector may run
  (define buf (malloc buffer-size 'raw))
  (define ov (malloc overlapped-size 'raw))
  (define got (malloc 4 'raw))
  (memset ov 0 overlapped-size)
  (ptr-set! ov _intptr 'abs hEvent-offset event)
  (define (queue-read!)
    (ResetEvent event)
    (not (zero? (ReadDirectoryChangesW h buf buffer-size 1 notify-filter #f ov #f))))
  (unless (queue-read!)
    (define code (saved-errno))
    (CloseHandle h) (CloseHandle event) (free buf) (free ov) (free got)
    (win-error 'watch-folder "ReadDirectoryChangesW" code))
  (define ch (make-os-async-channel))
  (define done (make-os-async-channel))
  (call-in-os-thread
   (lambda ()
     (let loop ()
       (cond
         [(zero? (GetOverlappedResult h ov got 1)) (void)]   ; cancelled, or the folder went away
         [else
          (define n (ptr-ref got _uint32))
          (define copy (make-bytes n))
          (memcpy copy buf n)
          (os-async-channel-put ch copy)                      ; 0 bytes: the buffer overflowed
          (when (queue-read!) (loop))]))
     (os-async-channel-put ch 'stopped)
     (os-async-channel-put done #t)))
  (define (changes-of bs)
    (cond
      [(zero? (bytes-length bs)) (list (file-change 'rescan root 'directory))]
      [else
       (let loop ([i 0] [acc '()])
         (define (u32 k) (integer-bytes->integer bs #f #f (+ i k) (+ i k 4)))
         (define next (u32 0))
         (define action (u32 4))
         (define len (u32 8))
         (define rel (utf16le->string (subbytes bs (+ i 12) (+ i 12 len))))
         (define path (build-path root rel))
         (define dir? (directory-exists? path))
         (define c
           (case action
             [(1 5) (file-change 'added path (if dir? 'directory 'file))]
             [(2 4) (file-change 'removed path 'unknown)]
             [(3) (and (not dir?) (file-change 'modified path 'file))]
             [else #f]))
         (define acc* (if c (cons c acc) acc))
         (if (zero? next) (reverse acc*) (loop (+ i next) acc*)))]))
  (define reader
    (thread (lambda ()
              (let loop ()
                (define v (sync ch))
                (cond
                  [(eq? v 'stopped)
                   ;; the folder itself went away or was renamed
                   (deliver! (list (file-change 'rescan root 'directory)))]
                  [else
                   ;; a name that is no path of Racket's is told as the folder
                   (deliver! (with-handlers ([exn:fail? (lambda (_) (list (file-change 'rescan root 'directory)))]) (changes-of v)))
                   (loop)])))))
  (lambda ()
    (kill-thread reader)
    ;; again, for a read that began just after
    (let again () (CancelIoEx h #f) (unless (sync/timeout 0.05 done) (again)))
    (CloseHandle h)
    (CloseHandle event)
    (free buf) (free ov) (free got)))
