#lang racket/base
;; The copies of unsaved documents (rally #347; host/documents.rkt): one folder for each document that has one, in the
;; program's data folder, under Recovery.
;;
;;   lock        the process that keeps the copy holds a lock on this file. The system lets go of it when the process
;;               ends, however it ends, so a folder whose lock is free belongs to nobody that runs
;;   copy.EXT    the document as the program writes it
;;   about.rktd  what it is a copy of. Written last, so a folder without it has no whole copy
;;
;; A slot is a folder that this process holds; a recovery says what is in one that nobody does.
(require racket/contract/base racket/file racket/list "../platform-lib.rkt")
(provide
 (contract-out
  [take-slot (-> app-name? slot?)]
  [slot? (-> any/c boolean?)]
  [slot-write! (-> slot? #:extension bytes? #:path (or/c #f path?) #:stamp any/c (-> path? any) void?)]
  [slot-delete! (-> slot? void?)]
  [slot-release! (-> slot? void?)]
  [recoveries (-> app-name? (listof recovery?))]
  [recovery? (-> any/c boolean?)]
  [recovery-path (-> recovery? (or/c #f path?))]
  [recovery-time (-> recovery? exact-integer?)]
  [recovery-stamp (-> recovery? any/c)]
  [recovery-file (-> recovery? path?)]
  [recovery-slot (-> recovery? (or/c #f slot?))]
  [recovery-discard! (-> recovery? void?)]))

(struct slot (dir lock))
;; path: the document's own file, or #f. stamp: what that file was when it was opened. time: when the copy was made, in
;; seconds. file: the copy
(struct recovery (dir path stamp time file))

(define (root name) (build-path (app-dirs-data (app-paths name)) "Recovery"))

;; A slot of dir, or #f when another holds it.
(define (hold dir)
  (define lock (open-output-file (build-path dir "lock") #:exists 'append))
  (cond [(port-try-file-lock? lock 'exclusive) (slot dir lock)]
        [else (close-output-port lock) #f]))

;; Where a program that looks for copies holds the new folder at that very moment, another is made.
(define (take-slot name)
  (define dir (make-temporary-directory "~a" #:base-dir (ensure-directory! (root name))))
  (or (hold dir) (take-slot name)))

(define (slot-release! s) (close-output-port (slot-lock s)))
(define (slot-delete! s)
  (slot-release! s)                     ; first: Windows deletes no open file
  (delete-directory/files (slot-dir s) #:must-exist? #f))

;; write! is given a path to write the copy to. The last copy stays until this one is whole.
(define (slot-write! s #:extension extension #:path path #:stamp stamp write!)
  (define dir (slot-dir s))
  (define next (build-path dir (bytes->path (bytes-append #"next" extension))))
  (define name (bytes-append #"copy" extension))
  (write! next)
  (rename-file-or-directory next (build-path dir (bytes->path name)) #t)
  (call-with-atomic-output-file (build-path dir "about.rktd")
    (lambda (out _) (write (list name (and path (path->bytes path)) stamp (current-seconds)) out)))
  (void))

(define day (* 24 60 60))

;; The copies that no running process holds, the newest first. A folder without a whole copy goes once it is a day old:
;; a younger one may be another program's that is just being made.
(define (recoveries name)
  (define r (root name))
  (define found
    (for*/list ([dir (in-list (if (directory-exists? r) (directory-list r #:build? #t) '()))]
                #:when (directory-exists? dir)
                [s (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) (hold dir)))]
                #:when s
                [found (in-value (read-about dir))])
      (if (or found (< (- (current-seconds) (file-or-directory-modify-seconds dir)) day))
          (slot-release! s)
          (slot-delete! s))
      found))
  (sort (filter values found) > #:key recovery-time))

(define (read-about dir)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define about (file->value (build-path dir "about.rktd")))
    (define file (build-path dir (bytes->path (first about))))
    (and (file-exists? file)
         (recovery dir (and (second about) (bytes->path (second about))) (third about) (fourth about) file))))

;; Its folder, for this process to hold; #f when another took it or it is gone.
(define (recovery-slot r) (and (directory-exists? (recovery-dir r)) (hold (recovery-dir r))))
(define (recovery-discard! r)
  (define s (recovery-slot r))
  (when s (slot-delete! s)))
