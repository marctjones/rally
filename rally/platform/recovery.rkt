#lang racket/base
;; Copies of unsaved work (rally #347, #415), for a program with windows or without: one folder for each copy, in the program's
;; data folder, under Recovery. rally's document keeps its copies here.
;;
;;   lock        the process that keeps the copy holds a lock on this file. The system lets go of it when the process
;;               ends, however it ends, so a folder whose lock is free belongs to nobody that runs
;;   copy.EXT    the document as the program writes it
;;   about.rktd  what it is a copy of. A copy without it, or with one that cannot be read, is offered as one of an untitled
;;               document: the program or the machine may have stopped between the two (#442)
;;
;; A copy gets its name once it is whole and on the disk (rally/platform/disk), so whatever has that name is a whole copy.
;;
;; A slot is a folder that this process holds; a recovery says what is in one that nobody does. A program may hold several for
;; one document, to keep more than its last copy.
(require racket/contract/base racket/file racket/list racket/path "paths.rkt" "disk.rkt")
(provide
 (contract-out
  [take-slot (-> app-name? slot?)]
  [slot? (-> any/c boolean?)]
  [slot-write! (-> slot? #:extension bytes? #:path (or/c #f path?) #:stamp any/c (-> path? any) void?)]
  [slot-moved! (-> slot? #:path (or/c #f path?) #:stamp any/c void?)]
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
;; The copy first: a folder that is left halfway must not offer it.
(define (slot-delete! s)
  (dynamic-wind void
                (lambda () (for-each delete-file (copies-in (slot-dir s))))
                (lambda () (slot-release! s)))      ; before the folder goes: Windows deletes no open file
  (delete-directory/files (slot-dir s) #:must-exist? #f))

;; write! is given a path to write the copy to. The last copy stays until this one is whole.
(define (slot-write! s #:extension extension #:path path #:stamp stamp write!)
  (define dir (slot-dir s))
  (define next (build-path dir (bytes->path (bytes-append #"next" extension))))
  (define name (bytes-append #"copy" extension))
  (write! next)
  (put-in-place! next (build-path dir (bytes->path name)))
  (write-about! dir name path stamp (current-seconds))
  ;; one of another ending, from before the file had another name
  (for ([p (in-list (copies-in dir))] #:unless (equal? (path->bytes (file-name-from-path p)) name)) (delete-file p)))

(define (write-about! dir name path stamp time)
  (write-whole-file! (build-path dir "about.rktd")
                     (lambda (out) (write (list name (and path (path->bytes path)) stamp time) out))))

;; The copy in the slot, where there is one, is from now on one of the file at path. It stays where it is meanwhile.
(define (slot-moved! s #:path path #:stamp stamp)
  (define r (or (read-about (slot-dir s)) (copy-of-unknown (slot-dir s))))
  (when r (write-about! (slot-dir s) (path->bytes (file-name-from-path (recovery-file r))) path stamp (recovery-time r))))

(define (copies-in dir)
  (for/list ([p (in-list (if (directory-exists? dir) (directory-list dir #:build? #t) '()))]
             #:when (regexp-match? #rx#"^copy([.]|$)" (path->bytes (file-name-from-path p)))
             #:when (file-exists? p))
    p))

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
                [found (in-value (or (read-about dir) (copy-of-unknown dir)))])
      (if (or found (< (- (current-seconds) (file-or-directory-modify-seconds dir)) day))
          (slot-release! s)
          (slot-delete! s))
      found))
  (sort (filter values found) > #:key recovery-time))

(define (read-about dir)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define about (read-kept-value (build-path dir "about.rktd") 1000000))
    (define file (build-path dir (bytes->path (first about))))
    (and (file-exists? file)
         (recovery dir (and (second about) (bytes->path (second about))) (third about) (fourth about) file))))

;; The copy in a folder that does not say whose it is, or #f when there is none.
(define (copy-of-unknown dir)
  (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
    (define files (copies-in dir))
    (and (pair? files)
         (let ([file (argmax file-or-directory-modify-seconds files)])
           (recovery dir #f #f (file-or-directory-modify-seconds file) file)))))

;; Its folder, for this process to hold; #f when another took it or it is gone.
(define (recovery-slot r) (and (directory-exists? (recovery-dir r)) (hold (recovery-dir r))))
(define (recovery-discard! r)
  (define s (recovery-slot r))
  (when s (slot-delete! s)))
