#lang racket/base
;; Loading an application's modules so that they can be loaded again (layer 1; docs/DESIGN.md §11 "Live redefinition",
;; rally #151, #152). A module is redefined in place: its variables get new values, and what already refers to them, a
;; running main module too, sees the new ones. Racket allows that only of a module compiled without constants, so
;; the modules under some directories, the application's, are compiled here from their source, and the others are loaded
;; as ever. Each call in them is also marked with where it is written, which is how an element knows the line
;; that made it (call-sites).
;;
;;   (live-loader dirs)      a current-load/use-compiled that loads the modules under dirs so
;;   (load-program! module)  instantiates a module, a complete path or a submod of one, with that loader as current-load/use-compiled
;;   (live-files)            the files it has loaded
;;   (reload-files!)         loads again what has changed since, and what requires it
;;       -> (values changed loaded problem): the files that changed and those loaded again, and what was raised, or #f
;;       A save brings every file to what is on the disk, also those whose change was undone.
;;   (undo-code!)  (redo-code!)   runs the code from before the last save that changed anything, and on back; -> as reload-files!. The disk is not touched
;;   (code-steps)            -> how many saves can be undone and done again, and the files that run as they are not on the disk
;;   (live-uses files)       those files and all the live ones that they require, directly or not
;;   (call-with-view-state table view)   runs a view whose own signals stay in table, a mutable hash, for its next run
;;   (view-state-table)      the table of the view being run, or #f
;;   (call-sites)            where the calls going on now are written, the innermost first
;;
;; What requires a changed module, directly or not, is loaded again too: it may have a macro of it built in, or a table made
;; of what it gave. So that the data a running program holds is still good then, three things stay as they were:
;;   the main submodule, which is not run again
;;   a module's struct type (and a property of struct types) with the name and as many fields as it had: values made before are of it still
;;   a signal defined at a module's level, and what is defined with 'rally-once (define-once, reload.rkt), as long
;;   as the text of its definition is the same
;; So does a signal defined in a view, when that view is run again (call-with-view-state). A computed signal is made
;; again, from code that may have changed.
;;
;; A door or a prompt may load a part of Rally while the program is loaded, so what loads here holds the lock of base/late.rkt. The
;; bodies of the application's own modules run without it when they are first loaded: one may show a window and wait until it is closed.
(require racket/list racket/file file/sha1 syntax/modcode syntax/kerncase
         "../base/late.rkt" "signal.rkt" (submod "signal.rkt" tools) (for-template '#%kernel "signal.rkt"))
(provide live-loader load-program! live-files reload-files! undo-code! redo-code! code-steps live-uses call-with-view-state view-state-table call-sites)      ; loaded late, so plain names (base/late.rkt)

;; digest: of the file on the disk when it was looked at last. source: the bytes that run, which are others after an undo. imports: the path of
;; each module it requires.
(struct live (digest source imports namespace load))
(define files (make-hash))   ; path -> live
(define (live-files) (hash-keys files))
(define (bytes-of path) (and (file-exists? path) (file->bytes path)))
(define (digest-of path) (cond [(bytes-of path) => sha1-bytes] [else #f]))
(define (clean path) (simplify-path (path->complete-path path)))

(define (live-loader dirs)
  (define roots (for/list ([d (in-list dirs)]) (explode-path (clean (path->directory-path d)))))
  (define (ours? path)
    (define parts (explode-path (clean path)))
    (for/or ([r (in-list roots)])
      (and (< (length r) (length parts)) (equal? r (take parts (length r))))))
  (define others (current-load/use-compiled))
  (define (load path name) (while-loading (lambda () (load-file path name))))
  (define (load-file path name)
    (cond
      [(not (ours? path)) (parameterize ([compile-enforce-module-constants #t]) (others path name))]
      ;; asked for a submodule alone, if it is compiled so: it is not, and comes with its module
      [(and (pair? name) (not (car name))) (void)]
      [(file-exists? path) (declare! (clean path) load (bytes-of path))]
      [else (others path name)]))
  load)

;; Racket would instantiate a module and all that it requires in one go, so what it requires comes first here, in the same order: the
;; application's own modules in this way too, and the others with the lock held.
(define (load-program! module)
  (define seen (make-hash))   ; resolved name -> #t
  (let load! ([name (if (pair? module) (cdr module) module)])
    (unless (hash-ref seen name #f)
      (hash-set! seen name #t)
      (define path (name->path name))
      (define imports
        (while-loading (lambda ()
                         (module-declared? path #t)
                         (cond [(assv 0 (module->imports path)) => cdr] [else '()]))))
      (for ([i (in-list imports)])
        (define import (import-name i name))
        (cond [(hash-has-key? files (if (pair? import) (car import) import)) (load! import)]
              [else (while-loading (lambda () (dynamic-require (name->path import) #f)))]))
      (dynamic-require path #f)))
  (void))
;; The module path of a resolved name
(define (name->path name)
  (cond [(pair? name) (list* 'submod (name->path (car name)) (cdr name))]
        [(symbol? name) (list 'quote name)]
        [else name]))
;; The resolved name of a module path index that the module `from`, a resolved name too, requires
(define (import-name index from)
  (define-values (name base) (module-path-index-split index))
  (cond
    [(not name) from]      ; that module itself
    [else
     (define base-name (if (module-path-index? base) (import-name base from) from))
     (resolved-module-path-name (module-path-index-resolve (module-path-index-join name (make-resolved-module-path base-name))))]))

;; digest: the disk's, when that is not what source is
(define (declare! path load source #:digest [digest (sha1-bytes source)])
  (define again? (hash-has-key? files path))
  (define code
    (get-module-code path #:choose (lambda (source zo so) 'src)
                     ;; what was read above: the file may be another by now, or its change undone
                     #:source-reader (lambda (name file)
                                       (let skip () (unless (eof-object? (read-bytes 65536 file)) (skip)))     ; it wants the file read to its end
                                       (define in (open-input-bytes source))
                                       (port-count-lines! in)
                                       (read-syntax name in))
                     #:compile (lambda (stx)
                                 (parameterize ([compile-enforce-module-constants #f])
                                   (compile (mark-calls (expand stx) path source))))))
  (define kept (if again? (without-main code) code))
  (define (imports-of c)
    (append (for*/list ([phase (in-list (module-compiled-imports c))] [i (in-list (cdr phase))]
                        [p (in-value (import-path i path))] #:when p)
              p)
            (append-map imports-of (append (module-compiled-submodules c #t) (module-compiled-submodules c #f)))))
  (parameterize ([current-module-declare-name (make-resolved-module-path path)]
                 [current-module-declare-source path])
    (eval kept))
  (hash-set! files path (live digest source (remove-duplicates (imports-of code)) (current-namespace) load)))

(define (without-main code)
  (define (keep cs)
    (filter (lambda (c) (not (eq? (last (module-compiled-name c)) 'main))) cs))
  (module-compiled-submodules (module-compiled-submodules code #t (keep (module-compiled-submodules code #t)))
                              #f (keep (module-compiled-submodules code #f))))

;; The file a module path index names, from a module in the file `from`, or #f.
(define (import-path index from)
  (define-values (name base) (module-path-index-split index))
  (define r (and name
                 (with-handlers ([exn:fail? (lambda (e) #f)])
                   (resolved-module-path-name
                    (module-path-index-resolve (module-path-index-join name (make-resolved-module-path from)))))))
  (define file (if (pair? r) (car r) r))
  (and (path? file) (not (equal? file from)) (clean file)))

;; The bodies run again with the lock held: they ran before, so none of them waits
;; what each save changed, the newest first: path -> (cons source-before source-after)
(define undos '())
(define redos '())
(define (code-steps)
  (values (length undos) (length redos)
          (sort (for/list ([(path l) (in-hash files)] #:unless (equal? (live-digest l) (sha1-bytes (live-source l)))) path) path<?)))

(define (reload-files!) (while-loading reload-changed!))
(define (reload-changed!)
  (define now (for*/hash ([path (in-list (live-files))] [bytes (in-value (bytes-of path))] #:when bytes) (values path bytes)))
  (define saved? (for/or ([(path bytes) (in-hash now)]) (not (equal? (sha1-bytes bytes) (live-digest (hash-ref files path))))))
  (cond
    [saved?
     (define-values (changed loaded problem step) (load-again! (lambda (path) (hash-ref now path #f)) sha1-bytes))
     (unless (hash-empty? step) (set! undos (cons step undos)) (set! redos '()))
     (values changed loaded problem)]
    [else (values '() '() #f)]))
(define (undo-code!)
  (while-loading (lambda () (go-over! undos car (lambda (step) (set! undos (cdr undos)) (set! redos (cons step redos)))))))
(define (redo-code!)
  (while-loading (lambda () (go-over! redos cdr (lambda (step) (set! redos (cdr redos)) (set! undos (cons step undos)))))))
(define (go-over! steps side done!)
  (cond
    [(null? steps) (values '() '() #f)]
    [else
     (define step (car steps))
     (define-values (changed loaded problem _)
       (load-again! (lambda (path) (cond [(hash-ref step path #f) => side] [else #f])) (lambda (_bytes) #f)))
     (unless problem (done! step))
     (values changed loaded problem)]))

;; Loads again each file for which source-of has other bytes than those that run, and all that require one. digest-for: bytes -> the disk's digest, or #f
;; to keep the one known. -> the files that changed, those loaded again, what was raised or #f, and a step for undos
(define (load-again! source-of digest-for)
  (define seen (make-hash))   ; path -> whether it was loaded again
  (define changed '())
  (define loaded '())
  (define step (hash))
  (define (visit! path)
    (hash-ref seen path
              (lambda ()
                (define was (hash-ref files path #f))
                (hash-set! seen path #f)
                (define follow?
                  (for/fold ([follow? #f]) ([i (in-list (if was (live-imports was) '()))])
                    (or (visit! i) follow?)))
                (define source (and was (or (source-of path) (live-source was))))
                (define changed? (and source (not (equal? source (live-source was)))))
                (when changed? (set! changed (cons path changed)))
                (when (and source (or changed? follow?))
                  (parameterize ([current-namespace (live-namespace was)] [current-load/use-compiled (live-load was)])
                    (declare! path (live-load was) source #:digest (or (digest-for source) (live-digest was))))
                  (when changed? (set! step (hash-set step path (cons (live-source was) source))))
                  (set! loaded (cons path loaded))
                  (hash-set! seen path #t))
                (hash-ref seen path))))
  (define problem
    (with-handlers ([exn:fail? values])
      (for-each visit! (sort (hash-keys files) path<?))
      #f))
  (values (reverse changed) (reverse loaded) problem step))

(define (live-uses paths)
  (define seen (make-hash))
  (let walk ([ps paths])
    (for ([p (in-list ps)] #:unless (hash-ref seen p #f))
      (define l (hash-ref files p #f))
      (when l
        (hash-set! seen p #t)
        (walk (live-imports l)))))
  (hash-keys seen))

;; ---- what stays ------------------------------------------------------------------------------------

;; what a module defines, as it was made first: (list path what name detail ...) -> the values
(define made (make-hash))

;; In place of make-struct-type and make-struct-type-property: the type made before under that name in that file, when its
;; parent and the number of its fields are the same.
(define ((same-type path make) name . args)
  (define key (list* path (object-name make) name (if (eq? make make-struct-type) (take args 3) '())))
  (apply values (hash-ref! made key (lambda () (call-with-values (lambda () (apply make name args)) list)))))

;; What a definition's expression gives, or what it gave before when its text is the same and it stays. once?: whether it
;; always does; otherwise a signal does, one that is set and not computed.
(define (kept-value path name text once? make)
  (define key (list path 'define name))
  (define before (hash-ref made key #f))
  (cond
    [(and before (equal? (car before) text)) (cdr before)]
    [else
     (define v (make))
     (when (signal? v) (name-signal! v name))
     (if (or once? (writable-signal? v)) (hash-set! made key (cons text v)) (hash-remove! made key))
     v]))

;; counts: how many signals of each definition this run has made, since a view may be called more than once in it
(struct view-run (table counts))
(define current-run (make-parameter #f))
(define (call-with-view-state table view) (parameterize ([current-run (view-run table (make-hash))]) (view)))
(define (view-state-table)
  (define r (current-run))
  (and r (view-run-table r)))

;; What (define name (signal ...)) inside a procedure gives: in a view, the signal of the run before, as above.
(define (kept-local path name text make)
  (define (named) (let ([v (make)]) (when (signal? v) (name-signal! v name)) v))
  (define r (current-run))
  (cond
    [r
     (define definition (list path name text))
     (define n (hash-ref (view-run-counts r) definition 0))
     (hash-set! (view-run-counts r) definition (add1 n))
     (hash-ref! (view-run-table r) (cons n definition) named)]
    [else (named)]))

;; ---- where a call is written ------------------------------------------------------------------------

(define site-key 'rally-call-site)
(define (call-sites)
  (for/list ([s (in-list (continuation-mark-set->list (current-continuation-marks) site-key))])
    (apply srcloc s)))

;; The fully expanded module with each call at run time in a mark of its place in the file, and what stays (above) asked for
;; there. A call in tail position replaces its caller's mark, as it does the caller. The procedures of this module are
;; in the code as values: it is run, and never written.
(define (mark-calls stx path source-bytes)
  (define (rebuild old new) (datum->syntax old new old old))
  (define (all ss) (map walk (syntax->list ss)))
  (define (clauses cs)
    (for/list ([c (in-list (syntax->list cs))])
      (syntax-case c ()
        [((name) e)
         (and (in-procedure?) (makes-signal? #'e))
         (with-syntax ([kept kept-local] [e* (walk #'e)] [text (text-of #'e)])
           (rebuild c (list #'(name) #`(#%plain-app 'kept '#,path 'name 'text (#%plain-lambda () e*)))))]
        [(names e) (rebuild c (list #'names (walk #'e)))])))
  (define (walk stx)
    (kernel-syntax-case stx #f
      [(module name lang body) (rebuild stx (list (head stx) #'name #'lang (walk #'body)))]
      [(module* name lang body) (rebuild stx (list (head stx) #'name #'lang (walk #'body)))]
      [(#%plain-module-begin form ...) (rebuild stx (cons (head stx) (all #'(form ...))))]
      [(define-values (name) e)
       (not (procedure-expression? #'e))
       (with-syntax ([kept-value kept-value] [e* (walk #'e)] [text (text-of stx)] [once? (and (syntax-property stx 'rally-once) #t)])
         (rebuild stx (list (head stx) #'(name) #`(#%plain-app 'kept-value '#,path 'name 'text 'once? (#%plain-lambda () e*)))))]
      [(define-values names e) (rebuild stx (list (head stx) #'names (walk #'e)))]
      [(#%plain-lambda formals e ...) (rebuild stx (list* (head stx) #'formals (within-procedure (lambda () (all #'(e ...))))))]
      [(case-lambda (formals e ...) ...)
       (rebuild stx (cons (head stx) (for/list ([f (in-list (syntax->list #'(formals ...)))] [es (in-list (syntax->list #'((e ...) ...)))])
                                       (cons f (within-procedure (lambda () (all es)))))))]
      [(let-values cs e ...) (rebuild stx (list* (head stx) (clauses #'cs) (all #'(e ...))))]
      [(letrec-values cs e ...) (rebuild stx (list* (head stx) (clauses #'cs) (all #'(e ...))))]
      [(if e ...) (rebuild stx (cons (head stx) (all #'(e ...))))]
      [(begin e ...) (rebuild stx (cons (head stx) (all #'(e ...))))]
      [(begin0 e ...) (rebuild stx (cons (head stx) (all #'(e ...))))]
      [(with-continuation-mark e ...) (rebuild stx (cons (head stx) (all #'(e ...))))]
      [(set! id e) (rebuild stx (list (head stx) #'id (walk #'e)))]
      [(#%expression e) (rebuild stx (list (head stx) (walk #'e)))]
      [(#%plain-app make e ...)
       (and (identifier? #'make) (not (in-procedure?)) (or (free-identifier=? #'make #'make-struct-type) (free-identifier=? #'make #'make-struct-type-property)))
       (with-syntax ([same (same-type path (if (free-identifier=? #'make #'make-struct-type) make-struct-type make-struct-type-property))])
         (rebuild stx (list* (head stx) #''same (all #'(e ...)))))]
      [(#%plain-app e ...)
       (let ([call (rebuild stx (cons (head stx) (all #'(e ...))))])
         (if (and (equal? (syntax-source stx) path) (syntax-line stx))
             (with-syntax ([call call]
                           [site (list path (syntax-line stx) (syntax-column stx) (syntax-position stx) (syntax-span stx))])
               (rebuild stx #`(with-continuation-mark '#,site-key 'site call)))
             call))]
      [_ stx]))
  (define (head s) (car (syntax-e s)))
  ;; whether e was written as a call of signal: what a contract makes of one keeps the name that it came from
  (define (makes-signal? e)
    (let search ([o (syntax-property e 'origin)])
      (cond [(pair? o) (or (search (car o)) (search (cdr o)))]
            [(identifier? o) (free-identifier=? o #'signal)]
            [else #f])))
  (define in-procedure? (make-parameter #f))
  (define (within-procedure thunk) (parameterize ([in-procedure? #t]) (thunk)))
  (define source (bytes->string/utf-8 source-bytes #\?))
  ;; a definition as it is written, or, for one that a macro made, as it is expanded
  (define (text-of s)
    (define at (and (equal? (syntax-source s) path) (syntax-position s)))
    (if (and at (syntax-span s))
        (substring source (min (string-length source) (sub1 at)) (min (string-length source) (+ (sub1 at) (syntax-span s))))
        (format "~s" (syntax->datum s))))
  (define (procedure-expression? e)
    (kernel-syntax-case e #f [(#%plain-lambda . _) #t] [(case-lambda . _) #t] [_ #f]))
  (walk stx))
