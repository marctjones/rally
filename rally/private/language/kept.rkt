#lang racket/base
;; What a window of the language keeps with undo, and in files (docs/LANGUAGE.md, section 2; rally #683): `kept`, over tree/work.rkt and
;; windows/app.rkt. syntax.rkt makes a program require it that has such a window, so no other loads it.
;;
;;   (kept-app title names start view option ...)    the application of such a window: an app? (rally/app)
;;       names: of what it keeps. start: a procedure that gives their first values, a list
;;       view: a procedure of the opened and a box. It gives the window's element, and puts a `made` in the box
;;   (kept-signal o name label)    the signal of one of them, which the language's set! can set
;;   (open-kept a path)            opens a window -> the window. (run-kept a) runs the program
;;
;; The work's value is that of the one name, or with several a hash from each name to its value. So steps that changed different names, or
;; different keys of a hash that is kept, can be taken back in any order.
;;
;; Without a #:read and a #:write the file is Racket's data, a line for each name. What it doesn't have, as when it is older than the program, begins with
;; its first value. What it has and the program doesn't know is not lost: it stays in the file.
(require racket/port "live.rkt" "../base/words.rkt" (submod "../tree/signal.rkt" language)
         "../tree/signal.rkt" (only-in "../tree/request.rkt" current-author) "../tree/work.rkt" "../windows/app.rkt" (submod "../windows/app.rkt" language) "../windows/documents.rkt")
(provide change-of kept-app kept-signal open-kept run-kept (struct-out made)
         opened-window opened-work opened-document)

;; What a body gives beside its element: its commands, a menu bar or a list of menus or #f, what to do once the window is open and when it shows another file,
;; and its options, (cons keyword value)
(struct made (commands menus then loaded options))

(define (kept-app title names start view
                  #:id [id title] #:files [files #f] #:file-name [file-name #f] #:check [check #f] #:own-file [own-file #f] #:folder [folder #f] #:read [read #f] #:write [write #f]
                  #:keep-steps? [steps? #f] #:earlier-copies? [copies? #f])
  (define (wrong what) (raise-arguments-error 'window what "window" title))
  (cond [(and files own-file) (wrong "it has #:files, which a person names, or #:own-file, and not both")]
        [(and (not files) (not own-file) (or read write folder steps? copies?)) (wrong "#:read, #:write, #:folder, #:keep-steps? and #:earlier-copies? go with #:files or #:own-file")]
        [(not (eq? (and read #t) (and write #t))) (wrong "it needs both a #:read and a #:write, or neither")]
        [(and file-name (not files)) (wrong "#:file-name is what a new file is called, and goes with #:files")]
        [(and files (or folder copies?)) (wrong "#:folder and #:earlier-copies? go with #:own-file")])
  (define one? (null? (cdr names)))
  (define (pack vs) (if one? (car vs) (for/hasheq ([n (in-list names)] [v (in-list vs)]) (values n v))))
  (define (unpack v) (if one? (list v) (for/list ([n (in-list names)]) (hash-ref v n))))
  (define (first-value) (if check (work (pack (start)) #:check check) (pack (start))))
  (define unknown (make-weak-hash))     ; path -> the lines of a file that the program doesn't know
  (define reading
    (or read
        (lambda (path)
          (define lines (read-lines path title))
          (define has (map car lines))
          (hash-set! unknown path (filter (lambda (l) (not (memq (car l) (cons steps-line names)))) lines))
          (define firsts (if (andmap (lambda (n) (memq n has)) names) (map (lambda (_) #f) names) (start)))
          (define v (pack (for/list ([n (in-list names)] [f (in-list firsts)]) (define l (assq n lines)) (if l (cdr l) f))))
          (if steps? (values v (let ([l (assq steps-line lines)]) (and l (cdr l)))) v))))
  (define writing
    (or write
        (lambda (v path [steps #f])
          (define mine (map cons names (unpack v)))
          (for ([l (in-list mine)]) (check-data (car l) (cdr l)))
          (write-lines path (append mine (hash-ref unknown path '()) (if steps (list (cons steps-line steps)) '()))))))
  (define keep
    (cond [files (in-files #:read reading #:write writing #:steps? steps? #:filters files #:file-name file-name)]
          [own-file (in-own-file own-file #:read reading #:write writing #:folder folder #:steps? steps? #:earlier-copies? copies?)]
          [else #f]))
  (define all (make-ephemeron-hasheq))     ; an opened -> (cons its element, a made)
  (define (of o) (cdr (hash-ref all o)))
  (app-with
   (app title #:id id #:start first-value #:keep keep
        #:commands (lambda (o)
                     (define b (box #f))
                     (define element (without-reading (lambda () (view o b))))
                     (hash-set! all o (cons element (unbox b)))
                     (made-commands (unbox b)))
        #:menus (lambda (o) (made-menus (of o)))
        #:view (lambda (o) (begin0 (car (hash-ref all o)) (hash-set! all o (cons #f (of o))))))
   #:more (lambda (o) (made-options (of o)))
   #:loaded (lambda (o) ((made-loaded (of o))))
   #:begun (lambda (o) ((made-then (of o)) (opened-window o)))))

;; How a step is called when the program doesn't say: by the name of what changed
(define (change-of name) (word 'change-of (regexp-replace* #rx"-" (symbol->string name) " ")))

;; ---- names ------------------------------------------------------------------------------------------

(define (kept-signal o names name label)
  (define one? (null? (cdr names)))
  (define value (opened-value o))
  (define s (computed (lambda () (let ([v (signal-ref value)]) (if one? v (hash-ref v name)))) #:name name))
  (keep-with! s (lambda (new typed?)
                  (define step (current-step))
                  (opened-change! o (cond [step (step-label step)] [else label])
                                  (lambda (v) (if one? new (hash-set v name new)))
                                  #:group (cond [step (step-group step)] [typed? name] [else #f])
                                  #:author (or (and step (step-author step)) (current-author)))))
  s)

;; ---- a window ---------------------------------------------------------------------------------------

(define (open-kept a path) (without-reading (lambda () (opened-window (app-open a path)))))
(define (run-kept a) (void (app-run a (vector->list (current-command-line-arguments)))))

;; ---- files that a program says nothing about --------------------------------------------------------

(define steps-line 'steps\ taken)
;; (name . value) on each line. What it holds is data alone: nothing in it is run
(define (read-lines path title)
  (define (no) (error (word 'not-its-file title)))
  (define lines
    (with-handlers ([exn:fail:read? (lambda (_) (no))])
      (call-with-default-reading-parameterization
       (lambda ()
         (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f] [read-accept-graph #f])
           (call-with-input-file path (lambda (in) (port->list read in))))))))
  (unless (and (pair? lines) (andmap (lambda (l) (and (pair? l) (symbol? (car l)))) lines)) (no))
  lines)
(define (write-lines path lines)
  (write-file! path (lambda (out)
                      (parameterize ([print-graph #f] [read-accept-compiled #f])
                        (for ([l (in-list lines)]) (write l out) (newline out))))))
;; Whether v comes back from a file as it was: said here, before anything is written, and by what is wrong
(define (check-data name v)
  (define (wrong x) (raise-arguments-error name "it holds something that a file can't have as it is: give the window a #:read and a #:write, or make the struct a #:prefab one" "this" x))
  (let check ([x v])
    (cond [(or (string? x) (number? x) (symbol? x) (boolean? x) (null? x) (char? x) (bytes? x) (keyword? x)) (void)]
          [(pair? x) (check (car x)) (check (cdr x))]
          [(vector? x) (for ([y (in-vector x)]) (check y))]
          [(hash? x) (for ([(k y) (in-hash x)]) (check k) (check y))]
          [(prefab-struct-key x) (for ([y (in-vector (struct->vector x) 1)]) (check y))]
          [else (wrong x)])))
