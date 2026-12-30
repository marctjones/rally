#lang racket/base
;; The manuals name only what one of them documents (rally #181): both are resolved together, as an installed copy's
;; are, and no reference to a binding or a module of Rally's, a section or a term may be left without a target.
;; Nothing is written, and Racket's own manuals are not loaded, so references to Racket's bindings are not judged.
;; Loading a manual runs its examples; one that fails without eval:error fails here as well.
(require rackunit racket/list racket/class racket/file racket/string racket/runtime-path scribble/base-render scribble/html-render
         (only-in "../rally/private/tree/element-author.rkt" constructor?) (except-in "../rally-tools/surface.rkt" public) (only-in "../rally-tools/plain-manual.rkt" page-names))
;; An install builds the manuals in places, where AppKit has no main thread. So an example that needs a window asks for the headless
;; host itself, and here one that asks for the system's fails, on every system.
(void (putenv "RALLY_HOST" "none, since no example may ask for the system's"))
(define-runtime-path rally-manual "../rally/scribblings/rally.scrbl")
(define-runtime-path rally-text-manual "../rally-text/scribblings/rally-text.scrbl")

;; Whether a tag is one these two manuals have to define. A section of another manual is named with that manual, as the
;; Guide's on #lang is, to which a program that is shown whole links. The platform package has a manual of its own.
(define (ours? tag)
  (or (eq? (car tag) 'tech)
      (and (eq? (car tag) 'part) (not (regexp-match? #rx"^[(]part [(]\"[(]lib (?!rally(?:-text)?/)" (format "~s" tag))))
      (regexp-match? #px"\"rally((-text)?/(?!platform/)|\")" (format "~s" tag))))

(define (undefined-tags manuals)
  (define docs (for/list ([m (in-list manuals)]) (dynamic-require m 'doc)))
  (define files (for/list ([i (in-range (length docs))]) (build-path (find-system-path 'temp-dir) (format "manual-~a.html" i))))
  (define renderer (new (render-mixin render%) [dest-dir (find-system-path 'temp-dir)]))
  (define collected (send renderer collect docs files (send renderer traverse docs files)))
  (send renderer get-undefined (send renderer resolve docs files collected)))

(test-case "every name of Rally's in the manuals has a target"
  (check-equal? (filter ours? (undefined-tags (list rally-manual rally-text-manual))) '()))

;; Every public name of every module the manual documents has an entry (rally #62, #154): a definition form that starts
;; with it, a constructor's, made from the constructor (constructor-entry), or a structure's that has it as a field. A module
;; is documented when the manual has a defmodule for it: the public modules (rally #333; rally itself is main.rkt), and
;; those that are not public. The text model's names, which rally/text and rally/editor give, have their entries in its own manual.
;; The manual's own text and that of each file it includes, which is where a newer chapter is, and so on down.
(define rally-source
  (let source ([file rally-manual])
    (define text (file->string file))
    (define-values (folder _name _dir?) (split-path file))
    (apply string-append text
           (for/list ([included (in-list (regexp-match* #rx"@include-(?:sub)?section[[]\"([^\"]+)\"[]]" text #:match-select cadr))])
             (source (build-path folder included))))))
(define src (string-append rally-source (file->string rally-text-manual)))
;; What is searched once for each name is searched as bytes: a string is made into bytes again at each search, which took this file 4.5 minutes.
(define src-bytes (string->bytes/utf-8 src))
(define documented (cons "main" (regexp-match* #rx"@defmodule[[]rally/([^] ]+)[] ]" rally-source #:match-select cadr)))
(define (read-at i) (with-handlers ([exn:fail:read? (lambda (e) #f)]) (read (open-input-string (substring src i)))))
(define structure-names ; what the entry of a structure stands for: its name, predicate and accessors
  (for*/hash ([at (in-list (regexp-match-positions* #rx"@defstruct[*](?=[[])" src))]
              [entry (in-value (read-at (cdr at)))] #:when entry
              [name (in-value (if (pair? (car entry)) (caar entry) (car entry)))]   ; (name parent) for one that has a parent
              [suffix (in-list (list* "" "?" (for/list ([f (in-list (cadr entry))]) (format "-~a" (car f)))))])
    (values (format "~a~a" name suffix) #t)))
(define (entry? name)
  (or (regexp-match? (regexp (string-append "@def(proc|param|thing|form|idform)[[][(]?" (regexp-quote name) "[]) \n]")) src-bytes)
      (made-entry? name)
      (hash-has-key? structure-names name)))
(define (made-entry? name) (regexp-match? (regexp (string-append "@constructor-entry[[][(][^ ]+ " (regexp-quote name) "[)]")) src-bytes))
(define (undocumented module)
  (define path (build-path rally-root "rally" (string-append module ".rkt")))
  (dynamic-require path (void))
  (define-values (vars stxs) (module->exports path))
  (define gone (gone-names (read-table) (if (equal? module "main") 'rally (string->symbol (string-append "rally/" module)))))
  (for*/list ([phase (in-list (append vars stxs))] [name+origins (in-list (cdr phase))]
              [name (in-value (symbol->string (car name+origins)))]
              #:unless (memq (car name+origins) gone)
              #:unless (entry? (regexp-replace #rx"^struct:" name "")))
    (car name+origins)))

(test-case "every public name of the modules in the manual has an entry"
  (for ([m (in-list '("main" "editor" "text" "draw" "element" "test" "description" "describe" "private/host/native/backend"))])
    (check-not-false (member m documented) m))
  (for ([m (in-list documented)])
    (check-equal? (undocumented m) '() m)))

;; A name's entry is under the public module that gives it (rally #333): in a part of the manual that declares that module,
;; so that the page says which module to require. The parts are told apart by their declare-exporting and defmodule lines.
(test-case "a public name's entry is under a module that gives it"
  (define-values (publics problems) (surface (read-table)))
  (define parts ; (cons modules text)
    (for/list ([part (in-list (cdr (regexp-split #rx"(?m:^@(?:defmodule|declare-exporting)[[])" rally-source)))])
      (cons (map string->symbol (regexp-split #rx" +" (car (regexp-match #rx"^[^]]*" part)))) (string->bytes/utf-8 part))))
  (define (entry-in? name text)
    (regexp-match? (regexp (string-append "@(def(proc|param|thing|form|idform|struct[*]?)[[][(]?|constructor-entry[[][(][^ ]+ )" (regexp-quote name) "[]) \n]")) text))
  (define elsewhere
    (for*/list ([p (in-list publics)]
                [name (in-value (symbol->string (public-name p)))]
                #:unless (equal? (export-module (public-export p)) "rally/private/base/text-lib.rkt")
                #:when (for/or ([part (in-list parts)]) (entry-in? name (cdr part)))   ; a structure's accessors have no entry of their own
                [gives (in-value (for/list ([q (in-list publics)] #:when (eq? (public-name q) (public-name p))) (public-facade q)))]
                #:unless (for/or ([part (in-list parts)])
                           (and (for/or ([m (in-list (car part))]) (memq m gives)) (entry-in? name (cdr part)))))
      (public-name p)))
  (check-equal? (remove-duplicates elsewhere) '()))

;; What is promised is said where a program's author looks it up (rally #699): each section with a stable name's entry has a note that names it, and
;; no note names another.
(define (entry-of? name part)
  (define (form n) (regexp (string-append "@(def(proc|param|thing|form|idform|struct[*]?)[[][(]?|constructor-entry[[][(][^ ]+ )" (regexp-quote n) "[]) \n]")))
  (or (regexp-match? (form (symbol->string name)) part)
      ;; a structure's entry is that of its predicate and accessors
      (and (hash-has-key? structure-names (symbol->string name))
           (regexp-match? (form (car (regexp-match #rx"^[^?-]+" (symbol->string name)))) part))))
(test-case "a stable name is marked in the section that has its entry"
  (define stable (map promise-name (stable-names (read-table))))
  (define wrong
    (for*/list ([part (in-list (regexp-split #rx"(?m:^@(?:sub)*section)" rally-source))]
                [marked (in-value (append* (for/list ([names (in-list (regexp-match* #rx"@stable[[]([^]]*)[]]" part #:match-select cadr))]) (map string->symbol (string-split names)))))]
                [here (in-value (filter (lambda (name) (entry-of? name part)) stable))]
                #:unless (equal? (sort marked symbol<?) (sort here symbol<?)))
      (list 'marked marked 'entries here)))
  (check-equal? wrong '()))

;; The manual on the web has a file for each section, all in one folder. This stopped 0.11's after its tag (#460).
(test-case "no two pages of the plain manual have one name"
  (check-false (check-duplicates (page-names))))

;; A second entry for a name breaks its links; Scribble only warns.
(test-case "no name has two entries under one module"
  (define sections (regexp-split #rx"@defmodule[[]" src))
  (define twice
    (for*/list ([section (in-list sections)]
                [names (in-value (regexp-match* #px"@(?:def(?:proc|param|thing|form|idform)\\[\\(?|constructor-entry\\[\\(\\S+ )([^\\s\\])]+)" section #:match-select cadr))]
                [again (in-value (check-duplicates names))] #:when again)
      again))
  (check-equal? twice '()))

;; An element's or a control's entry is made from its constructor (rally/scribblings/constructor-entry.rkt, rally #34), so it
;; has every keyword of the constructor's own, with the contract and default the code has. One written by hand would not
;; follow the code. keyed-view alone is: its #:key names an item, and it makes a stack with the keywords of one.
;; What a module exports by this name, or #f for a form: a constructor is exported as syntax, which checks its options (#346).
(define (exported-value path name) (with-handlers ([exn:fail:syntax? (lambda (e) #f)]) (dynamic-require path name)))
(test-case "every constructor's entry in the manual is made from it"
  (define constructors
    (for*/list ([m (in-list documented)]
                [path (in-value (build-path rally-root "rally" (string-append m ".rkt")))]
                [exports (in-value (let-values ([(vars stxs) (module->exports path)]) (append vars stxs)))]
                [phase (in-list exports)] #:when (eqv? (car phase) 0)
                [name (in-list (map car (cdr phase)))]
                #:when (constructor? (exported-value path name)))
      name))
  (check-not-false (memq 'button constructors))
  (check-equal? (remove-duplicates (filter (lambda (n) (not (made-entry? (symbol->string n)))) constructors)) '(keyed-view)))

;; An entry written by hand lists the keywords its function takes, and no other. An element's constructor (it takes #:style-class) also
;; takes every common property, which the manual says once, so only what it does not take counts there.
(define entry-keywords ; name -> the keywords of its entry
  (for*/hasheq ([at (in-list (regexp-match-positions* #rx"@defproc(?=[[])" src))]
                [entry (in-value (read-at (cdr at)))]
                #:when (and entry (pair? (car entry)) (symbol? (caar entry))))
    (values (caar entry) (sort (filter keyword? (map (lambda (a) (if (pair? a) (car a) a)) (cdar entry))) keyword<?))))

(test-case "an entry lists the keywords that its function takes"
  (check-true (> (hash-count entry-keywords) 500))
  (define wrong
    (for*/list ([m (in-list documented)]
                [path (in-value (build-path rally-root "rally" (string-append m ".rkt")))]
                [exports (in-value (let-values ([(vars stxs) (module->exports path)]) (append* (map cdr (append vars stxs)))))] ; a contracted function is exported as syntax
                [name (in-list (map car exports))]
                #:when (hash-has-key? entry-keywords name)
                [f (in-value (with-handlers ([exn:fail:syntax? (lambda (_) #f)]) (dynamic-require path name (lambda () #f))))]     ; #f: gone, and says what to write instead
                #:when (procedure? f)
                [accepted (in-value (let-values ([(required accepted) (procedure-keywords f)]) accepted))]
                #:when accepted ; #f: it takes any keyword, and hands them on
                [listed (in-value (hash-ref entry-keywords name))]
                [missing (in-value (if (memq '#:style-class accepted) '() (remove* listed accepted)))]
                [unknown (in-value (remove* accepted listed))]
                #:unless (and (null? missing) (null? unknown)))
      (list m name 'missing missing 'unknown unknown)))
  (check-equal? wrong '()))
