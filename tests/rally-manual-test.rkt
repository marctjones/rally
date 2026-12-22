#lang racket/base
;; The manuals name only what one of them documents (rally #181): both are resolved together, as an installed copy's
;; are, and no reference to a binding or a module of Rally's, a section or a term may be left without a target.
;; Nothing is written, and Racket's own manuals are not loaded, so references to Racket's bindings are not judged.
;; Loading a manual runs its examples; one that fails without eval:error fails here as well.
(require rackunit racket/class racket/file racket/runtime-path scribble/base-render scribble/html-render)
(define-runtime-path rally-manual "../scribblings/rally.scrbl")
(define-runtime-path rally-text-manual "../rally-text/scribblings/rally-text.scrbl")

;; Whether a tag is one these two manuals have to define.
(define (ours? tag)
  (or (memq (car tag) '(part tech))
      (regexp-match? #rx"\"rally(/|\")" (format "~s" tag))))

(define (undefined-tags manuals)
  (define docs (for/list ([m (in-list manuals)]) (dynamic-require m 'doc)))
  (define files (for/list ([i (in-range (length docs))]) (build-path (find-system-path 'temp-dir) (format "manual-~a.html" i))))
  (define renderer (new (render-mixin render%) [dest-dir (find-system-path 'temp-dir)]))
  (define collected (send renderer collect docs files (send renderer traverse docs files)))
  (send renderer get-undefined (send renderer resolve docs files collected)))

(test-case "every name of Rally's in the manuals has a target"
  (check-equal? (filter ours? (undefined-tags (list rally-manual rally-text-manual))) '()))

;; The window module's every public name is documented (rally #62). A name is documented by a definition form
;; that starts with it, or as a structure's.
(define-runtime-path window-module "../host/window.rkt")
(define (undocumented module)
  (define src (file->string rally-manual))
  (define (entry? rx) (regexp-match? rx src))
  (define-values (vars stxs) (begin (dynamic-require module (void)) (module->exports module)))
  (for*/list ([phase (in-list (append vars stxs))] [name+origins (in-list (cdr phase))]
              [n (in-value (symbol->string (car name+origins)))]
              #:unless (entry? (regexp (string-append "@def(proc|param|thing)[[][(]?" (regexp-quote n) "[] )]")))
              #:unless (for/or ([m (in-list (regexp-match* #rx"@defstruct[*][[]([^ ]+)" src #:match-select cadr))])
                         (regexp-match? (string-append "^" (regexp-quote m) "([?]$|-|$)") n)))
    (car name+origins)))

(test-case "every public name of the window module has a manual entry"
  (check-equal? (undocumented window-module) '()))

;; An element's or a control's entry is made from its constructor (scribblings/constructor-entry.rkt, rally #34), so that
;; its keywords, contracts and defaults are the code's. keyed-view alone is written by hand: its #:key is not the element's.
(define-runtime-path elements-dir "../elements")
(define-runtime-path controls-dir "../controls")
(define-runtime-path layout-module "../layout.rkt")
(test-case "every constructor's entry in the manual is made from it"
  (define src (file->string rally-manual))
  (define constructor? (dynamic-require '(lib "rally/element.rkt") 'constructor?))
  (define made
    (for*/list ([m (in-list (cons layout-module (append (directory-list elements-dir #:build? #t) (directory-list controls-dir #:build? #t))))]
                #:when (regexp-match? #rx"[.]rkt$" (path->string m))
                [phase (in-list (begin (dynamic-require m (void)) (let-values ([(vars stxs) (module->exports m)]) vars)))]
                #:when (eqv? (car phase) 0)
                [name (in-list (map car (cdr phase)))]
                #:when (constructor? (dynamic-require m name)))
      name))
  (check-not-false (memq 'button made))
  (check-equal? (for/list ([n (in-list made)]
                           #:when (regexp-match? (string-append "@defproc[[][(]" (regexp-quote (symbol->string n)) "[] )\n]") src))
                  n)
                '(keyed-view)))
