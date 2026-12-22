#lang racket/base
;; The manuals name only what one of them documents (rally #181): both are resolved together, as an installed copy's
;; are, and no reference to a binding or a module of Rally's, a section or a term may be left without a target.
;; Nothing is written, and Racket's own manuals are not loaded, so references to Racket's bindings are not judged.
;; Loading a manual runs its examples; one that fails without eval:error fails here as well.
(require rackunit racket/list racket/class racket/file racket/runtime-path scribble/base-render scribble/html-render)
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

;; Every public name of every module the manual documents has an entry (rally #62, #154): a definition form that starts
;; with it, or the structure it belongs to. A module is documented when the manual has a defmodule for it.
(define-runtime-path rally-root "..")
(define src (file->string rally-manual))
(define documented (regexp-match* #rx"@defmodule[[]rally/([^]]+)[]]" src #:match-select cadr))
(define structures (regexp-match* #rx"@defstruct[*][[]([^ ]+)" src #:match-select cadr))
(define (entry? name)
  (or (regexp-match? (regexp (string-append "@def(proc|param|thing|form|idform)[[][(]?" (regexp-quote name) "[]) \n]")) src)
      (for/or ([s (in-list structures)]) (regexp-match? (string-append "^" (regexp-quote s) "([?]$|-|$)") name))))
(define (undocumented module)
  (define path (build-path rally-root (string-append module ".rkt")))
  (dynamic-require path (void))
  (define-values (vars stxs) (module->exports path))
  (for*/list ([phase (in-list (append vars stxs))] [name+origins (in-list (cdr phase))]
              [name (in-value (symbol->string (car name+origins)))]
              #:unless (entry? (regexp-replace #rx"^struct:" name "")))
    (car name+origins)))

(test-case "every public name of the modules in the manual has an entry"
  (check-not-false (member "host/window" documented))
  (for ([m (in-list documented)])
    (check-equal? (undocumented m) '() m)))

;; A second entry for a name breaks its links; Scribble only warns.
(test-case "no name has two entries under one module"
  (define sections (regexp-split #rx"@defmodule[[]" src))
  (define twice
    (for*/list ([section (in-list sections)]
                [names (in-value (regexp-match* #px"@def(?:proc|param|thing|form|idform)\\[\\(?([^\\s\\])]+)" section #:match-select cadr))]
                [again (in-value (check-duplicates names))] #:when again)
      again))
  (check-equal? twice '()))
