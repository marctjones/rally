#lang racket/base
;; The manual as plain Markdown, for a language model or anyone who reads without a browser (rally #370):
;;
;;   racket tools/plain-manual.rkt DEST     writes into the folder DEST
;;     llms.txt     the index: what Rally is, and each page with what it is for
;;     NAME.md      a page for each public module (rally.md, rally-editor.md ...) and for each other section of the manual
;;     names.txt    every public name, its module, and whether it is settled, a line each
;;
;; Everything comes from scribblings/rally.scrbl and tools/surface.rktd; nothing here is written by hand. Loading the
;; manual runs its examples, and one that raises stops this, so the pages show only examples that work. It needs the
;; rally collection, as building the manual does.
(require racket/contract/base racket/file racket/list racket/string
         (only-in scribble/core part part-parts part-tags part-title-content content->string)
         scribble/render
         (prefix-in markdown: scribble/markdown-render)
         "surface.rkt")
(provide (contract-out [write-plain-manual! (-> path-string? void?)]))

;; A page: its file's name without .md, its title, the public module it is about or #f, and the part of the manual.
(struct page (name title module part))

(define (write-plain-manual! dest)
  (define manual (dynamic-require (build-path rally-root "scribblings" "rally.scrbl") 'doc))
  (define pages (manual-pages manual))
  (define-values (publics _problems) (surface (read-table)))
  ;; in one call, so that a reference from one page to another is resolved
  (render (map page-part pages) (map page-name pages) #:render-mixin markdown:render-mixin #:dest-dir dest)
  (for ([p (in-list pages)] #:when (page-module p))
    (define file (build-path dest (page-file p)))
    (define body (file->string file))
    (display-to-file (string-append (module-head (page-module p) publics) body) file #:exists 'truncate))
  (display-to-file (index pages) (build-path dest "llms.txt") #:exists 'truncate)
  (display-lines-to-file
   (for/list ([p (in-list publics)]) (format "~a\t~a\t~a" (public-name p) (public-facade p) (public-status p)))
   (build-path dest "names.txt") #:exists 'truncate))

(define (page-file p) (string-append (page-name p) ".md"))

;; What the manual says before its first section is a page too.
(define (manual-pages manual)
  (cons (page "overview" "Overview" #f (struct-copy part manual [parts '()]))
        (for/list ([p (in-list (part-parts manual))])
          (define title (content->string (or (part-title-content p) '())))
          (define module (part-module p))
          (page (slug (if module (symbol->string module) title)) title module p))))

;; The public module a section is about: its tag is module-rally-editor for rally/editor.
(define (part-module p)
  (for*/first ([facade (in-list (map car facades))]
               [tag (in-value (string-append "module-" (slug (symbol->string facade))))]
               #:when (member (list 'part tag) (part-tags p)))
    facade))

(define (slug s) (string-trim (regexp-replace* #rx"[^a-z0-9]+" (string-downcase s) "-") "-"))

;; (name file what-for), as the table has them
(define facades
  (cdr (assq 'facades (call-with-input-file (build-path rally-root "tools" "surface.rktd") read))))
(define (what-for module) (caddr (assq module facades)))

(define (module-head module publics)
  (define mine (filter (lambda (p) (eq? (public-facade p) module)) publics))
  (define-values (settled may-change) (partition (lambda (p) (eq? (public-status p) 'settled)) mine))
  (define (names l) (string-join (for/list ([p (in-list l)]) (format "`~a`" (public-name p))) " "))
  (string-append (format "`(require ~a)`, for ~a.\n\n" module (what-for module))
                 (format "Its names: ~a\n\n" (names settled))
                 (if (null? may-change) "" (format "Names that may still change: ~a\n\n" (names may-change)))))

;; In the form of llmstxt.org
(define (index pages)
  (define (line p)
    (format "- [~a](~a)~a\n" (page-title p) (page-file p)
            (if (page-module p) (format ": `(require ~a)`, for ~a" (page-module p) (what-for (page-module p))) "")))
  (define-values (modules others) (partition page-module pages))
  (string-append
   "# Rally\n\n"
   "> A GUI toolkit for Racket, with its own windows on macOS, Linux (GTK 4) and Windows. It draws its own controls and\n"
   "> does not use racket/gui, which cannot be loaded in the same process.\n\n"
   "A program requires only the public modules below, never another file of Rally's.\n\n"
   "## Learning\n\n" (string-append* (map line others))
   "\n## Reference, a page for each public module\n\n" (string-append* (map line modules))
   "\n## Names\n\n- [names.txt](names.txt): every public name, its module, and whether it is settled\n"))

(module+ main
  (require racket/cmdline)
  (write-plain-manual! (command-line #:args (dest) dest)))
