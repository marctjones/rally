#lang racket/base
;; The manual as plain Markdown, for a language model or anyone who reads without a browser (rally #370):
;;
;;   racket tools/plain-manual.rkt DEST     writes into the folder DEST
;;     llms.txt     the index: what Rally is, and each page with what it is for
;;     NAME.md      a page for each section of the manual; a public module's (rally.md, rally-editor.md ...) begins with its
;;                  names. A module with many sections has a page for each of them too (rally-actions.md)
;;     names.txt    every public name, its module, and whether it is settled, a line each
;;
;; Everything comes from scribblings/rally.scrbl, the text model's own manual, whose names rally/editor provides, and
;; tools/surface.rktd; nothing here is written by hand. Loading the
;; manual runs its examples, and one that raises stops this, so the pages show only examples that work. It needs the
;; rally collection, as building the manual does.
(require racket/contract/base racket/file racket/list racket/string
         (only-in scribble/core part part-parts part-tags part-title-content content->string)
         scribble/render
         (prefix-in markdown: scribble/markdown-render)
         "surface.rkt")
(provide (contract-out [write-plain-manual! (-> path-string? void?)]))

;; A page: its file's name without .md, its title, the public modules it is about, the part of the manual it shows, and
;; the pages of the part's own sections, when they are not in it.
(struct page (name title modules part sections))

(define (write-plain-manual! dest)
  (define pages (manual-pages (manual-of "scribblings" "rally.scrbl")))
  (define text-model (manual-page "text-model" (manual-of "rally-text" "scribblings" "rally-text.scrbl")))
  (define all (append-map (lambda (p) (cons p (page-sections p))) (append pages (list text-model))))
  (define twice (check-duplicates (map page-name all)))
  (when twice (error 'plain-manual "two pages would be called ~a.md" twice))
  (define-values (publics _problems) (surface (read-table)))
  ;; in one call, so that a reference from one page to another is resolved
  (render (map page-part all) (map page-name all) #:render-mixin markdown:render-mixin #:dest-dir dest)
  (for ([p (in-list all)])
    (define file (build-path dest (page-file p)))
    (define-values (title body) (split-title (clean (file->string file))))
    (display-to-file (string-append title (string-append* (for/list ([m (in-list (page-modules p))]) (module-names m publics)))
                                    body (contents p))
                     file #:exists 'truncate))
  (display-to-file (index pages text-model) (build-path dest "llms.txt") #:exists 'truncate)
  (display-lines-to-file
   (for/list ([p (in-list publics)]) (format "~a\t~a\t~a" (public-name p) (public-facade p) (public-status p)))
   (build-path dest "names.txt") #:exists 'truncate))

(define (manual-of . file) (dynamic-require (apply build-path rally-root file) 'doc))

(define (page-file p) (string-append (page-name p) ".md"))

;; What the renderer leaves that a reader has no use for: blanks at the ends of a code block's lines, zero-width spaces
;; round what is emphasized, and a package's address after a (require ...).
(define (clean text)
  (for/fold ([text text]) ([r (in-list '([#px"\u200B" ""] [#rx" package: \\[[^]\n]*\\]\\([^)\n]*\\)" ""] [#px"(?m:[ \t]+$)" ""] [#px"(?m:^ \\(require )" "(require "]))])
    (regexp-replace* (car r) text (cadr r))))
(define (split-title text)
  (define at (cdar (or (regexp-match-positions #rx"^# [^\n]*\n+" text) '((0 . 0)))))
  (values (substring text 0 at) (substring text at)))

;; What the manual says before its first section is a page too.
(define (manual-pages manual)
  (cons (page "overview" "Overview" '() (without-parts manual) '())
        (for/list ([p (in-list (part-parts manual))])
          (define module (part-module p))
          (define name (slug (if module (symbol->string module) (title-of p))))
          (define modules (filter values (cons module (map part-module (part-parts p)))))
          (if (and module (> (length (part-parts p)) most-sections))
              (manual-page name p modules)
              (page name (title-of p) modules p '())))))
(define most-sections 12)   ; in a page about a module

;; A page for what is said before a part's first section, and one for each of its sections
(define (manual-page name p [modules '()])
  (page name (title-of p) modules (without-parts p)
        (for/list ([q (in-list (part-parts p))]) (page (string-append name "-" (slug (title-of q))) (title-of q) '() q '()))))
(define (without-parts p) (struct-copy part p [parts '()]))
(define (title-of p) (content->string (or (part-title-content p) '())))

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

(define (module-names module publics)
  (define mine (filter (lambda (p) (eq? (public-facade p) module)) publics))
  (define-values (settled may-change) (partition (lambda (p) (eq? (public-status p) 'settled)) mine))
  (define (names what l)
    (if (null? l) "" (format "~a: ~a\n\n" what (string-join (for/list ([p (in-list l)]) (format "`~a`" (public-name p))) " "))))
  (string-append (format "`(require ~a)`, for ~a.\n\n" module (what-for module))
                 (names "Settled names" settled) (names "Names that may still change" may-change)))

(define (link p) (format "[~a](~a)" (page-title p) (page-file p)))
(define (contents p)
  (if (null? (page-sections p)) "" (string-append* "\n## Sections\n\n" (for/list ([s (in-list (page-sections p))]) (format "- ~a\n" (link s))))))

;; In the form of llmstxt.org
(define (index pages text-model)
  (define (line p)
    (string-append* (format "- ~a~a\n" (link p)
                            (if (null? (page-modules p)) "" (string-append ": " (string-join (map require-line (page-modules p)) "; "))))
                    (for/list ([s (in-list (page-sections p))]) (format "  - ~a\n" (link s)))))
  (define (require-line m) (format "`(require ~a)`, for ~a" m (what-for m)))
  (define-values (others modules) (partition (lambda (p) (null? (page-modules p))) pages))
  (string-append
   "# Rally\n\n"
   "> A GUI toolkit for Racket, with its own windows on macOS, Linux (GTK 4) and Windows. It draws its own controls and\n"
   "> does not use racket/gui, which cannot be loaded in the same process.\n\n"
   "A program requires only the public modules below, never another file of Rally's.\n\n"
   "## Learning\n\n" (string-append* (map line others))
   "\n## Reference, by public module\n\n" (string-append* (map line modules))
   "\n## The text model, whose names `rally/editor` provides\n\n" (line text-model)
   "\n## Names\n\n- [names.txt](names.txt): every public name, its module, and whether it is settled\n"))

(module+ main
  (require racket/cmdline)
  (write-plain-manual! (command-line #:args (dest) dest)))
