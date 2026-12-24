#lang racket/base
;; What is published with a release (rally #387), as one folder of files to put at a fixed address:
;;
;;   RALLY_HOST=headless racket rally-tools/manual-site.rkt DEST
;;     index.html              the manuals, each with what it is
;;     rally/index.html ...    Rally's manual and those of the packages that come with it, linked to each other and to
;;                             docs.racket-lang.org for Racket's own
;;     llms.txt, *.md ...      the same manuals as plain Markdown (plain-manual.rkt)
;;
;; It runs the manuals' examples, and stops when one raises. It needs what building the manuals does: the rally collection,
;; and a Racket with its documentation installed, for the links to it.
(require racket/contract/base racket/file racket/string
         scribble/render setup/xref
         (prefix-in html: scribble/html-render)
         "plain-manual.rkt")
(provide (contract-out [write-manual-site! (-> path-string? void?)]))

(define racket-docs "https://docs.racket-lang.org/")
(define all-manuals
  (cons '("rally" "the toolkit: how to start, and every public module" "rally/scribblings/rally.scrbl") package-manuals))

(define (write-manual-site! dest)
  (make-directory* dest)
  (render (for/list ([m (in-list all-manuals)]) (manual-of (caddr m))) (map car all-manuals)
          #:render-mixin (lambda (%) (html:render-multi-mixin (html:render-mixin %)))
          #:dest-dir dest #:xrefs (list (load-collections-xref)) #:redirect-main racket-docs #:quiet? #t)
  (share-styles! dest)
  (write-plain-manual! dest)
  (display-to-file (front-page) (build-path dest "index.html") #:exists 'truncate))

;; The renderer writes the style sheets and scripts beside the first manual only, and every manual's pages ask for them
;; in their own folder.
(define (share-styles! dest)
  (define first-manual (build-path dest (caar all-manuals)))
  (for* ([file (in-list (directory-list first-manual))]
         #:when (regexp-match? #rx"[.](css|js)$" (path->string file))
         [m (in-list (cdr all-manuals))])
    (define to (build-path dest (car m) file))
    (unless (file-exists? to) (copy-file (build-path first-manual file) to))))

(define (front-page)
  (string-append
   "<!doctype html>\n<html lang=\"en\">\n<meta charset=\"utf-8\">\n<meta name=\"viewport\" content=\"width=device-width\">\n"
   "<title>Rally's manuals</title>\n"
   "<style>:root { color-scheme: light dark } body { font: 1.1rem/1.5 system-ui, sans-serif; max-width: 40rem; margin: 3rem auto; padding: 0 1rem }</style>\n"
   "<h1>Rally</h1>\n<p>A GUI toolkit for Racket, on macOS, Linux and Windows.</p>\n<ul>\n"
   (string-append* (for/list ([m (in-list all-manuals)])
                     (format "<li><a href=\"~a/index.html\">~a</a>: ~a</li>\n" (car m) (car m) (string-replace (cadr m) "`" ""))))
   "</ul>\n<p>For a language model, or to read as plain text: <a href=\"llms.txt\">llms.txt</a>.</p>\n</html>\n"))

(module+ main
  (require racket/cmdline)
  (write-manual-site! (command-line #:args (dest) dest)))
