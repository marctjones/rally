#lang racket/base
;; The gallery's page of a web page in a window of its own (rally #673): a help page that the program has as text, and one from the web.
(require racket/contract/base "page.rkt" "../../rally/main.rkt" "../../rally/web-page.rkt")
(provide (contract-out [web-page-pages (listof page?)]))

(define site "https://docs.racket-lang.org/")
(define help #<<PAGE
<!doctype html><meta name=color-scheme content="light dark"><title>Help</title>
<style>body { font: 1rem/1.6 system-ui, sans-serif; max-width: 36em; margin: 2em auto; padding: 0 1.5em } h1 { font-size: 1.6em } nav { border-bottom: 1px solid #8886; padding-bottom: 1em }
kbd { border: 1px solid #8888; border-radius: 4px; padding: 1px 6px } td { padding: 4px 16px 4px 0 }</style>
<h1>Help for the gallery</h1>
<nav><a href="#keys">Keys</a> &middot; <a href="#more">More to read</a></nav>
<p>This page is a text in the program. The system's web view shows it, in a window and a process of its own.</p>
<h2 id=keys>Keys</h2>
<table><tr><td><kbd>Tab</kbd><td>the next control<tr><td><kbd>Space</kbd><td>presses it<tr><td><kbd>Esc</kbd><td>closes a menu or a dialog</table>
<h2 id=more>More to read</h2>
<p><a href="https://docs.racket-lang.org/">Racket's manual</a> is a site that this page may go to. <a href="https://example.org/">This one</a> is not: the program is told, and says so.</p>
PAGE
  )

(define (view)
  (define shown (signal #f))        ; the web-page that was opened last
  (define refused (signal #f))
  (define state (computed (lambda () (define p (signal-ref shown)) (and p (signal-ref (web-page-state p))))))
  (define up? (signal-map (lambda (s) (and (memq s '(opening open)) #t)) state))
  (define (show! open)
    (signal-set! refused #f)
    (signal-set! shown (open (lambda (address) (signal-set! refused address)))))
  (define said
    (computed
     (lambda ()
       (define elsewhere (signal-ref refused))
       (case (signal-ref state)
         [(#f) "No page is open."]
         [(opening) "The page is coming."]
         [(open) (if elsewhere (format "The page wanted to go to ~a, and may not." elsewhere) "The page is open in its own window.")]
         [(browser) (format "Your browser has it: ~a." (web-page-problem (signal-ref shown)))]
         [(closed) "The page was closed."]
         [else (format "No page: ~a." (web-page-problem (signal-ref shown)))]))))
  (define all
    (column #:gap 12 #:padding 4 #:align 'start
            (text "A web page has a window and a process of its own, with the system's web view. It can't reach the program, and goes only to the sites that the program names." #:wrap? #t #:style-class 'secondary)
            (row #:gap 8
                 (button "Open the Help" #:key 'help #:enabled? (signal-map not up?)
                         #:action (lambda () (show! (lambda (hear) (open-web-text help #:title "Help" #:width 640 #:height 560 #:sites (list site) #:on-refused hear)))))
                 (button "Open Racket's Manual" #:key 'site #:enabled? (signal-map not up?)
                         #:action (lambda () (show! (lambda (hear) (open-web-page site #:title "Racket's Manual" #:on-refused hear)))))
                 (button "To the Front" #:key 'front #:enabled? up? #:action (lambda () (web-page-front! (signal-peek shown))))
                 (button "Close" #:key 'close #:enabled? up? #:action (lambda () (web-page-close! (signal-peek shown)))))
            (text said #:key 'said #:wrap? #t #:live 'polite)))
  (while-attached! all (lambda () (lambda () (define p (signal-peek shown)) (when p (web-page-close! p)))))
  all)

(define web-page-page
  (page 'web-page "A web page" #:icon 'globe #:about "A page of the web, or one that the program has as text, in a window of its own."
        #:view view
        #:checks
        (list
         ;; no check opens a page, since the gallery runs them on a person's screen: rally-tests/rally-web-page-test.rkt does
         (check "no page is open before one is asked for"
                (lambda (_hl el)
                  (expect "said" (said el 'said) "No page is open.")
                  (for ([key '(help site)]) (expect "it can be opened" (property (part el key) 'enabled?) #t))
                  (for ([key '(front close)]) (expect "there is none" (property (part el key) 'enabled?) #f)))))))
(define web-page-pages (list web-page-page))
