#lang racket/base
;; The gallery's page of views from other code: five add-ons in one window, each under an owner of its own. One works, one fails when it
;; is used, one takes too long and is ended, one pastes unasked and is refused, and one cannot make its view. The program hears of each by name, and goes on.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/transfer.rkt" "../../rally/owners.rkt" (only-in "../../rally/test.rkt" headless-root))
(provide (contract-out [add-on-pages (listof page?)]
                       [add-on-invoker invoker/c]))

;; What an add-on may take for one call, in ms. The slow one's work takes ten seconds.
(define limit 500)

;; ---- the add-ons: code that the program did not write -------------------------------------------------

(define (notes)
  (define draft (signal "")) (define kept (signal '("Ring Ada")))
  (define (keep!)
    (unless (string=? (string-trim (signal-peek draft)) "")
      (signal-update! kept (lambda (l) (append l (list (signal-peek draft)))))
      (signal-set! draft "")))
  (column #:gap 6
          (row #:gap 6
               (text-field draft #:key 'draft #:name "New note" #:grow 1 #:on-change (lambda (s) (signal-set! draft s)))
               (button "Keep" #:key 'keep #:action keep!))
          (text #:key 'kept (signal-map (lambda (l) (string-join l ", ")) kept))))

(define (weather)
  (row #:align 'center #:gap 6
       (button "Look it up" #:key 'fail #:action (lambda () (error 'weather "no forecast for today")))
       (text "fails" #:style-class 'secondary)))

(define (sums)
  (define said (signal "takes ten seconds"))
  (define (work!)
    (define end (+ (current-inexact-monotonic-milliseconds) 10000))
    (let loop () (when (< (current-inexact-monotonic-milliseconds) end) (loop)))
    (signal-set! said "done"))
  (row #:align 'center #:gap 6 (button "Add it all up" #:key 'hang #:action work!) (text said #:style-class 'secondary)))

;; It takes what the person pastes. Its button would take what is on the clipboard unasked; the program does not let it.
(define (stamps)
  (define album (text-field "" #:key 'album #:name "Album" #:placeholder "Paste here" #:grow 1))
  (row #:align 'center #:gap 6
       album
       (button "Take the clipboard" #:key 'take #:focus-on-press? #f
               #:action (lambda () (focus! album) (fire! album (make-edit-event 'paste))))))

(define (map-view) (error 'map-view "the map is missing"))

(define add-ons (list (cons "Notes" notes) (cons "Weather" weather) (cons "Sums" sums) (cons "Stamps" stamps) (cons "Map" map-view)))

;; ---- the program --------------------------------------------------------------------------------------

;; What the program was told of its add-ons, newest first.
(define told (signal '()))

;; What an add-on's element may paste is what the person pastes into it. The program's own may paste as they like.
(define (add-on-pastes el who)
  (define o (element-owner el))
  (define may? (or (not o) (eq? who 'person)))
  (unless may? (signal-update! told (lambda (l) (cons (format "~a, paste: not asked for, and refused" (owner-name o)) l))))
  may?)

;; The program's invoker: what an owner's code raises goes on the page's list, and everything else to the log as ever.
(define (add-on-invoker thunk default i)
  (define o (invocation-owner i))
  (define (tell! e)
    (define what (cond [(exn:break? e) "took too long, and was ended"] [(exn? e) (exn-message e)] [else (format "~a" e)]))
    (define line (format "~a, ~a: ~a" (owner-name o) (or (invocation-name i) (invocation-kind i)) what))
    (define (add l) (take (cons line l) (min 50 (add1 (length l)))))
    ;; a layout or a painter must not change what is shown while it is being made
    (if (memq (invocation-kind i) '(layout paint semantics))
        (signal-post! told (add (signal-peek told)))
        (signal-update! told add))
    default)
  (if o
      (with-handlers ([void tell!]) (thunk))
      (guarded-invoker thunk default i)))

(define (add-on-view name make owners!)
  (define o (make-owner name #:limit limit))
  (owners! o)
  (define view (owned-view o make))
  (section name (if (owned-view-made? view) view (text "This add-on has no view to show." #:style-class 'secondary))))

(define (view)
  (set-paste-check! add-on-pastes)
  (define owners '())
  (define running? (signal #t))
  (define (start) (apply column #:gap 14 (for/list ([a (in-list add-ons)]) (add-on-view (car a) (cdr a) (lambda (o) (set! owners (cons o owners)))))))
  (define round (signal 0))
  (define (stop!) (for-each close-owner! owners) (set! owners '()) (signal-set! running? #f))
  (define views (signal-view round (lambda (_) (start))))
  ;; made now and not in the next layout, where what an add-on does wrong could not be put on the list
  (define (make-now!) (void (signal-view-child views)))
  (define (again!) (stop!) (signal-set! running? #t) (signal-update! round add1) (make-now!))
  (signal-set! told '())
  (make-now!)
  (row #:grow 1 #:gap 24 #:padding 4
       (column #:grow 1 #:gap 14
               views
               (row #:gap 8
                    (button "Stop the add-ons" #:key 'stop #:enabled? running? #:action stop!)
                    (button "Start them again" #:key 'again #:action again!)))
       (column #:grow 1 #:gap 6
               (text "What the program was told" #:style-class 'heading)
               (list-view #:key 'told #:name "What the program was told" #:grow 1
                          #:source (signal-map (lambda (l) (list-source (range (length l)) #:label (lambda (n) (list-ref l n)))) told)))))

;; The checks call the page's code as the gallery does.
(define-syntax-rule (as-program body ...) (parameterize ([current-invoker add-on-invoker]) body ...))

(define add-ons-page
  (page 'add-ons "Views from other code" #:icon 'apps-list
        #:about "Five add-ons, each with an owner. What one does wrong is told with its name, and the window goes on."
        #:view (lambda () (as-program (view)))
        #:checks
        (list
         (check "an add-on that works does so as if it were the program's"
                (lambda (hl el)
                  (as-program
                   (focus-on! hl (part el 'draft)) (type! hl "Buy ink") (click! hl (part el 'keep)))
                  (expect "the notes" (said el 'kept) "Ring Ada, Buy ink")))
         (check "one that cannot make its view, and one that raises, are told of by name"
                (lambda (hl el)
                  (expect "at first" (signal-peek told) '("Map, make-view: map-view: the map is missing"))
                  (as-program (click! hl (part el 'fail)))
                  (expect "then" (first (signal-peek told)) "Weather, action: weather: no forecast for today")))
         (check "a paste that nobody asked for is refused, and the person's is done"
                (lambda (hl el)
                  (parameterize ([current-clipboard (memory-clipboard "a stamp")])
                    (as-program (click! hl (part el 'take)))
                    (expect "taken" (text-field-value (part el 'album)) "")
                    (expect "told" (first (signal-peek told)) "Stamps, paste: not asked for, and refused")
                    (as-program (focus-on! hl (part el 'album)) (press! (headless-root hl) #\v #:mods '(meta))))
                  (expect "pasted" (text-field-value (part el 'album)) "a stamp")))
         (check "none that is stopped runs any more, and started again each does"
                (lambda (hl el)
                  (define (use!) (as-program (click! hl (part el 'fail))))
                  (click! hl (part el 'stop)) (use!)
                  (expect "told of" (length (signal-peek told)) 1)
                  (as-program (click! hl (part el 'again)))
                  (use!)
                  (expect "told of again" (length (signal-peek told)) 3))))))

(define add-on-pages (list add-ons-page))
