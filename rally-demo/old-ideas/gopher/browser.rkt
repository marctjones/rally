#lang racket/base
;; Look Around: a browser for Gopher, two lists wide. The left list is where one is, and the right side shows what the chosen line leads to.
;;
;;   racket rally-demo/old-ideas/gopher/browser.rkt [address]          without an address it lists the demos that can share
;;
;; What a program serves is shown as text and never run. The browser asks this computer only, unless one turns that off: choosing a line
;; already asks for what it leads to, and a line can lead anywhere.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/list racket/match racket/string
         "../../../rally/main.rkt" "../../../rally-kit/empty-state.rkt" (except-in "protocol.rkt" menu document search info) "cards.rkt" "records.rkt")
(provide (contract-out [struct browser ([window window?] [here signal?] [chosen signal?] [go! (-> address? any)])]
                       [open-browser (->* () ((or/c #f address?) #:programs (listof item?)) browser?)]
                       [known-programs (listof item?)]))
(struct browser (window here chosen go!))

(define known-programs (list (item 'menu "Card File" "" "127.0.0.1" cards-port #f) (item 'menu "What Follows, the register of records" "" "127.0.0.1" records-port #f)))
(define (type-icon t) (case t [(menu) 'folder] [(text) 'document] [(search) 'search] [(error) 'warning] [(other) 'question-circle] [else #f]))

;; A place is #f, for the list of programs, or an address. What is at one is 'coming, a menu, a text, or (failed why).
(struct failed (why) #:transparent)

(define (open-browser [start #f] #:programs [programs known-programs])
  (define here (signal start))
  (define chosen (signal #f))                      ; what the right side shows: an address, or #f
  (define-values (back forth) (values (signal '()) (signal '())))
  (define elsewhere? (signal #f))                  ; whether other computers may be asked
  (define said (signal ""))

  ;; ---- what is at an address, a signal for each that was asked for
  (define contents (make-hash))
  (define (at a) (hash-ref! contents a (lambda () (define s (signal 'coming)) (ask! a s) s)))
  (define (ask! a s)
    (cond [(eq? 'other (address-type a)) (signal-set! s (failed "This is neither a menu nor a text, so it is not shown."))]
          [(not (or (signal-peek elsewhere?) (this-computer? (address-host a))))
           (signal-set! s (failed (format "This leads to another computer, ~a. It was not asked: turn on Ask Other Computers first." (address-host a))))]
          [else (void (thread (lambda () (signal-post! s (with-handlers ([exn:fail? (lambda (e) (failed (exn-message e)))]) (fetch a))))))]))
  (define (forget!) (hash-clear! contents))

  ;; ---- going about
  (define (show! place)
    (with-transaction (signal-set! chosen #f) (signal-set! here place)))
  (define (go! place)
    (unless (equal? place (signal-peek here))
      (signal-update! back (lambda (l) (cons (signal-peek here) l)))
      (signal-set! forth '())
      (show! place)))
  (define ((step! from to))
    (define places (signal-peek from))
    (when (pair? places)
      (signal-update! to (lambda (l) (cons (signal-peek here) l)))
      (signal-set! from (cdr places))
      (show! (car places))))
  (define (where i) (item-address i (or (signal-peek here) (address "127.0.0.1" 70 'menu "" ""))))
  (define (leads? i) (not (memq (item-type i) '(info error))))
  (define (again!) (define c (signal-peek chosen)) (forget!) (with-transaction (signal-set! turn (add1 (signal-peek turn))) (signal-set! chosen c)))
  (define turn (signal 0))                         ; another turn asks for everything anew

  ;; ---- faces
  (define left #f)
  ;; the lines of a form, each in its box. A line that leads somewhere is a button
  (define (form-view items)
    (define lines (sort (remove-duplicates (map (lambda (i) (first (item-box i))) items)) <))        ; those that something stands on
    (define-values (tracks cells)
      (values (for/list ([_ (in-range 12)]) (fr 1))
              (for/list ([i (in-list items)])
                (match-define (list line column* width _lines) (item-box i))
                (match-define (list _ label value) (or (regexp-match #rx"^(.*?): ?(.*)$" (item-label i)) (list #f "" (item-label i))))
                (column #:gap 2 #:grid-row (index-of lines line) #:grid-column column* #:column-span width
                        (text label #:style-class 'caption)
                        (if (leads? i)
                            (text (list (text-link value (lambda () (enter! i)))) #:wrap? #t)
                            (text (if (string=? value "") "–" value) #:wrap? #t))))))
    (column #:padding 16 (grid #:columns tracks #:rows (map (lambda (_) auto) lines) #:column-gap 12 #:row-gap 12 cells)))
  (define (menu-list all name on-select on-open)
    (define-values (boxes items) (partition item-box all))
    (define rows (for/list ([i (in-list (if (null? boxes) items (dropf items blank?)))] [n (in-naturals)]) (cons n i)))
    (define l (lines-list rows name on-select on-open))
    (cond [(null? boxes) (values l l)]
          [(null? items) (define f (form-view boxes)) (values f f)]
          [else (values (column #:grow 1 (form-view boxes) l) l)]))
  (define (blank? i) (and (eq? 'info (item-type i)) (string=? "" (item-label i))))
  (define (lines-list rows name on-select on-open)
    (list-view #:grow 1 #:name name #:empty "Nothing is in here"
               #:source (list-source rows #:key car #:label (lambda (r) (item-label (cdr r))) #:icon (lambda (r) (type-icon (item-type (cdr r)))) #:enabled? (lambda (r) (leads? (cdr r))))
               #:row-height 'content
               #:row (lambda (r _selected?)
                       (define i (cdr r))
                       (row #:gap 8 #:padding 5 #:align 'center
                            (and (type-icon (item-type i)) (icon (type-icon (item-type i)) #:size 16))
                            (if (eq? 'info (item-type i)) (text (item-label i) #:wrap? #t #:grow 1 #:style-class 'secondary) (text (item-label i) #:wrap? #t #:grow 1))))
               #:on-select (lambda (r) (on-select (cdr r)))
               #:on-activate (lambda (r) (on-open (cdr r)))))
  (define (choose! i) (signal-set! chosen (and (leads? i) (where i))))
  (define (enter! i) (when (leads? i) (go! (where i))))
  ;; what is at an address: menus are lists, and whatever is opened in them becomes the place where one is
  (define (face a left?)
    (define what (at a))
    (signal-view what #:grow 1
                 (lambda (c)
                   (match c
                     ['coming (column #:padding 16 (text (format "Asking ~a…" (address-host a)) #:style-class 'secondary))]
                     [(failed why) (empty-state "Nothing to show" #:icon 'warning #:message why)]
                     [(? string?) (scroll-area #:grow 1 #:name "Text" (column #:padding 16 (text c #:wrap? #t)))]
                     [_ (define-values (shown l) (menu-list c (if left? "Here" "Leads to") (if left? choose! void) enter!))
                        (when left? (take-keys! l))
                        shown]))))
  ;; the left list has the keys as soon as it is there
  (define (take-keys! l)
    (set! left l)
    (call-soon (lambda () (when (and window (eq? l left)) (focus! l window)))))
  (define (search-face a)
    (define words (signal (address-query a)))
    (define asked (signal (and (not (string=? "" (address-query a))) a)))
    (define (look!) (define q (string-trim (signal-peek words))) (unless (string=? q "") (signal-set! asked (struct-copy address a [query q]))))
    (column #:grow 1 #:gap 6
            (row #:gap 8 #:padding 10 #:align 'center
                 (text-field words #:name "Search for" #:grow 1 #:placeholder "Words that must all be there" #:on-change (lambda (s) (signal-set! words s)) #:on-enter (lambda (_) (look!)))
                 (button "Search" #:style-class 'accent #:action look!))
            (signal-view asked #:grow 1 (lambda (a) (if a (face a #f) (column))))))
  (define (place-face a left?) (if (eq? 'search (address-type a)) (search-face a) (face a left?)))
  (define (home)
    (define-values (shown l) (menu-list programs "Here" choose! enter!))
    (take-keys! l)
    shown)

  ;; ---- what a person can do
  (define go-back (action 'back "&Back" #:icon 'arrow-left #:keys '((meta #\[)) #:enabled? (signal-map pair? back) #:run (step! back forth)))
  (define go-forth (action 'forward "&Forward" #:icon 'arrow-right #:keys '((meta #\])) #:enabled? (signal-map pair? forth) #:run (step! forth back)))
  (define go-home (action 'home "&Programs" #:icon 'home #:keys '((meta shift #\h)) #:run (lambda () (go! #f))))
  (define reload (action 'reload "&Ask Again" #:icon 'arrow-clockwise #:keys '((meta #\r)) #:run again!))
  (define others (action 'elsewhere "Ask &Other Computers" #:icon 'globe #:checked? elsewhere? #:run (lambda () (signal-update! elsewhere? not) (again!))))
  (define copy-text
    (action 'copy-page "&Copy the Text" #:icon 'copy
            #:enabled? (computed (lambda () (define a (signal-ref chosen)) (signal-ref turn) (if (and a (not (eq? 'search (address-type a))) (string? (signal-ref (at a)))) #t (off-because "Choose a text first"))))
            #:run (lambda () (set-clipboard-text! (signal-peek (at (signal-peek chosen)))))))
  (define typed (signal-map (lambda (a) (if a (address->string a) "")) here))
  (define address-field
    (text-field typed #:name "Address" #:grow 1 #:placeholder "gopher://127.0.0.1:7070/"
                #:on-enter (lambda (s) (define a (string->address s)) (if a (begin (signal-set! said "") (go! a)) (signal-set! said "That is no Gopher address. One looks like gopher://127.0.0.1:7070/")))))
  (define middle (signal-map cons here turn))
  (define right (signal-map cons chosen turn))
  (define window #f)
  (set! window
    (open-window
     (column
      (toolbar #:name "Go" go-back go-forth go-home reload 'separator copy-text others)
      (row #:padding 8 #:gap 8 #:align 'center address-field)
      (split-pane #:grow 1 #:position 380 #:min 240
                  (signal-view middle #:grow 1 (lambda (p) (set! left #f) (if (car p) (place-face (car p) #t) (home))))
                  (signal-view right #:grow 1
                               (lambda (p) (if (car p) (place-face (car p) #f)
                                               (empty-state "Choose a line" #:icon 'arrow-left #:message "What it leads to shows here. Return or a double click goes there.")))))
      (row #:padding 6 (text said #:live 'polite #:grow 1 #:style-class 'secondary)))
     #:title "Look Around" #:width 980 #:height 620))
  (set-menu-bar! (menu-bar (bar-menu "&Edit" (edit-menu #:commands '(cut copy paste select-all)) copy-text)
                           (bar-menu "&Go" go-back go-forth go-home menu-separator reload others)))
  (browser window here chosen go!))

(module+ main
  (require racket/cmdline)
  (define start (command-line #:program "browser" #:args ([address #f])
                              (and address (or (string->address address) (raise-user-error "That is no Gopher address. One looks like gopher://127.0.0.1:7070/")))))
  (set-app-name! "Look Around")
  (void (call-now (lambda () (open-browser start))))
  (wait-for-windows))
