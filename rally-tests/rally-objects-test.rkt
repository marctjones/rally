#lang racket/base
;; What is shown, linked to the thing it stands for (rally #647; docs/DESIGN.md section 11), through the public modules, as a program
;; and an extension of it would use it: found in a grid, a list, a text, a canvas and a label; the menu by the thing; a question that
;; is answered by pointing; and what an owner's code is told.
(require rackunit racket/list racket/string rally
         (only-in rally/owners call-as-owner current-owner make-owner owned-view)
         (only-in rally/grid grid-source grid-view)
         rally/objects (except-in rally/element text-run) (only-in rally/draw fill-rect!) (only-in rally/editor text-view text-view-document text-view-range-rects text-view-dispatch! text-document)
         (only-in rally/text make-transaction changes-single editor-state-length)
         (except-in rally/test text-run) (only-in "../rally/private/runtime/accessibility-bridge.rkt" attach-accessibility! accessibility-update-nodes))

(struct person (name room) #:transparent)
(struct job (title) #:transparent)
(define ada (person "Ada" 12)) (define ben (person "Ben" 14)) (define clara (person "Clara" 9))
(define lease (job "Lease"))

;; A grid of names, a note that names two people, a drawing with one, and a label with one
(define (desk #:people [people (signal (list ada ben clara))] #:note-objects [note-objects values] #:extra [extra '()] #:menu [menu #f])
  (define (at r) (list-ref (signal-peek people) r))
  (define grid
    (grid-view #:key 'grid #:name "People" #:height 120
               #:source (grid-source #:rows (lambda () (length (signal-peek people))) #:columns (lambda () 1) #:cell (lambda (r c) (person-name (at r)))
                                     #:presents (lambda (r c) (at r)) #:revision people)))
  (define note
    (text-view (text-document "Ask Ben about Lease") #:key 'note #:name "Note" #:height 60
               #:objects (lambda (el)
                           (note-objects
                            (for*/list ([m (in-list (list (list 4 7 ben) (list 14 19 lease)))] [b (in-list (text-view-range-rects el (car m) (cadr m)))])
                              (object-mark (caddr m) (if (person? (caddr m)) "Ben" "Lease") b))))))
  (define drawing
    (canvas (lambda (g w h look) (fill-rect! g "#336699" 10 10 80 20)) #:key 'drawing #:name "Drawing" #:height 50
            #:objects (lambda (el) (list (object-mark clara "Clara" (rect 10 10 80 20))))))
  (values (apply column #:object-menu menu grid note drawing (text "Ada, in charge" #:key 'label #:presents ada) extra) people))
(define (show view #:w [w 400] #:h [h 420])
  (define hl (make-headless view #:width w #:height h #:theme light-theme)) (headless-frame! hl) hl)
(define (desk-shown) (define-values (view people) (desk)) (show view))
(define (middle s) (let ([b (shown-object-bounds s)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))
(define (places hl v) (shown-objects (headless-root hl) (lambda (x) (eq? x v))))
(define (click! hl s) (define-values (x y) (middle s)) (headless-click! hl x y) (headless-frame! hl))
(define (right-click! hl s) (define-values (x y) (middle s)) (headless-right-click! hl x y) (headless-frame! hl))
(define (overlay-nodes hl) (append-map accessibility-nodes (root-overlays (headless-root hl))))
(define (named hl role)
  (let walk ([ns (overlay-nodes hl)])
    (append* (for/list ([n (in-list ns)]) (append (if (eq? (accessibility-node-role n) role) (list n) '()) (walk (accessibility-node-children n)))))))
(define (names hl role) (map accessibility-node-name (named hl role)))
(define (ask! hl accepts? #:more [more #f])
  (define got '())
  (ask-for-object! (headless-root hl) accepts? #:prompt "Whose?" #:on-answer (lambda (v) (set! got (cons v got))) #:more more)
  (headless-frame! hl)
  (lambda () (reverse got)))

;; ---- finding ------------------------------------------------------------------------------------------

(test-case "a thing is found wherever it shows, and only while it is in sight"
  (define hl (desk-shown)) (define r (headless-root hl))
  (check-equal? (length (places hl ada)) 2 "a cell and a label")
  (check-equal? (length (places hl ben)) 2 "a cell and a text")
  (check-equal? (length (places hl clara)) 2 "a cell and a drawing")
  (for* ([v (list ada ben clara)] [s (places hl v)])
    (define-values (x y) (middle s))
    (check-eq? (shown-object-value (shown-object-at r x y)) v (shown-object-name s)))
  (check-false (shown-object-at r 390 415))
  (check-equal? (map (lambda (v) (length (places (let-values ([(view people) (desk)]) (show view #:h 130)) v))) (list ada clara)) '(1 1) "a window that ends above the drawing")
  (define-values (view people) (desk)) (define hl2 (show view))
  (signal-set! people (list ada)) (headless-frame! hl2)
  (check-equal? (length (places hl2 ben)) 1 "the text alone"))

(test-case "a text's things follow it as it is typed in"
  (define at '((4 7)))
  (define v (text-view (text-document "Ask Ben") #:objects (lambda (el) (for*/list ([m at] [b (text-view-range-rects el (car m) (cadr m))]) (object-mark ben "Ben" b)))))
  (define hl (show v))
  (define before (rect-x (shown-object-bounds (first (places hl ben)))))
  (text-view-dispatch! v (make-transaction (text-view-document v) #:changes (changes-single 7 0 0 "Please "))) (set! at '((11 14)))
  (headless-frame! hl)
  (check-true (> (rect-x (shown-object-bounds (first (places hl ben)))) before)))

(test-case "what is no list of object-marks is an error of the program's, and the rest is still found"
  (define told '())
  (define-values (view people) (desk #:note-objects (lambda (_) 'nonsense)))
  (parameterize ([current-invoker (lambda (thunk default i) (with-handlers ([exn:fail? (lambda (e) (set! told (cons (exn-message e) told)) default)]) (thunk)))])
    (define hl (show view))
    (check-equal? (length (places hl ben)) 1))
  (check-true (ormap (lambda (m) (string-contains? m "object-marks")) told)))

(test-case "a reader and a door are told the names of what a canvas shows, not twice those of a text, and never a value"
  (define-values (view people) (desk))
  (show view)
  (define said (format "~s" (accessibility-tree* view)))
  (check-regexp-match #rx"label \"Clara\"" said)
  (check-equal? (length (regexp-match* #rx"\"Lease\"" said)) 0)
  (check-false (regexp-match? #rx"person" said)))

;; ---- the menu -----------------------------------------------------------------------------------------

(define (person-menu v) (and (person? v) (list (action 'write "Write a letter" #:run void))))
(test-case "the menu is the thing's, and the element's own entries stand under it"
  (define-values (view people) (desk #:extra (list (text "Ben again" #:presents ben #:context-menu (list (action 'own "Own" #:run void)))) #:menu person-menu))
  (define hl (show view))
  (for ([v (list ada ben clara)])
    (for ([s (places hl v)]) (right-click! hl s) (check-equal? (first (names hl 'menu-item)) "Write a letter") (headless-key! hl 'escape)))
  (right-click! hl (last (places hl ben)))
  (check-equal? (names hl 'menu-item) '("Write a letter" "Own"))
  (headless-key! hl 'escape)
  (right-click! hl (first (places hl lease)))
  (check-false (member "Write a letter" (names hl 'menu-item))))

(test-case "the keyboard's menu is that of the cell it is on"
  (define asked #f)
  (define-values (view people) (desk #:menu (lambda (v) (set! asked v) (person-menu v))))
  (define hl (show view)) (define r (headless-root hl))
  (click! hl (first (places hl ben)))
  (check-eq? (shown-object-value (focused-object r)) ben)
  (headless-key! hl 'f10 #:mods '(shift))
  (check-eq? asked ben))

;; ---- asking -------------------------------------------------------------------------------------------

(test-case "a question takes a thing that is pressed, wherever it shows, and nothing else"
  (for ([i 2])
    (define hl (desk-shown)) (define got (ask! hl person?))
    (check-true (asking-for-object? (headless-root hl)))
    (click! hl (first (places hl lease))) (check-equal? (got) '())
    (click! hl (list-ref (places hl clara) i)) (check-equal? (got) (list clara))
    (check-false (asking-for-object? (headless-root hl))) (check-equal? (root-overlays (headless-root hl)) '())))
(test-case "by the arrows and Return, by its first letters, and by a reader's press"
  (define (answer do) (define hl (desk-shown)) (define got (ask! hl person?)) (do hl) (got))
  (check-equal? (answer (lambda (hl) (headless-key! hl 'down) (headless-key! hl 'down) (headless-key! hl #\return))) (list ben))
  (check-equal? (answer (lambda (hl) (headless-key! hl #\c) (headless-key! hl #\return))) (list clara))
  (check-equal? (answer (lambda (hl)
                          (define n (findf (lambda (n) (equal? (accessibility-node-name n) "Clara")) (named hl 'list-box-option)))
                          ((hash-ref (accessibility-node-actions n) 'press) #f))) (list clara))
  (check-equal? (answer (lambda (hl) (headless-key! hl #\return))) '() "nothing is on yet"))
(test-case "Escape, Cancel and a second question"
  (define hl (desk-shown)) (define got (ask! hl person?))
  (headless-key! hl 'escape) (check-equal? (got) '(#f)) (check-false (asking-for-object? (headless-root hl)))
  (define first-one (ask! hl person?)) (define second-one (ask! hl job?))
  (click! hl (first (places hl lease)))
  (check-equal? (first-one) '()) (check-equal? (second-one) (list lease)))
(test-case "more ends the question without an answer, and is the program's"
  (define listed 0)
  (define hl (desk-shown)) (define got (ask! hl person? #:more (action 'list "From a list" #:run (lambda () (set! listed (add1 listed))))))
  (define b (findf (lambda (n) (equal? (accessibility-node-name n) "From a list")) (named hl 'button)))
  (define at (accessibility-node-bounds b)) (headless-click! hl (+ 5 (rect-x at)) (+ 5 (rect-y at)))
  (check-equal? listed 1) (check-equal? (got) '()) (check-false (asking-for-object? (headless-root hl))))
(test-case "what goes away while it is asked can't be chosen any more"
  (define-values (view people) (desk)) (define hl (show view)) (define got (ask! hl person?))
  (define clara-at (first (places hl clara)))
  (headless-key! hl #\b) (signal-set! people (list ben ada)) (headless-frame! hl) (headless-frame! hl)
  (check-equal? (length (names hl 'list-box-option)) 5)
  (click! hl clara-at) (check-equal? (got) '())
  (headless-key! hl #\return) (check-equal? (got) (list ben) "the one that was on still is, in its new place"))
(test-case "the window scrolls while it is asked"
  (define people (for/list ([i 100]) (person (format "P~a" i) i)))
  (define hl (show (list-view #:key 'l #:name "All" #:height 200 #:source (list-source people #:label person-name)) #:h 200))
  (define got (ask! hl person?))
  (define before (names hl 'list-box-option))
  (root-pointer! (headless-root hl) 'wheel 100 150 #:dy 20) (headless-frame! hl) (headless-frame! hl)
  (check-false (equal? before (names hl 'list-box-option))))
(test-case "a reader that is attached is told of what changes while it is asked, and the window comes to rest"
  (define-values (view people) (desk)) (define hl (show view)) (define r (headless-root hl)) (define said '())
  (attach-accessibility! r (lambda (u) (set! said (append (map accessibility-node-name (accessibility-update-nodes u)) said))))
  (ask! hl person?) (check-not-false (member "3 to choose from" said))
  (headless-key! hl 'escape) (headless-frame! hl) (headless-frame! hl) (check-false (root-needs-frame? r))
  (set! said '()) (signal-set! people (list (person "Dora" 1))) (headless-frame! hl)
  (check-not-false (member "Dora" said)))

(test-case "the question is where it covers fewer of the things"
  (define (banner-at view) (define hl (show view #:h 200)) (ask! hl person?)
    (rect-y (accessibility-node-bounds (findf (lambda (n) (equal? (accessibility-node-name n) "Cancel")) (named hl 'button)))))
  (check-true (> (banner-at (column (text "Ada, up here in a long line across the window" #:presents ada))) 100))
  (check-true (< (banner-at (column (text "Nobody") )) 100)))

;; ---- an owner's code -----------------------------------------------------------------------------------

(test-case "an owner's code sees nothing of the window, and may ask only what the program lets it"
  (define hl (desk-shown)) (define r (headless-root hl)) (define o (make-owner "Notes add-on")) (define seen '())
  (define-syntax-rule (refused e) (check-exn #rx"Notes add-on" (lambda () (call-as-owner o (lambda () e)))))
  (refused (shown-objects r)) (refused (shown-object-at r 10 10)) (refused (focused-object r)) (refused (allow-asking-for! o person?))
  (refused (ask! hl (lambda (v) (set! seen (cons v seen)) #f)))
  (refused (ask! hl person?))
  (check-equal? seen '())
  (allow-asking-for! o person?)
  (check-exn #rx"Other" (lambda () (call-as-owner (make-owner "Other") (lambda () (ask! hl person?)))))
  (define by #f) (define got #f)
  (call-as-owner o (lambda () (ask-for-object! r person? #:prompt "Whose?" #:on-answer (lambda (v) (set! got v) (set! by (current-owner))))))
  (headless-frame! hl) (click! hl (first (places hl ben)))
  (check-eq? got ben) (check-eq? by o))
(test-case "an owner's own menu is for what its view shows, and runs as it"
  (define o (make-owner "Notes add-on")) (define told '())
  (define (its v) (set! told (cons (cons v (current-owner)) told)) (list (action 'its "Its own" #:run void)))
  (define-values (view people) (desk #:menu person-menu #:extra (list (owned-view o (lambda () (column #:object-menu its (text "Ben, by the add-on" #:presents ben)))))))
  (define hl (show view))
  (right-click! hl (first (places hl ben))) (check-equal? told '()) (headless-key! hl 'escape)
  (right-click! hl (last (places hl ben))) (check-equal? (first (names hl 'menu-item)) "Its own") (check-equal? told (list (cons ben o))))
(test-case "over an owner's view the menu is the program's"
  (define o (make-owner "Notes add-on")) (define by 'nobody)
  (define-values (view people) (desk #:extra (list (owned-view o (lambda () (text "Ben, by the add-on" #:presents ben))))
                                    #:menu (lambda (v) (set! by (current-owner)) (person-menu v))))
  (define hl (show view))
  (right-click! hl (last (places hl ben)))
  (check-equal? (first (names hl 'menu-item)) "Write a letter") (check-false by))
