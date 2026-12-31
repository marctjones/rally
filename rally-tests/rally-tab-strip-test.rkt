#lang racket/base
;; The strip of tabs (rally #1016), headless: choose, close, reorder, what has no room, and what assistive technology reads;
;; and tabs, which is the strip over its pages.
(require rackunit "pixels.rkt" racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/drag.rkt"
         "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/elements/tab-strip.rkt" "../rally/private/controls/tabs.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/elements/button.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless)
         "../rally/private/theme/default.rkt")

(define (items . ids) (for/list ([id (in-list ids)]) (tab-item id (format "Document ~a" id))))
;; A strip of its own signals; heard is what it reported, the last first. A close and a new order are applied to the list.
(struct world (hl strip list value heard))
(define (open lst #:value [value (tab-item-id (car lst))] #:width [w 600] #:theme [theme light-theme] #:direction [direction 'ltr] #:overflow [overflow 'menu]
              #:placement [placement 'top] #:trailing [trailing #f] #:on-drag-out [out #f])
  (define tabs (signal lst)) (define v (signal value)) (define heard (box '()))
  (define (hear! . x) (set-box! heard (cons x (unbox heard))))
  (define s
    (tab-strip #:tabs tabs #:value v #:on-change (lambda (id) (hear! 'choose id) (signal-set! v id)) #:direction direction #:overflow overflow
               #:placement placement #:trailing trailing #:on-drag-out out
               #:on-close (lambda (id)
                            (hear! 'close id)
                            (define left (filter (lambda (i) (not (equal? (tab-item-id i) id))) (signal-peek tabs)))
                            (signal-set! tabs left)
                            (when (equal? id (signal-peek v)) (signal-set! v (and (pair? left) (tab-item-id (car left))))))
               #:on-reorder (lambda (ids)
                              (hear! 'order ids)
                              (signal-set! tabs (for/list ([id (in-list ids)]) (findf (lambda (i) (equal? (tab-item-id i) id)) (signal-peek tabs)))))))
  (define hl (make-headless (if (memq placement '(start end)) (row #:align 'stretch s) (column s)) #:width w #:height 200 #:theme theme))
  (headless-frame! hl)
  (world hl s tabs v heard))
(define (heard w) (let ([h (unbox (world-heard w))]) (and (pair? h) (car h))))
(define (value w) (signal-peek (world-value w)))
(define (order w) (map tab-item-id (signal-peek (world-list w))))
(define (tab-of w id) (tab-strip-tab (world-strip w) id))
(define (bounds el) (element-absolute-bounds el))
(define (middle el) (let ([b (bounds el)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))
(define (click! w el) (define-values (x y) (middle el)) (headless-click! (world-hl w) x y) (headless-frame! (world-hl w)))
(define (focused w) (root-focused (headless-root (world-hl w))))
(define (focus! w id) (root-focus! (headless-root (world-hl w)) (tab-of w id)))
(define (key! w k . mods) (headless-key! (world-hl w) k #:mods mods) (headless-frame! (world-hl w)))
(define (drag! w id x y)
  (define hl (world-hl w)) (define-values (x0 y0) (middle (tab-of w id)))
  (headless-down! hl x0 y0) (headless-move! hl (+ x0 8) y0) (headless-move! hl x y) (headless-up! hl x y) (headless-frame! hl))
(define (shown w) (for/list ([id (in-list (order w))] #:when (tab-of w id)) id))

(test-case "a press, the arrows, Home and End choose, and the chosen tab is the one stop for the focus"
  (define w (open (items 'a 'b 'c)))
  (click! w (tab-of w 'b))
  (check-equal? (value w) 'b) (check-equal? (heard w) '(choose b)) (check-eq? (focused w) (tab-of w 'b))
  (key! w 'right) (check-equal? (value w) 'c) (check-eq? (focused w) (tab-of w 'c))
  (key! w 'right) (check-equal? (value w) 'a "goes round")
  (key! w 'end) (check-equal? (value w) 'c)
  (key! w 'home) (check-equal? (value w) 'a)
  (check-equal? (for/list ([id '(a b c)] #:when (element-focusable? (tab-of w id))) id) '(a))
  (root-focus! (headless-root (world-hl w)) (world-strip w))
  (check-eq? (focused w) (tab-of w 'a) "the strip passes the focus on"))

(test-case "right to left the tabs are mirrored, and so are the arrows"
  (define w (open (items 'a 'b) #:direction 'rtl))
  (check-true (> (rect-x (bounds (tab-of w 'a))) (rect-x (bounds (tab-of w 'b)))))
  (focus! w 'a) (key! w 'left) (check-equal? (value w) 'b))

(test-case "a tab closes by its button, the middle button, Delete and the shortcut, and the next one has the focus"
  (define w (open (items 'a 'b 'c 'd 'e)))
  (define b (bounds (tab-of w 'b)))
  (headless-click! (world-hl w) (- (rect-right b) 14) (+ (rect-y b) (/ (rect-h b) 2)))
  (headless-frame! (world-hl w))
  (check-equal? (order w) '(a c d e)) (check-equal? (value w) 'a "closing another tab chooses nothing")
  (define-values (x y) (middle (tab-of w 'c)))
  (for ([type '(pointer-down pointer-up)]) (root-pointer! (headless-root (world-hl w)) type x y #:button 'middle)) (headless-frame! (world-hl w))
  (check-equal? (order w) '(a d e))
  (focus! w 'a) (key! w 'delete)
  (check-equal? (order w) '(d e)) (check-equal? (value w) 'd) (check-eq? (focused w) (tab-of w 'd))
  (key! w #\w 'meta)
  (check-equal? (order w) '(e)))

(test-case "a tab that cannot be closed has no button and hears no close"
  (define w (open (list (tab-item 'a "Start" #:closable? #f) (tab-item 'b "Other"))))
  (focus! w 'a) (key! w 'delete)
  (check-equal? (order w) '(a b)) (check-false (heard w))
  (define b (bounds (tab-of w 'a)))
  (check-true (< (rect-w b) (rect-w (bounds (tab-of w 'b))))))

(test-case "a drag along the strip, and Control and Shift with an arrow, move a tab"
  (define w (open (items 'a 'b 'c)))
  (define c (bounds (tab-of w 'c)))
  (define a (tab-of w 'a))
  (drag! w 'a (- (rect-right c) 5) 10)
  (check-equal? (heard w) '(order (b c a))) (check-equal? (order w) '(b c a))
  (check-eq? (tab-of w 'a) a "the element is the one it was")
  (check-true (> (rect-x (bounds a)) (rect-x (bounds (tab-of w 'c)))))
  (focus! w 'a) (key! w 'left 'control 'shift)
  (check-equal? (order w) '(b a c)) (check-eq? (focused w) a)
  (define before (unbox (world-heard w)))
  (define-values (x y) (middle a))
  (drag! w 'a (+ x 9) y)
  (check-eq? (unbox (world-heard w)) before "dropped where it was, it is no move"))

(test-case "a tab leaves the strip as the drag that the program gives, which hears nothing of a move within the strip"
  (define ended '())
  (define w (open (items 'a 'b 'c) #:on-drag-out (lambda (id) (drag (drag-data #:text (symbol->string id)) #:actions '(move) #:on-end (lambda (action) (set! ended (cons action ended)))))))
  (drag! w 'a (- (rect-right (bounds (tab-of w 'c))) 5) 10)
  (check-equal? (order w) '(b c a))
  (check-equal? ended '(#f)))

(test-case "what has no room is in a menu at the end, and choosing there shows the tab"
  (define ids (for/list ([i 12]) i))
  (define w (open (apply items ids) #:width 420))
  (define more (tab-strip-more-button (world-strip w)))
  (check-not-false more)
  (define first-shown (shown w))
  (check-true (< 1 (length first-shown) 12)) (check-equal? first-shown (take ids (length first-shown)))
  (check-true (<= (rect-right (bounds more)) 420))
  (click! w more)
  (define menu (root-focused (headless-root (world-hl w))))
  (check-equal? (length (accessibility-node-children (accessibility-root menu))) (- 12 (length first-shown)))
  (headless-key! (world-hl w) 'end) (headless-key! (world-hl w) 'enter) (headless-frame! (world-hl w)) (headless-frame! (world-hl w))
  (check-equal? (value w) 11) (check-not-false (tab-of w 11)) (check-false (tab-of w 0)) (check-eq? (focused w) (tab-of w 11))
  (define at (shown w))
  (focus! w 11) (key! w 'left)
  (check-equal? (value w) 10) (check-equal? (shown w) at "choosing one that shows moves none")
  (key! w 'home) (check-eq? (focused w) (tab-of w 0)))

(test-case "a longer title gives way before a shorter one"
  (define w (open (list (tab-item 'a "A") (tab-item 'b (make-string 80 #\m)) (tab-item 'c "C")) #:width 400))
  (define wide (open (list (tab-item 'a "A") (tab-item 'c "C")) #:width 400))
  (check-equal? (rect-w (bounds (tab-of w 'a))) (rect-w (bounds (tab-of wide 'a))))
  (check-false (tab-strip-more-button (world-strip w)))
  (check-true (<= (rect-right (bounds (tab-of w 'c))) 400)))

(test-case "a strip that scrolls has every tab, and brings the chosen one into view"
  (define w (open (apply items (for/list ([i 20]) i)) #:width 420 #:overflow 'scroll))
  (check-false (tab-strip-more-button (world-strip w))) (check-equal? (length (shown w)) 20)
  (signal-set! (world-value w) 19) (headless-frame! (world-hl w))
  (check-true (<= (rect-right (bounds (tab-of w 19))) 420))
  (check-true (< (rect-x (bounds (tab-of w 0))) 0)))

(test-case "at the start or the end the tabs stand one above the other, with Up and Down"
  (define w (open (items 'a 'b 'c) #:placement 'start))
  (check-equal? (rect-x (bounds (tab-of w 'a))) (rect-x (bounds (tab-of w 'b))))
  (check-true (< (rect-y (bounds (tab-of w 'a))) (rect-y (bounds (tab-of w 'b)))))
  (check-equal? (rect-w (bounds (tab-of w 'a))) (rect-w (bounds (tab-of w 'b))))
  (focus! w 'a) (key! w 'down) (check-equal? (value w) 'b))

(test-case "the element after the tabs follows them, and keeps its place in the strip when they are many"
  (define plus (button "+"))
  (define w (open (items 'a 'b) #:trailing plus))
  (check-equal? (rect-x (bounds plus)) (rect-right (bounds (tab-of w 'b))))
  (signal-set! (world-list w) (apply items (for/list ([i 30]) i))) (headless-frame! (world-hl w))
  (check-true (<= (rect-right (bounds plus)) 600))
  (check-true (<= (rect-right (bounds (tab-strip-more-button (world-strip w)))) (rect-x (bounds plus)))))

(test-case "two tabs with one id are refused, with the id"
  (check-exn #rx"two tabs have one id" (lambda () (open (items 'a 'a)))))

(test-case "a strip that is given a plain id keeps its own"
  (define s (tab-strip #:tabs (items 'a 'b) #:value 'a))
  (define hl (make-headless (column s) #:width 300 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (define-values (x y) (middle (tab-strip-tab s 'b)))
  (headless-click! hl x y)
  (check-equal? (tab-strip-value s) 'b))

(test-case "what assistive technology reads"
  (define w (open (list (tab-item 'a "One" #:edited? #t) (tab-item 'b "Two" #:closable? #f)) #:value 'b))
  (define strip (accessibility-root (world-strip w)))
  (check-equal? (accessibility-node-role strip) 'tab-list)
  (define nodes (accessibility-node-children strip))
  (check-equal? (map accessibility-node-role nodes) '(tab tab))
  (check-equal? (map accessibility-node-name nodes) '("One" "Two"))
  (check-equal? (map accessibility-node-states nodes) '(() (selected)))
  (define actions (map accessibility-node-actions nodes))
  (check-true (hash-has-key? (first actions) 'close)) (check-false (hash-has-key? (second actions) 'close))
  ((hash-ref (first actions) 'select) #f)
  (check-equal? (value w) 'a))

(test-case "tabs: the pages follow a signal of tabs, the shortcuts work from inside a page, and a page goes with its tab"
  (define made '())
  (define (page id) (lambda () (set! made (cons id made)) (text-field "" #:name (format "~a" id))))
  (define lst (signal (for/list ([id '(a b c)]) (tab id (format "~a" id) (page id)))))
  (define v (signal 'b))
  (define t (tabs lst #:value v #:grow 1
                  #:on-close (lambda (id) (signal-set! lst (filter (lambda (x) (not (eq? (tab-id x) id))) (signal-peek lst))) (signal-set! v 'a))
                  #:on-change (lambda (id) (signal-set! v id))))
  (define hl (make-headless (column t) #:width 400 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (define b (tabs-current-page t))
  (signal-set! lst (cons (tab 'first "first" (page 'first)) (signal-peek lst))) (headless-frame! hl)
  (check-eq? (tabs-current-page t) b "a tab before it changes nothing")
  (root-focus! (headless-root hl) b)
  (headless-key! hl 'page-down #:mods '(meta)) (headless-frame! hl)
  (check-equal? (tabs-value t) 'c)
  (headless-key! hl 'page-up #:mods '(meta)) (headless-frame! hl)
  (check-eq? (tabs-current-page t) b)
  (check-eq? (root-focused (headless-root hl)) b "the focus went with the pages, to what had it")
  (headless-key! hl #\w #:mods '(meta)) (headless-frame! hl)
  (check-equal? (map tab-id (signal-peek lst)) '(first a c)) (check-equal? (tabs-value t) 'a)
  (signal-set! lst (append (signal-peek lst) (list (tab 'b "b" (page 'b))))) (signal-set! v 'b) (headless-frame! hl)
  (check-not-eq? (tabs-current-page t) b "closed, it was let go")
  (define panel (findf (lambda (e) (eq? (property e 'role) 'tab-panel)) (element-descendants t)))
  (check-equal? (property panel 'name) "b")
  (check-equal? (hash-ref (accessibility-node-relations (accessibility-root (tab-strip-tab (tabs-strip t)))) 'controls #f) (list (element-id panel)))
  (signal-set! v 'gone) (headless-frame! hl)
  (check-false (tabs-current-page t) "an id that no tab has shows no page"))

(define (exact-round* x) (inexact->exact (round x)))
(define (headless-pixel hl x y) (define px (make-bytes 4)) (get-argb-pixels (window-picture hl) x y 1 1 px) px)
(test-case "the chosen tab has one mark: the line, or with the other theme the ground"
  (define (mark theme)
    (define w (open (list (tab-item 'a "One" #:closable? #f) (tab-item 'b "Two" #:closable? #f)) #:theme theme))
    (define hl (world-hl w))
    (headless-frame! hl)
    (define b (bounds (tab-of w 'a)))
    (define ground (headless-pixel hl 599 5))
    (list (not (equal? (headless-pixel hl (exact-round* (+ (rect-x b) 6)) 10) ground))
          (not (equal? (headless-pixel hl (exact-round* (+ (rect-x b) (/ (rect-w b) 2))) (- (exact-round* (rect-bottom b)) 2)) ground))))
  (for ([scheme '(light dark high-contrast)])
    (check-equal? (mark (rally-theme #:scheme scheme)) '(#f #t) (format "~a, the line" scheme)))
  (for ([scheme '(light dark)])
    (check-equal? (mark (rally-theme #:scheme scheme #:tab-indicator 'pill)) '(#t #f) (format "~a, the ground" scheme))))

(test-case "a tab keeps its × and its ground while its tooltip shows"
  (define w (open (list (tab-item 'a "Letter") (tab-item 'b "Plan" #:tooltip "~/Plan.txt"))))
  (define-values (x y) (middle (tab-of w 'b)))
  (headless-move! (world-hl w) x y)
  (check-true (has-state? (tab-of w 'b) 'hover))
  (headless-tick! (world-hl w) 2000)
  (check-true (has-state? (tab-of w 'b) 'hover))
  (headless-move! (world-hl w) x 150)
  (check-false (has-state? (tab-of w 'b) 'hover)))
