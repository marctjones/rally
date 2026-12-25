#lang racket/base
;; The kept accessibility tree (runtime/kept-tree.rkt, rally #399): after any change it says what a tree made anew says, a small
;; change reads few elements again, and several readers may use the tree of one window.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" (only-in "../rally/private/runtime/root/state.rkt" root-accessibility-tree)
         "../rally/private/tree/signal.rkt" "../rally/private/tree/semantics.rkt" "../rally/private/drawing/effect.rkt"
         "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/accessibility.rkt"
         (except-in "../rally/private/runtime/accessibility-bridge.rkt" window-node) "../rally/private/runtime/kept-tree.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/elements/text-field.rkt"
         "../rally/private/controls/combo-box.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

;; All that a node says of itself and what is under it, for equal?
(define (said n)
  (cons (struct-copy accessibility-node n [actions (accessibility-node-action-names n)] [presents #f] [text #f] [text-bounds #f]
                     [content (accessibility-node-read-content n)] [children '()])
        (map said (accessibility-node-children n))))
(define (check-same hl why)
  (headless-frame! hl)
  (define r (headless-root hl))
  (define k (window-tree r))
  (define fresh (said (window-node r)))
  (check-equal? (said (kept-top k)) fresh why)
  ;; and what is sent names the same nodes, none too many
  (define flats (kept-flats k))
  (check-equal? (length flats) (let count ([t fresh]) (add1 (apply + (map count (cdr t))))) why)
  (for ([n (in-list flats)])
    (check-equal? (accessibility-node-children n) (map accessibility-node-id (accessibility-node-children (kept-node k (accessibility-node-id n)))) why)))

(define reads 0)
(define-element counted
  #:properties (properties [words "" measure paint accessibility])
  #:intrinsic (lambda (el) (size 80 20))
  #:semantics (lambda (el) (set! reads (add1 reads)) (semantics #:role 'label #:name (property el 'words))))
(define (reads-of thunk) (set! reads 0) (thunk) reads)

(test-case "after each kind of change the kept tree is what a new one is"
  (define a (counted #:words "a")) (define b (counted #:words "b"))
  (define label (text "Name" #:key 'l)) (define field (text-field "Ada" #:labelled-by '(l)))
  (define secret (text-field "hunter2" #:name "Password" #:obscured? #t))
  (define combo (combo-box "" '("Oslo" "Omsk" "Bergen") #:name "City"))
  (define files (list-view #:name "Files" #:source (tree-source '(a b) (lambda (x) (if (eq? x 'a) '(a1 a2) '())))))
  (define inner (column #:gap 2 b label field secret combo))
  (define top (column #:gap 4 a inner files (button "OK")))
  (define hl (make-headless top #:width 300 #:height 500 #:theme light-theme))
  (define r (headless-root hl))
  (check-same hl "at first")
  (define-syntax-rule (after why body ...) (test-case why body ... (check-same hl why)))
  (after "a name" (set-property! a 'words "aa"))
  (after "a label that names another" (set-property! label 'text "First name"))
  (after "typing" (root-focus! r field) (headless-key! hl 'end) (headless-key! hl #\!))
  (after "typing a password" (root-focus! r secret) (headless-key! hl #\x))
  (after "a list of suggestions opens" (root-focus! r combo) (headless-key! hl #\O) (headless-frame! hl))
  (after "and closes" (headless-key! hl 'escape))
  (after "a branch opens" (list-view-expand! files 'a #t))
  (after "a row is chosen" (list-view-select! files 'a2))
  (after "a branch closes" (list-view-expand! files 'a #f))
  (after "what is above grows, and the rest moves" (set-property! top 'gap 9))
  (after "hidden" (set-property! inner 'visible? #f))
  (after "changed while hidden" (set-property! b 'words "bb"))
  (after "shown again" (set-property! inner 'visible? #t))
  (after "off, and all in it" (set-property! inner 'enabled? #f))
  (after "on again" (set-property! inner 'enabled? #t))
  (after "a new child" (insert-child! inner (counted #:words "new") 0))
  (after "taken out" (remove-child! inner b))
  (after "put elsewhere" (append-child! top b))
  (after "live" (set-property! a 'live 'polite))
  (after "a filter moves what is in it" (set-property! inner 'effects (list (shift-filter 10 5))))
  (after "no filter" (set-property! inner 'effects '()))
  (define tip (column (counted #:words "over")))
  (root-open-overlay! r tip #:anchor (rect 5 5 10 10))
  (after "an overlay")
  (define ask (column (counted #:words "ask")))
  (root-open-overlay! r ask #:anchor (rect 5 5 10 10) #:kind 'modal)
  (after "a modal overlay covers the rest")
  (after "a change under it" (set-property! a 'words "aaa"))
  (after "the modal one closes" (root-close-overlay! r ask))
  (after "the other closes" (root-close-overlay! r tip))
  (after "a resize" (headless-resize! hl 240 400)))

(define (chunk l n) (if (null? l) '() (cons (take l n) (chunk (drop l n) n))))

(test-case "a small change reads the element that changed, and not its neighbours"
  (define many (for/list ([i 500]) (counted #:words (number->string i))))
  (define hl (make-headless (column (for/list ([part (in-list (chunk many 50))]) (column part))) #:width 300 #:height 20000 #:theme light-theme))
  (headless-frame! hl)
  (define updates '())
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! updates (cons u updates)))))
  (check-equal? (reads-of (lambda () (set-property! (list-ref many 250) 'words "changed") (headless-frame! hl))) 1)
  (check-equal? (map accessibility-node-name (accessibility-update-nodes (car updates))) '("changed"))
  (check-equal? (reads-of (lambda () (headless-frame! hl))) 0)
  (check-equal? (reads-of (lambda () (set-property! (list-ref many 250) 'visible? #f) (headless-frame! hl))) 249 "those below it, which moved up")
  (detach-accessibility! s)
  (check-false (root-accessibility-tree (headless-root hl)) "nobody reads it: nothing is kept")
  (check-equal? (reads-of (lambda () (set-property! (list-ref many 3) 'words "x") (headless-frame! hl))) 0))

(test-case "two readers of one window are told the same, and one that leaves takes nothing from the other"
  (define a (counted #:words "a"))
  (define hl (make-headless (column a (button "OK")) #:width 300 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (define r (headless-root hl))
  (define one '()) (define two '())
  (define s1 (attach-accessibility! r (lambda (u) (set! one (cons u one)))))
  (define s2 (attach-accessibility! r (lambda (u) (set! two (cons u two)))))
  (define (names u) (map accessibility-node-name (accessibility-update-nodes u)))
  (check-equal? (names (last two)) (names (last one)) "each starts with the whole tree")
  (set-property! a 'words "b") (headless-frame! hl)
  (check-equal? (names (car one)) '("b")) (check-equal? (names (car two)) '("b"))
  (window-tree r) (forget-window-tree! r)      ; as the door does when its last client goes
  (check-true (kept? (root-accessibility-tree r)))
  (detach-accessibility! s1)
  (define n (length one))
  (set-property! a 'words "c") (headless-frame! hl)
  (check-equal? (length one) n)
  (check-equal? (names (car two)) '("c"))
  (detach-accessibility! s2))
