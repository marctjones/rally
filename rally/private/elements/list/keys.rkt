#lang racket/base
;; What the keys do.
(require "../../tree/element.rkt" "../../mechanisms/input.rkt" "../../runtime/behavior.rkt" "../../mechanisms/item-source.rkt" "kind.rkt" "rows.rkt"
         "geometry.rkt" "selection.rkt" "headings.rkt")
(provide on-key)

(define (on-key el e)
  (define rs (list-view-rows el))
  (define sel (selected-index el))
  (define role (list-view-role el))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define k (let ([k (key-event-key e)]) (if rtl? (case k [(left) 'right] [(right) 'left] [else k]) k)))
  (define n (rows-count rs))
  (define (enabled? i) (enabled-row? el i))
  (define mods (key-event-mods e))
  ;; Shift with a key that moves chooses from the anchor, in a list of several
  (define (go! i) (select-index! el i #:choose (if (equal? mods '(shift)) 'to 'only)))
  (define first-row (for/first ([i (in-range n)] #:when (enabled? i)) i))
  (cond
    [(and (heading-on el) (heading-key! el k mods)) #t]
    ;; Up from the first row goes to the headings, when they can be pressed: the sorted one, or the first
    [(and (eq? k 'up) (null? mods) (property el 'on-sort) (pair? (titled-columns el)) (positive? (header-h el))
          (or (not sel) (eqv? sel first-row)))
     (define now (property el 'sorted))
     (set-heading! el (if (and now (memv (car now) (titled-columns el))) (car now) (car (titled-columns el))))
     #t]
    ;; tiles: Left and Right go through the items, from line to line; Up and Down stay in the column
    [(and (tiled? el) (memq k '(left right up down)) (or (null? mods) (and (many? el) (equal? mods '(shift)))))
     (define to (tile-beside k sel n (across el) enabled?))
     (when to (go! to))
     #t]
    ;; several rows: Shift with a key that moves chooses from the anchor; the shortcut modifier with A, all; Space
    ;; adds or takes away the current row
    [(and (many? el) (equal? mods '(shift))
          (roving-behavior el (struct-copy key-event e [mods '()]) #:count n #:current sel #:select! go!
                           #:enabled? enabled? #:page (rows-in-view el)))
     #t]
    [(and (equal? mods (list (shortcut-mod))) (memv k '(#\c #\C)) (copy! el)) #t]
    [(and (many? el) (equal? mods (list (shortcut-mod))) (memv k '(#\a #\A))) (choose-all! el) #t]
    [(and (many? el) (null? mods) (memv k '(#\space space)))
     ;; unless it is a space in a word that is being typed to find a row
     (unless (type-ahead-behavior el e #:count n #:current sel #:select! go! #:enabled? enabled?
                                  #:label (lambda (i) (source-label (src el) (source-row-item (rows-ref rs i)))))
       (when sel (choose-toggle! el sel)))
     #t]
    [(roving-behavior el e #:count n #:current sel #:select! go! #:axis (if (horizontal? el) 'horizontal 'vertical)
                      #:enabled? enabled? #:wrap? (memq role '(menu tab-list)) #:page (and (not (measured? el)) (rows-in-view el)))
     #t]
    [(and (eq? role 'tree) (eq? k 'right))
     (when sel
       (case (source-row-kind (rows-ref rs sel))
         [(collapsed) (toggle! el sel)]
         [(expanded) (go! (add1 sel))]))
     #t]
    [(and (eq? role 'tree) (eq? k 'left))
     (when sel
       (cond [(eq? (source-row-kind (rows-ref rs sel)) 'expanded) (toggle! el sel)]
             [(rows-parent-index rs sel) => go!]))
     #t]
    [(eq? k 'enter) (activate! el sel) #t]
    [(and (eqv? k #\space) (eq? role 'menu)) (activate! el sel) #t]
    [else (type-ahead-behavior el e #:count n #:current sel #:select! go! #:enabled? enabled?
                               #:label (lambda (i) (source-label (src el) (source-row-item (rows-ref rs i)))))]))

;; The tile that an arrow leads to from sel, of n in lines of `beside`; #f for none. Down to a last line that is shorter goes to its last tile.
(define (tile-beside k sel n beside enabled?)
  (define (seek i step) (and (< -1 i n) (if (enabled? i) i (seek (+ i step) step))))
  (cond
    [(not sel) (seek 0 1)]
    [else
     (case k
       [(left) (seek (sub1 sel) -1)]
       [(right) (seek (add1 sel) 1)]
       [(up) (seek (- sel beside) (- beside))]
       [else (or (seek (+ sel beside) beside)
                 (and (< (quotient sel beside) (quotient (sub1 n) beside)) (>= (+ sel beside) n) (seek (sub1 n) -1)))])]))
