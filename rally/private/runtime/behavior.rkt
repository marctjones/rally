#lang racket/base
;; Behaviours (layer 3; rally #143): what many kinds of element do with an event, for an element type's #:on-event to
;; compose. Element types do not inherit from each other, so a dial that is pressed as a button is, or a palette whose
;; swatches the arrow keys move among, calls these. Rally's button, lists, tabs and steppers do.
;;
;;   #:on-event (lambda (el e)
;;                (or (press-behavior el e (lambda () (pick! el (current el))))
;;                    (roving-behavior el e #:count 12 #:current (current el) #:select! (lambda (i) (show! el i)))
;;                    ...))
;;
;; Each takes the element and the event and answers #t when it used the event, which is what #:on-event answers. The state
;; one needs between events is in the element, so a behaviour is used at most once by a type. None draws anything: the
;; root keeps the states 'hover, 'pressed and 'focused, and the painter reads them.
;;
;;   press-behavior       a click, Space or Return runs it
;;   hold-behavior        a press runs it at once, and again and again while it is held
;;   roving-behavior      the arrow keys, Home, End and the paging keys go from one item to another in one element
;;   type-ahead-behavior  letters go to the item whose label starts with them
;;   zoom-behavior        a pinch, and the wheel with Command (Control on Windows and Linux), say how much to zoom by
;;   roving-step          where so many steps from an item lead, for a program that has its own keys
;;
;; Elements that are children of a panel need none for the arrow keys: give the panel the property #:roving.
(require "../base/contract.rkt" racket/match racket/string "../tree/element.rkt" "../mechanisms/input.rkt" "root.rkt")
(define index/c exact-nonnegative-integer?)
(provide
 (contract-out
  [press-behavior (->* (element? event? (-> any)) (#:return? any/c) boolean?)]
  [hold-behavior (->* (element? event? (-> any)) (#:delay (>=/c 0) #:interval (>/c 0)) boolean?)]
  [roving-behavior (->* (element? event? #:count index/c #:current (or/c #f index/c) #:select! (-> index/c any))
                        (#:axis (or/c 'vertical 'horizontal 'both) #:enabled? (-> index/c any/c) #:wrap? any/c #:page (or/c #f index/c))
                        boolean?)]
  [type-ahead-behavior (->* (element? event? #:count index/c #:label (-> index/c string?) #:current (or/c #f index/c) #:select! (-> index/c any))
                            (#:enabled? (-> index/c any/c))
                            boolean?)]
  [zoom-behavior (-> element? event? (-> (and/c real? positive?) any) boolean?)]
  [roving-step (->* (index/c (or/c #f index/c) exact-integer?) (#:enabled? (-> index/c any/c) #:wrap? any/c) (or/c #f index/c))]))

(define (any-item i) #t)
;; Whether a key event has no modifier but Shift: with another it is somebody's shortcut.
(define (plain? e) (null? (remq 'shift (event-mods e))))

;; A key fires the element's own 'click, so the application hears one kind of event however the element was pressed. A
;; click is not used up: a handler further up still sees it. return?: Return presses it too, as it does a button; not
;; a checkbox, so that Return reaches a dialog's default action.
(define (press-behavior el e press! #:return? [return? #t])
  (match e
    [(? pointer-event?) #:when (eq? (event-type e) 'click) (press!) #f]
    [(? key-event?)
     #:when (and (eq? (event-type e) 'key-down) (plain? e)
                 (or (memv (key-event-key e) '(#\space space)) (and return? (eq? (key-event-key e) 'enter))))
     (fire! el (make-pointer-event 'click))
     #t]
    [_ #f]))

;; Repeats from the root's clock for as long as the element is pressed; while the pointer is off it, nothing runs.
(define (hold-behavior el e act! #:delay [delay 400] #:interval [interval 60])
  (cond
    [(not (and (eq? (event-type e) 'pointer-down) (eq? (pointer-event-button e) 'left) (element-enabled? el))) #f]
    [else
     (define (again now)
       (when (and (has-state? el 'pressed) (element-enabled? el))
         (when (has-state? el 'hover) (act!))
         (element-wake! el interval again #:from now)))
     (claim-press! el)   ; held, it goes on where the pointer moves: no drag of what it is in
     (act!)
     (element-wake! el delay again #:from (event-time e))
     #t]))

;; From item i, |d| enabled items on (d > 0) or back; with none now, the first or the last one. It stops at the last
;; enabled item, or goes round. #f: no item can be chosen.
(define (roving-step n i d #:enabled? [enabled? any-item] #:wrap? [wrap? #f])
  (define direction (if (negative? d) -1 1))
  (define start (or i (if (negative? d) n -1)))
  (let loop ([at start] [left (abs d)] [best (and i (< i n) i)] [tries 0])
    (define next (if (and wrap? (positive? n)) (modulo (+ at direction) n) (+ at direction)))
    (cond
      [(or (zero? left) (>= tries n) (not (< -1 next n))) best]
      [(enabled? next) (loop next (sub1 left) next (add1 tries))]
      [else (loop next left best (add1 tries))])))

;; page: how many items Page Up and Page Down go, #f to leave those keys. Right to left, Left goes on.
(define (roving-behavior el e #:count n #:current i #:select! select! #:axis [axis 'vertical]
                         #:enabled? [enabled? any-item] #:wrap? [wrap? #f] #:page [page #f])
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define steps
    (and (eq? (event-type e) 'key-down) (plain? e)
         (case (key-event-key e)
           [(down) (and (not (eq? axis 'horizontal)) 1)]
           [(up) (and (not (eq? axis 'horizontal)) -1)]
           [(right) (and (not (eq? axis 'vertical)) (if rtl? -1 1))]
           [(left) (and (not (eq? axis 'vertical)) (if rtl? 1 -1))]
           [(page-down) (and page (max 1 page))]
           [(page-up) (and page (- (max 1 page)))]
           [(home) 'first]
           [(end) 'last]
           [else #f])))
  (cond
    [(not steps) #f]
    [else
     (define to
       (case steps
         [(first) (roving-step n #f 1 #:enabled? enabled?)]
         [(last) (roving-step n #f -1 #:enabled? enabled?)]
         ;; an arrow with nothing chosen yet, whichever, chooses the first
         [else (if i (roving-step n i steps #:enabled? enabled? #:wrap? (and wrap? (= (abs steps) 1))) (roving-step n #f 1 #:enabled? enabled?))]))
     (when to (select! to))
     #t]))

(define type-ahead-ms 1000)
;; Letters and digits typed within a second of each other are one word, and so is a space in it.
(define (type-ahead-behavior el e #:count n #:label label #:current i #:select! select! #:enabled? [enabled? any-item])
  (define key (and (eq? (event-type e) 'key-down) (plain? e) (key-event-key e)))
  (define before (element-datum el 'type-ahead #f))   ; (cons prefix time)
  (define going-on? (and before (< (- (event-time e) (cdr before)) type-ahead-ms)))
  (define typed (cond [(and (memv key '(#\space space)) going-on?) " "]
                      [(and (char? key) (or (char-alphabetic? key) (char-numeric? key))) (string key)]
                      [else #f]))
  (cond
    [(not typed) #f]
    [else
     (define prefix (string-foldcase (if going-on? (string-append (car before) typed) typed)))
     (hash-set! (element-data el) 'type-ahead (cons prefix (event-time e)))
     ;; a longer word may still be the chosen item's; one letter goes on to the next
     (define start (cond [(not i) 0] [(> (string-length prefix) 1) i] [else (add1 i)]))
     (define hit
       (for*/first ([k (in-range n)] [j (in-value (modulo (+ start k) n))]
                    #:when (and (enabled? j) (string-prefix? (string-foldcase (label j)) prefix)))
         j))
     (when hit (select! hit))
     #t]))
;; zoom! gets what to multiply the scale by, which the program keeps and holds to its limits. A pinch tells of each small
;; move of the fingers, so the scale follows them as it is and needs no motion of its own. What a scroll with the key held
;; leaves running on zooms no further.
(define zoom-notch 1.1)   ; a notch of a wheel, towards the person: that much smaller
(define (zoom-behavior el e zoom!)
  (match e
    [(struct* gesture-event ([type 'pinch] [scale by]))
     #:when (element-enabled? el)
     (unless (= by 1) (zoom! by))
     #t]
    [(struct* wheel-event ([dy dy] [mods mods] [phase phase]))
     #:when (and (equal? mods (list (shortcut-mod))) (element-enabled? el))
     (unless (or (zero? dy) (memq phase '(momentum momentum-ended))) (zoom! (expt zoom-notch (- (/ dy wheel-notch)))))
     #t]
    [_ #f]))
