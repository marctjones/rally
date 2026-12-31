#lang racket/base
;; What the elements that edit a line of text draw, and what they do at the pointer and the keys (layer 4; rally #469): the text field (text-field.rkt) and a
;; grid's cell editor (grid/editor.rkt), and with rally/element any other. The line is laid out as one, so the caret, the selection and a click are right in any
;; script. How it is edited is mechanisms/line-editing.rkt.
;;
;;   s is always the text as it is drawn, a character for each of the state's: line-break-symbols, or a password's dots; font is what it is drawn in.
;;   scroll is how much of a line too long for its room is hidden at its left, or #f; affinity the caret's side (text-layout.rkt).
(require "../base/contract.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../drawing/text-layout.rkt" "../mechanisms/input.rkt" "../mechanisms/line-editing.rkt"
         (only-in "../mechanisms/text-editing.rkt" units-selected) (only-in "../base/text-lib.rkt" editor-state-text editor-state-length) (only-in "../base/text-words.rkt" word-range word-rule/c)
         (only-in "../tree/action.rkt" edit/c) (only-in "../drawing/look.rkt" box-pad-x box-top text-pad-y) "../paint-kit/base.rkt")
(provide lay origin
         (contract-out
          [draw-text-input!
           (->* (gfx? real? real? string? (or/c #f (>=/c 0)) exact-nonnegative-integer? exact-nonnegative-integer?
                      exact-nonnegative-integer? hash? hash? hash?)
                (#:placeholder string? #:focused? any/c
                 #:marked (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))
                 #:affinity affinity/c
                 #:drop-at (or/c #f (cons/c exact-nonnegative-integer? affinity/c)) #:ring (and/c hash? immutable?))
                rect?)]
          [text-input-scroll
           (->* (string? any/c (or/c #f (>=/c 0)) exact-nonnegative-integer? (>=/c 0)) (affinity/c)
                (or/c #f (>=/c 0)))]
          [text-input-arrow (-> any/c key-event? string? any/c affinity/c (values any/c affinity/c))]
          [text-input-hit
           (-> string? any/c (or/c #f (>=/c 0)) (>=/c 0) real? (values exact-nonnegative-integer? affinity/c))]
          [text-input-on-selection? (-> any/c string? any/c (or/c #f (>=/c 0)) (>=/c 0) real? boolean?)]
          [text-input-press
           (->* (any/c string? any/c (or/c #f (>=/c 0)) (>=/c 0) real? exact-positive-integer?) (#:obscured? any/c #:words word-rule/c)
                (values any/c list? affinity/c))]
          [text-input-drag
           (-> any/c list? string? any/c (or/c #f (>=/c 0)) (>=/c 0) real? (values any/c affinity/c))]
          [line-break-symbols (-> string? string?)]
          [text-input-edit (->* (any/c edit/c) (#:obscured? any/c #:words word-rule/c) any)]
          [text-input-key (->* (any/c key-event?) (#:obscured? any/c #:words word-rule/c) any/c)]))

;; ---- the painter ----------------------------------------------------------------------------------

;; s as one line in font, its characters from a to b in ink2. s holds no line break (line-break-symbols).
(define (lay s font [ink "black"] [a 0] [b 0] [ink2 ink])
  (define n (string-length s))
  (define runs (if (and (< a b) (not (equal? ink ink2)))
                   (for/list ([from (in-list (list 0 a b))] [to (in-list (list a b n))] [i (in-list (list ink ink2 ink))] #:when (< from to))
                     (styled-run (substring s from to) font i))
                   (list (styled-run s font ink))))
  (lay-out-text runs))

;; Where the line's left edge goes in a box inner-w wide. scroll: how much of a line too long for the box is hidden
;; at its left, or #f to show the line's start, which is at the right in right-to-left text.
(define (origin l scroll inner-w)
  (define spare (- inner-w (text-layout-width l)))
  (cond [(>= spare 0) (if (text-layout-rtl? l) spare 0)]
        [scroll (- (min scroll (- spare)))]
        [else (if (text-layout-rtl? l) spare 0)]))

;; The scroll that shows the caret in inner-w, moving as little as it can from scroll; #f when the line fits. For
;; any element that draws a line of text with draw-text-input! (a grid's cell editor).
(define (text-input-scroll s font scroll caret inner-w [affinity 'after])
  (define l (lay s font))
  (define hidden (- (text-layout-width l) inner-w))
  (cond
    [(<= hidden 0) #f]
    [else
     (define x (rect-x (text-layout-caret l caret affinity)))
     (define now (- (origin l scroll inner-w)))
     (max 0 (min hidden (max (- x inner-w) (min now x))))]))

;; look: the box and its text; sel-look: the 'selection part; ph-look: the 'placeholder part; ring: the 'focus-ring part (ring-look).
;; scroll: text-input-scroll's. affinity: the caret's side (text-layout.rkt).
;; marked: (cons a b), the characters of s that are an input method's composition, underlined.
;; drop-at: (cons position side), where text dragged over it would go, marked as a caret is; or #f.
;; -> the caret's rectangle, in the element's coordinates.
(define (draw-text-input! g w h s scroll from to caret look sel-look ph-look
                          #:placeholder [placeholder ""] #:focused? [focused? #f] #:marked [marked #f] #:affinity [affinity 'after]
                          #:drop-at [drop-at #f] #:ring [ring (hash-remove look 'draw)])
  (define box-height (look-ref look 'control-height))
  (define font (look-ref look 'font)) (define ink (look-ref look 'foreground))
  (define by (box-top h box-height))
  (draw-look! g 0 by w box-height look)
  (define inner-x box-pad-x) (define inner-w (max 0 (- w (* 2 box-pad-x))))
  (define selected? (and focused? (< from to)))
  (define l (if selected? (lay s font ink from to (or (look-ref sel-look 'foreground) ink)) (lay s font ink)))
  (define tx (+ inner-x (origin l scroll inner-w)))
  ;; the baseline is the font's own, so a character from a taller font does not move the rest
  (define plain (car (text-layout-lines (lay "Xg" font))))
  (define th (layout-line-height plain))
  (define ty (floor (+ by (/ (- box-height th) 2))))
  (define (draw-line! l x) (draw-text-layout! g l x (+ ty (- (layout-line-baseline plain) (layout-line-baseline (car (text-layout-lines l)))))))
  (define (each-span a b proc)
    (for ([span (in-list (text-layout-selection l a b))]) (proc (+ tx (rect-x span)) (rect-w span))))
  (call-with-clip g inner-x by inner-w box-height
    (lambda ()
      (when selected?
        (each-span from to (lambda (x sw) (draw-look! g x (+ by text-pad-y) sw (- box-height (* 2 text-pad-y)) sel-look (fill-ground #f)))))
      (cond
        [(and (string=? s "") (not (string=? placeholder "")))
         (define p (lay (line-break-symbols placeholder) font (look-ref ph-look 'foreground ink)))
         (draw-line! p (+ inner-x (origin p #f inner-w)))]
        [else (draw-line! l tx)])
      (when marked
        (each-span (car marked) (cdr marked) (lambda (x mw) (fill-rect! g ink x (+ ty th) mw 1))))))
  (define (x-of p side) (floor (+ tx (rect-x (text-layout-caret l p side)))))
  (define caret-x (x-of caret affinity))
  (when (and focused? (= from to))
    (fill-rect! g ink caret-x (+ by 4) 1 (- box-height 8)))
  (when drop-at
    (define x (x-of (min (car drop-at) (string-length s)) (cdr drop-at)))
    (fill-rect! g ink (max inner-x (min x (+ inner-x inner-w))) (+ by 4) 1 (- box-height 8)))
  (when focused? (draw-look! g 0 by w box-height ring draw-focus-ring!))
  (rect caret-x (+ by 4) 1 (- box-height 8)))

;; One key on a state, for any element that edits a line of text: the next state, #t when the key was used with no change of
;; state (a copy), 'paste when the element is to ask for the clipboard's text (paste-clipboard!), or #f when the key is not an
;; editing key (Enter, Tab, Escape and the shortcuts it does not know are the element's). These are line-editing.rkt's
;; field-key and field-command for a program; text-input-arrow is asked first, since only it knows how the text is drawn:
;; Left or Right without a modifier but Shift give the next state and the caret's affinity, any other key #f and the old one.
(define (text-input-arrow st e s font affinity)
  (if (and (memq (key-event-key e) '(left right)) (not (shortcut? e)) (not (mod? e 'alt)) (not (mod? e 'control)) (not (mod? e 'meta)))
      (field-key st e #:affinity affinity #:layout (lambda () (lay s font)))
      (values #f affinity)))
(define (text-input-key st e #:obscured? [obscured? #f] #:words [words 'unicode]) (let-values ([(r _side) (field-key st e #:obscured? obscured? #:words words)]) r))
(define (text-input-edit st edit #:obscured? [obscured? #f] #:words [words 'unicode]) (let-values ([(r _side) (field-command st edit #:obscured? obscured? #:words words)]) r))

;; The place in s, a line drawn in font in inner-w with this scroll, nearest x from where that room starts; and which side
;; of the place.
(define (text-input-hit s font scroll inner-w x)
  (define l (lay s font))
  (text-layout-hit l (- x (origin l scroll inner-w)) 0))
;; Whether x is on the selection of a state whose text is drawn as s, which may be in two pieces.
(define (text-input-on-selection? st s font scroll inner-w x)
  (define-values (from to) (field-range st))
  (define l (lay s font))
  (define tx (- x (origin l scroll inner-w)))
  (and (< from to) (for/or ([span (in-list (text-layout-selection l from to))]) (<= (rect-x span) tx (rect-right span)))))
;; What a click at p selects, the first, the second or a later one: nothing, the word, all of the text. The words of a
;; password are not shown by what is selected either.
(define (unit-at st p n obscured? words)
  (cond [(= n 1) (values p p)]
        [(or (>= n 3) obscured?) (values 0 (editor-state-length st))]
        [else (word-range (editor-state-text st) p words)]))
;; The pointer on a line of text, for any element that edits one. s is the state's text as it is drawn, the rest as in
;; text-input-hit. A press, the clicks-th in a row, puts the caret there or selects such a unit: the next state, the press,
;; and the caret's affinity. A drag extends the selection from that press's unit to the one at x.
(define (text-input-press st s font scroll inner-w x clicks #:obscured? [obscured? #f] #:words [words 'unicode])
  (define n (min 3 clicks))
  (define-values (p side) (text-input-hit s font scroll inner-w x))
  (define-values (from to) (unit-at st p n obscured? words))
  (values (selecting st from to) (list n from to obscured? words) (if (= n 1) side 'before)))
(define (text-input-drag st press s font scroll inner-w x)
  (define-values (n a b obscured? words) (apply values press))
  (define-values (p side) (text-input-hit s font scroll inner-w x))
  (define-values (from to) (unit-at st p n obscured? words))
  (define-values (anchor caret) (units-selected a b from to))
  ;; a press with Shift began where the selection did, which this keeps
  (values (selecting (if (= n 1) st (field-place st anchor)) (if (= n 1) (field-anchor st) anchor) caret) (if (= n 1) side 'before)))
(define (selecting st anchor caret) (field-place (field-place st anchor) caret #:extend? #t))

;; Line breaks and tabs as symbols, one character for one, so positions in the text are positions in
;; what is drawn: how a field that keeps them (#:line-breaks 'keep) and a grid's cells show them.
(define (line-break-symbols s)
  (if (regexp-match? #rx"[\r\n\t\u2028\u2029]" s)
      (list->string (for/list ([ch (in-string s)])
                      (case ch [(#\newline #\u2028 #\u2029) #\u23CE] [(#\return) #\u21B5] [(#\tab) #\u2192] [else ch])))
      s))
