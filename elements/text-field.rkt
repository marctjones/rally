#lang racket/base
;; The single-line text input as a Rally element (layer 4; design §11). Its model is field-model.rkt
;; (a rackmac-text editor state, with undo); the element keeps the state and the first visible
;; character, and draws only whole characters (a clip that cuts a glyph changes its pixels).
;;
;;   (text-field "draft" #:placeholder "Name" #:on-change (lambda (s) ...))
;;               #:on-enter (lambda (el s) ...))
;;   (text-field-value el)   (set-text-field-value! el s)   (text-field-select-all! el)
;;
;; Keys: typing, Backspace and Delete (with Alt, by word), Left and Right (with Alt, by word; with
;; Shift, extending), Home and End, the shortcut modifier (Command on macOS, Control elsewhere) with
;; A, C, X, V, Z and Shift-Z. Enter calls on-enter. The pointer places the caret; a drag selects.
;; Labels are separate elements beside it (a grid row), so this has no label of its own.
;; Input methods (input.rkt's text-event): a composition is drawn inline at the caret, in place of
;; the selection and underlined, with the caret at its selected part, until it is committed (inserted
;; as one edit) or emptied. The painter keeps the caret's rectangle under 'caret-rect in the
;; element's data, where the host finds it for the candidate window (root.rkt's root-caret-rect).
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" "../root.rkt" "../input.rkt"
         "../field-model.rkt"
         (only-in "../look.rkt" text-size focus-margin box-pad-x text-pad-y)
         "../controls/base.rkt")
(provide text-field text-field-type text-field? text-field-value set-text-field-value! text-field-select-all!
         draw-text-input*
         (contract-out [text-input-first-visible
                        (-> any/c string? exact-nonnegative-integer? exact-nonnegative-integer? (>=/c 0) any/c
                            exact-nonnegative-integer?)]
                       [line-break-symbols (-> string? string?)]
                       [text-input-key (->* (any/c key-event?) (#:line-breaks (or/c 'space 'keep))
                                            any/c)]))

(define min-box-width 120)

;; ---- the painter ----------------------------------------------------------------------------------

(define (span-width g s a b font) (if (>= a b) 0 (text-width g (substring s a b) font)))

;; The end of what fits from first within inner-w: whole characters only.
(define (visible-end g s first inner-w font)
  (let loop ([e (+ first (text-index-at g (substring s first) font inner-w))])
    (if (and (> e first) (> (span-width g s first e font) inner-w)) (loop (sub1 e)) e)))

;; The first visible character that keeps the caret in view, scrolling as little as it can.
(define (first-visible g s first caret inner-w font)
  (define (smallest-from end)
    (let loop ([lo 0] [hi end])
      (if (>= lo hi) lo
          (let ([mid (quotient (+ lo hi) 2)])
            (if (<= (span-width g s mid end font) inner-w) (loop lo mid) (loop (add1 mid) hi))))))
  (max (smallest-from caret) (min (min first caret) (smallest-from (string-length s)))))

;; The first character to draw so the caret shows in inner-w, for any element that draws a line
;; of text with draw-text-input* (a grid's cell editor).
(define (text-input-first-visible g s first caret inner-w font) (first-visible g s first caret inner-w font))

;; look: the box and its text; sel-look: the 'selection part; ph-look: the 'placeholder part.
;; marked: (cons a b), the characters of s that are an input method's composition, underlined.
;; -> the caret's rectangle, in the element's coordinates.
(define (draw-text-input* g w h s first from to caret look sel-look ph-look
                          #:placeholder [placeholder ""] #:focused? [focused? #f] #:marked [marked #f])
  (define box-height (look-ref look 'control-height 22))
  (define font (look-ref look 'font))
  (define bx focus-margin) (define bw (max 0 (- w (* 2 focus-margin))))
  (define by (floor (/ (- h box-height) 2)))
  (define r (look-ref look 'radius 0))
  (fill-rounded-rect! g (look-ref look 'background) bx by bw box-height r)
  (stroke-rounded-rect! g (look-ref look 'border) 1 (+ bx 0.5) (+ by 0.5) (- bw 1) (- box-height 1) r)
  (define tx (+ bx box-pad-x)) (define inner-w (max 0 (- bw (* 2 box-pad-x))))
  (define end (visible-end g s first inner-w font))
  (define (x-of p) (+ tx (span-width g s first (max first (min p end)) font)))
  (define-values (_w th) (text-size g "Xg" font))
  (define ty (floor (+ by (/ (- box-height th) 2))))
  (when (and focused? (< from to) (< from end) (> to first))
    (fill-rect! g (look-ref sel-look 'background) (x-of from) (+ by text-pad-y)
                (- (x-of to) (x-of from)) (- box-height (* 2 text-pad-y))))
  (cond
    [(and (string=? s "") (not (string=? placeholder "")))
     (define shown (substring placeholder 0 (visible-end g placeholder 0 inner-w font)))
     (draw-text! g shown tx ty font (look-ref ph-look 'foreground))]
    [(and focused? (< from to) (< from end) (> to first)
          (look-ref sel-look 'foreground) (not (equal? (look-ref sel-look 'foreground) (look-ref look 'foreground))))
     ;; the selection has its own text colour (high contrast): three runs, whole characters each
     (define a (max first from)) (define b (min end to))
     (draw-text! g (substring s first a) tx ty font (look-ref look 'foreground))
     (draw-text! g (substring s a b) (x-of a) ty font (look-ref sel-look 'foreground))
     (draw-text! g (substring s b end) (x-of b) ty font (look-ref look 'foreground))]
    [else (draw-text! g (substring s first end) tx ty font (look-ref look 'foreground))])
  (when (and marked (< (car marked) (cdr marked)))
    (define a (max first (car marked))) (define b (min end (cdr marked)))
    (when (< a b)
      (fill-rect! g (look-ref look 'foreground) (x-of a) (+ ty th) (- (x-of b) (x-of a)) 1)))
  (when (and focused? (= from to))
    (fill-rect! g (look-ref look 'foreground) (floor (x-of caret)) (+ by 4) 1 (- box-height 8)))
  (when focused? (draw-focus-ring* g bx by bw box-height look))
  (rect (floor (x-of caret)) (+ by 4) 1 (- box-height 8)))

;; Line breaks and tabs as symbols, one character for one, so positions in the text are positions in
;; what is drawn: how a field that keeps them (#:line-breaks 'keep) and a grid's cells show them.
(define (line-break-symbols s)
  (if (regexp-match? #rx"[\r\n\t]" s)
      (list->string (for/list ([ch (in-string s)])
                      (case ch [(#\newline) #\u23CE] [(#\return) #\u21B5] [(#\tab) #\u2192] [else ch])))
      s))
(define (shown-text el s) (if (eq? (property el 'line-breaks) 'keep) (line-break-symbols s) s))

;; ---- the element ----------------------------------------------------------------------------------

;; The editing state, kept with the element. A 'value set from outside (one the state does not
;; already hold) starts a new state; typing keeps 'value in step, so its own changes never do.
(define (state el)
  (define v (property el 'value))
  (define st (hash-ref (element-data el) 'state #f))
  (cond [(and st (equal? v (field-text st))) st]
        [else (define new (make-field-state v #:line-breaks (property el 'line-breaks)))
              (hash-set! (element-data el) 'state new)
              (hash-set! (element-data el) 'first 0)
              new]))
(define (first-of el) (hash-ref (element-data el) 'first 0))
(define (text-field-value el) (field-text (state el)))
(define (set-text-field-value! el s) (set-property! el 'value s))
;; Selects the whole text, as Tab into a field does on macOS: a program that hands the field the
;; keyboard (a find bar opening over a query) selects what is there so typing replaces it.
(define (text-field-select-all! el) (update! el (field-select-all (state el))))

(define (inner-w el) (max 0 (- (rect-w (element-bounds el)) (* 2 focus-margin) (* 2 box-pad-x))))
(define (font el) (hash-ref (element-look el) 'font))

;; A new state: scroll to the caret, repaint, and report a changed text.
(define (update! el new)
  (define old (state el))
  (hash-set! (element-data el) 'state new)
  (hash-set! (element-data el) 'first
             (first-visible (measure-gfx-for el) (shown-text el (field-text new)) (first-of el) (field-caret new) (inner-w el) (font el)))
  (invalidate! el '(paint accessibility))
  (unless (string=? (field-text new) (field-text old))
    (set-uncontrolled! el 'value (field-text new))
    (run-callback! el 'on-change (field-text new))))

(define (position-at el x)
  (define s (shown-text el (field-text (state el))))
  (+ (first-of el) (text-index-at (measure-gfx-for el) (substring s (first-of el)) (font el)
                                  (- x focus-margin box-pad-x))))

;; One key on a field state, for any element that edits a line of text (this field, a grid's cell
;; editor): the next state, #t when the key was used with no change of state (a copy), or #f when
;; the key is not an editing key (Enter, Tab, Escape and the shortcuts it does not know are the
;; element's). line-breaks: 'keep when pasted line breaks stay (field-model.rkt).
(define (text-input-key st e #:line-breaks [mode 'space])
  (define k (key-event-key e))
  (define shift? (mod? e 'shift)) (define alt? (mod? e 'alt))
  (define (now) (event-time e))
  (cond
    [(shortcut? e)
     (case (and (char? k) (char-downcase k))
       [(#\a) (field-select-all st)]
       [(#\c) (copy! st) #t]
       [(#\x) (copy! st) (field-delete st 'back)]
       [(#\v) (define s ((current-clipboard)))
              (if (and s (positive? (string-length s))) (field-insert st s #:event 'paste #:line-breaks mode) #t)]
       [(#\z) (if shift? (field-redo st) (field-undo st))]
       [else (case k
               [(left) (field-move st 'start #:extend? shift?)]
               [(right) (field-move st 'end #:extend? shift?)]
               [(backspace) (field-delete st 'to-start #:time (now))]
               [else #f])])]
    [(or (mod? e 'control) (mod? e 'meta)) #f]
    [else
     (case k
       [(backspace) (field-delete st (if alt? 'word-back 'back) #:time (now))]
       [(delete) (field-delete st (if alt? 'word-forward 'forward) #:time (now))]
       [(left) (field-move st (if alt? 'word-left 'left) #:extend? shift?)]
       [(right) (field-move st (if alt? 'word-right 'right) #:extend? shift?)]
       [(home up) (field-move st 'start #:extend? shift?)]
       [(end down) (field-move st 'end #:extend? shift?)]
       [(space) (field-insert st " " #:time (now))]
       [else
        (and (char? k) (not (char-iso-control? k))
             (field-insert st (string k) #:time (now)))])]))

(define (on-key el e)
  (cond
    [(and (eq? (key-event-key e) 'enter) (not (shortcut? e)) (not (mod? e 'control)) (not (mod? e 'meta)))
     (run-callback! el 'on-enter (field-text (state el))) #t]
    [else
     (define r (text-input-key (state el) e #:line-breaks (property el 'line-breaks)))
     (cond [(eq? r #t) #t] [r (update! el r) #t] [else #f])]))

(define (copy! st)
  (define s (field-selected-text st))
  (unless (string=? s "") ((current-clipboard) s)))

;; The composition in progress: (vector text start length), or #f.
(define (composition el) (hash-ref (element-data el) 'composition #f))

(define (on-text el e)
  (define t (text-event-text e))
  (case (text-event-type e)
    [(compose)
     (if (string=? t "")
         (hash-remove! (element-data el) 'composition)
         (hash-set! (element-data el) 'composition (vector t (text-event-start e) (text-event-length e))))
     (invalidate! el '(paint))
     #t]
    [(commit)
     (hash-remove! (element-data el) 'composition)
     (if (string=? t "") (invalidate! el '(paint)) (update! el (field-insert (state el) t #:time (event-time e) #:line-breaks (property el 'line-breaks))))
     #t]
    [else #f]))

(define (on-event el e)
  (case (event-type e)
    [(key-down) (and (element-enabled? el) (on-key el e))]
    [(compose commit) (and (element-enabled? el) (on-text el e))]
    [(pointer-down)
     (update! el (field-place (state el) (position-at el (event-x e)) #:extend? (mod? e 'shift)))
     #t]
    [(pointer-move)
     (cond [(has-state? el 'pressed) (update! el (field-place (state el) (position-at el (event-x e)) #:extend? #t)) #t]
           [else #f])]
    [(blur) (hash-set! (element-data el) 'first 0) (hash-remove! (element-data el) 'composition)
            (invalidate! el '(paint)) #f]
    [else #f]))

;; The field's text is one run, its selection the caret and the other end. set-value replaces the text
;; and replace-selection the selection, each as one edit, so it can be undone.
(define (field-semantics el)
  (define st (state el))
  (define text (field-text st))
  (define (insert! st s) (update! el (field-insert st s #:line-breaks (property el 'line-breaks))))
  (define (inside p) (max 0 (min p (string-length (field-text (state el))))))
  (semantics
   #:role 'text-input #:value text #:text text
   #:text-runs (lambda ()
                 (define b (element-bounds el))
                 (text-content (list (text-run 0 text (rect 0 0 (rect-w b) (rect-h b)))) (field-anchor st) (field-caret st)))
   #:actions
   (hasheq 'set-value (lambda (s) (insert! (field-select-all (state el)) (if (string? s) s "")))
           'replace-selection (lambda (s) (when (string? s) (insert! (state el) s)))
           'set-selection (lambda (p)
                            (when (and (pair? p) (exact-integer? (car p)) (exact-integer? (cdr p)))
                              (update! el (field-place (field-place (state el) (inside (car p))) (inside (cdr p))
                                                       #:extend? #t)))))))

(define-element text-field
  #:properties (append look-properties
                  (properties [value "" paint accessibility #:contract string?] [line-breaks 'space paint #:contract (or/c 'space 'keep)] [placeholder "" paint accessibility #:contract string?] [on-change #f #:contract (callback/c 1)] [on-enter #f #:contract (callback/c 1)]))
  #:content 'value
  #:intrinsic (lambda (el) (size (+ min-box-width (* 2 box-pad-x) (* 2 focus-margin)) (+ (hash-ref (element-look el) 'control-height) (* 2 focus-margin))))
  #:paint (lambda (el g w h)
            (define st (state el))
            (define-values (from to) (field-range st))
            (define focused? (and (has-state? el 'focused) (element-enabled? el)))
            (define c (composition el))
            (define caret-rect
              (cond
                [c ;; the composition in place of the selection, the caret at its selected part
                 (define-values (t cs) (values (vector-ref c 0) (vector-ref c 1)))
                 (define s (shown-text el (field-text st)))
                 (define shown (string-append (substring s 0 from) t (substring s to)))
                 (define caret (+ from (min cs (string-length t))))
                 (define first (first-visible g shown (first-of el) caret (inner-w el) (font el)))
                 (draw-text-input* g w h shown first caret caret caret
                                   (element-look el) (element-look el 'selection) (element-look el 'placeholder)
                                   #:focused? focused? #:marked (cons from (+ from (string-length t))))]
                [else
                 (draw-text-input* g w h (shown-text el (field-text st)) (first-of el) from to (field-caret st)
                                   (element-look el) (element-look el 'selection) (element-look el 'placeholder)
                                   #:placeholder (property el 'placeholder) #:focused? focused?)]))
            (hash-set! (element-data el) 'caret-rect caret-rect))
  #:on-event on-event
  #:focusable? #t
  #:role 'text-input
  #:semantics field-semantics)
