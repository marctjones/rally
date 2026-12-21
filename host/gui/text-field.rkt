#lang racket/base
;; The one-line text field (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"), replacing racket/gui's
;; text-field%: a control% (control.rkt) over a rackmac-text editor state (field-model.rkt). Caret,
;; selection, typing, Delete forward and back, arrow keys (Option for words, Command for the ends,
;; Shift to extend), Select All, Cut, Copy, Paste, Undo and Redo, a click to place the caret and a
;; drag to select. Its callback hears 'text-field on every change of text and 'text-field-enter on
;; Return, as text-field%'s does.
;;
;; Drawing: the box, the selection (while focused), the text and the caret. Text is never drawn
;; under a clip (look.rkt says why): the field scrolls by whole characters, `first` being the first
;; one shown, and draws only the characters that fit.
;;
;; An input method's composition (input-method.rkt) is drawn inline: in place of the selection,
;; underlined, the clause being converted more heavily, with the caret where the input method puts it.
;; It is not in the field's text until the input method commits it, as typing.
;;
;; Phase 3 replaces how the field is drawn with the engine's view in single-line mode; what it keeps
;; is this class's small interface (get-value, set-value, the callback) and field-model.rkt.
(require racket/class racket/gui/base racket/math
         "../../gfx.rkt" "../../look.rkt" "control.rkt" "../../field-model.rkt"
         "input-method.rkt")
(provide text-field-control% draw-text-field field-clipboard field-first-visible field-visible-end)

;; The clipboard the field cuts, copies and pastes through: an object answering
;; get-clipboard-string and set-clipboard-string, as the-clipboard does. A parameter so tests never
;; touch the person's clipboard.
(define field-clipboard (make-parameter the-clipboard))

(define label-gap 8)
(define min-box-width 120)

(define (label-width label)
  (if (and label (positive? (string-length label)))
      (+ (exact-ceiling (let-values ([(w h) (text-size (measure-gfx) label)]) w)) label-gap)
      0))

;; Width of s's characters [a, b) as drawn from x = 0 (combine? #f draws a run as the sum of its
;; characters, so this is where they land).
(define (span-width g s a b) (if (>= a b) 0 (text-width g (substring s a b) control-font)))

;; The last character boundary e >= first with s[first, e) inside inner-w.
(define (field-visible-end g s first inner-w)
  (define rest (substring s first))
  (let loop ([e (+ first (text-index-at g rest control-font inner-w))])
    (if (and (> e first) (> (span-width g s first e) inner-w)) (loop (sub1 e)) e)))

;; The first character to show so that the caret is in view and, when the text ends before the
;; box does, as much of it as fits is shown: the smallest f with s[f, caret) inside inner-w, then
;; kept at `first` where that already works.
(define (field-first-visible g s first caret inner-w)
  (define (smallest-from end)          ; smallest f with s[f, end) inside inner-w, by bisection
    (let loop ([lo 0] [hi end])
      (if (>= lo hi) lo
          (let ([mid (quotient (+ lo hi) 2)])
            (if (<= (span-width g s mid end) inner-w) (loop lo mid) (loop (add1 mid) hi))))))
  (define for-caret (smallest-from caret))
  (define fill (smallest-from (string-length s)))
  (max for-caret (min (min first caret) fill)))

;; The field in state st: label, the box, the text from `first`, the selection [from, to) and the
;; caret when focused. composition: #f, or (vector start end clause-start clause-end), the
;; composition's place in s (s then already holds it, from compose-into): underlined, no selection.
(define (draw-text-field g0 w h label s first from to caret st #:composition [comp #f])
  (define g (->gfx g0))
  (define lw (label-width label))
  (define on? (cstate-enabled? st))
  (define focused? (and on? (cstate-focused? st)))
  (when (positive? lw)
    (define-values (tw th) (text-size g label))
    (draw-text! g label 0 (floor (/ (- h th) 2)) control-font (text-ink st)))
  (define bx (+ lw focus-margin)) (define bw (max 0 (- w bx focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (draw-box! g bx by bw box-height #:fill (if on? 'surface 'line-highlight)
             #:line (if (and on? (cstate-hover? st) (not focused?)) 'text-2 'stroke) #:radius radius-sm)
  (define tx (+ bx box-pad-x)) (define inner-w (max 0 (- bw (* 2 box-pad-x))))
  (define end (field-visible-end g s first inner-w))
  (define (x-of p) (+ tx (span-width g s first (max first (min p end)))))
  (when (and focused? (not comp) (< from to) (< from end) (> to first))
    (gfx-set-smoothing! g 'aligned)
    (fill-rect! g (ink 'selection) (x-of from) (+ by text-pad-y) (- (x-of to) (x-of from)) (- box-height (* 2 text-pad-y))))
  (define shown (substring s first end))
  (define-values (tw th) (text-size g (if (string=? shown "") "X" shown)))
  (draw-text! g shown tx (floor (+ by (/ (- box-height th) 2))) control-font (text-ink st))
  (when comp
    (gfx-set-smoothing! g 'aligned)
    (define uy (- (+ by box-height) text-pad-y 1))
    (define (underline! a b thick)
      (define x0 (x-of (max a first))) (define x1 (x-of (min b end)))
      (when (> x1 x0) (fill-rect! g (text-ink st) (+ x0 1) (- uy (sub1 thick)) (max 1 (- x1 x0 2)) thick)))
    (underline! (vector-ref comp 0) (vector-ref comp 1) 1)
    (when (< (vector-ref comp 2) (vector-ref comp 3)) (underline! (vector-ref comp 2) (vector-ref comp 3) 2)))
  (when (and focused? (or comp (= from to)))
    (gfx-set-smoothing! g 'aligned)
    (define cx (floor (x-of caret)))
    (fill-rect! g (ink 'text) cx (+ by 4) 1 (- box-height 8)))
  (when focused? (draw-focus-ring! g bx by bw box-height #:radius radius-sm)))

(define text-field-control%
  (class control%
    (init [(text label) #f] [init-value ""] [min-width #f])
    (define label* text)
    (define st (make-field-state init-value))
    (define first 0)
    (define lw (label-width label*))
    ;; #t once the whole class body has run: a paint that comes sooner (macOS can paint while the
    ;; input method is attached) draws nothing, rather than reach a field not yet defined.
    (define ready? #f)
    (super-new [min-width (max (or min-width 0) (+ lw min-box-width (* 2 focus-margin)))]
               [min-height (+ box-height (* 2 focus-margin))] [stretchable-width #t])
    (inherit refresh fire! get-width get-height focus has-focus? set-cursor)
    (set-cursor (make-object cursor% 'ibeam))

    ;; The input method's composition: its text and the clause it has selected, in characters.
    (define comp "") (define comp-sel (cons 0 0))
    (define/public (composition-changed! text start len)
      (set! comp text) (set! comp-sel (cons start len))
      (refresh))
    (define/public (get-composition) comp)
    (define (end-composition!)
      (when (positive? (string-length comp))
        (discard-composition! this)
        (composition-changed! "" 0 0)))

    (define/public (get-value) (field-text st))
    ;; As text-field%'s set-value: replaces the text, no callback; undo starts afresh.
    (define/public (set-value v) (set! st (make-field-state v)) (set! first 0) (refresh))
    (define/public (get-editor-state) st)
    (define/override (get-label) label*)
    ;; A new label, the box moving to suit it: the palette's field reads "Line:" while a command asks
    ;; for its argument (docs/COMMAND-ARGS-DESIGN.md §5). The text, caret and focus stay.
    (define/override (set-label new)
      (unless (equal? new label*)
        (set! label* new)
        (set! lw (label-width new))
        (scroll!)
        (refresh)))

    (define (inner-w) (max 0 (- (get-width) lw (* 2 focus-margin) (* 2 box-pad-x))))
    (define (box-x) (+ lw focus-margin box-pad-x))
    (define (scroll!) (set! first (field-first-visible (measure-gfx) (field-text st) first (field-caret st) (inner-w))))

    ;; A new state: refresh, and tell the callback when the text changed.
    (define (update! new)
      (define changed? (not (string=? (field-text new) (field-text st))))
      (set! st new)
      (scroll!)
      (refresh)
      (when changed? (fire! 'text-field)))

    (define (now) (current-inexact-milliseconds))
    (define (position-at x)
      (define s (field-text st))
      (+ first (text-index-at (measure-gfx) (substring s first) control-font (- x (box-x)))))

    ;; Keyboard focus by Tab selects all the text, as on both platforms.
    (define/override (on-tab-in) (update! (field-select-all st)))

    (define/override (handle-mouse e)
      (case (send e get-event-type)
        [(left-down)
         (end-composition!)
         (unless (has-focus?) (focus))
         (update! (field-place st (position-at (send e get-x)) #:extend? (send e get-shift-down)))
         #t]
        [(motion) (cond [(send e get-left-down) (update! (field-place st (position-at (send e get-x)) #:extend? #t)) #t]
                        [else #f])]
        [else #f]))

    (define/override (handle-key e)
      (define code (send e get-key-code))
      (define cmd? (send e get-meta-down))
      (define opt? (send e get-alt-down))
      (define shift? (send e get-shift-down))
      (cond
        [cmd?
         (case (and (char? code) (char-downcase code))
           [(#\a) (update! (field-select-all st)) #t]
           [(#\c) (copy!) #t]
           [(#\x) (copy!) (update! (field-delete st 'back)) #t]
           [(#\v) (paste!) #t]
           [(#\z) (update! (if shift? (field-redo st) (field-undo st))) #t]
           [else
            (case code
              [(left) (update! (field-move st 'start #:extend? shift?)) #t]
              [(right) (update! (field-move st 'end #:extend? shift?)) #t]
              [(#\backspace) (update! (field-delete st 'to-start #:time (now))) #t]
              [else #f])])]
        [(send e get-control-down) #f]
        [else
         (case code
           [(#\return #\newline numpad-enter) (fire! 'text-field-enter) #t]
           [(#\backspace) (update! (field-delete st (if opt? 'word-back 'back) #:time (now))) #t]
           [(#\rubout delete) (update! (field-delete st (if opt? 'word-forward 'forward) #:time (now))) #t]
           [(left) (update! (field-move st (if opt? 'word-left 'left) #:extend? shift?)) #t]
           [(right) (update! (field-move st (if opt? 'word-right 'right) #:extend? shift?)) #t]
           [(home up) (update! (field-move st 'start #:extend? shift?)) #t]
           [(end down) (update! (field-move st 'end #:extend? shift?)) #t]
           [else
            (cond
              [(and (char? code) (not (char-iso-control? code)) (not (eqv? code #\tab)))
               (update! (field-insert st (string code) #:time (now)))
               #t]
              [else #f])])]))

    (define (copy!)
      (define s (field-selected-text st))
      (unless (string=? s "") (send (field-clipboard) set-clipboard-string s 0)))
    (define (paste!)
      (define s (send (field-clipboard) get-clipboard-string 0))
      (when (and s (positive? (string-length s))) (update! (field-insert st s #:event 'paste))))

    ;; Unfocused, a field shows the start of its text, as both platforms' fields do; it scrolls to
    ;; the caret once it has the focus.
    (define/override (on-size w h) (when (has-focus?) (scroll!)) (refresh))
    (define/override (on-focus on?)
      (unless on? (end-composition!))
      (if on? (scroll!) (set! first 0))
      (super on-focus on?))

    (define/override (draw-control g w h st*)
      (define-values (from to) (field-range st))
      (cond
        [(not ready?) (void)]
        [(string=? comp "")
         (draw-text-field g w h label* (field-text st) first from to (field-caret st) st*)
         (report-caret! (field-text st) first (field-caret st))]
        [else
         (define-values (shown c0 c1 caret) (compose-into (field-text st) from to comp (car comp-sel)))
         (define clause0 (+ c0 (car comp-sel)))
         (define clause1 (min c1 (+ clause0 (cdr comp-sel))))
         (define first* (field-first-visible (measure-gfx) shown first caret (inner-w)))
         (draw-text-field g w h label* shown first* caret caret caret st*
                          #:composition (vector c0 c1 clause0 clause1))
         (report-caret! shown first* caret)]))
    ;; Where the caret is, for the input method's candidate window.
    (define/private (report-caret! s first* caret)
      (define by (floor (/ (- (get-height) box-height) 2)))
      (input-method-caret! this (+ (box-x) (span-width (measure-gfx) s first* (max first* caret))) by 1 box-height))

    (attach-input-method! this this)
    (set! ready? #t)))
