#lang racket/base
;; The single-line text input as a Rally element (layer 4; design §11). Its model is field-model.rkt
;; (a rally-text editor state, with undo); the element keeps the state, how far the text is scrolled, and the caret's
;; affinity. The text is laid out as one line (text-layout.rkt), so the caret, the selection and a click are right in
;; any script: a selection may be two rectangles, and right-to-left text starts at the right.
;;
;;   (text-field "draft" #:placeholder "Name" #:on-change (lambda (s) ...))
;;               #:on-enter (lambda (el s) ...))
;;   (text-field-value el)   (set-text-field-value! el s)   (text-field-select-all! el)
;;
;; A field of something other than text (rally #139): #:format gives a value's text, #:parse a text's value or
;; (invalid message), and #:validate what is wrong with a value, a message or #f. #:value, on-change and on-enter are
;; then about values, and on-change hears only of right ones.
;;
;;   (text-field port #:format number->string #:parse (parse-with string->number "Enter a number")
;;               #:validate (lambda (n) (and (not (<= 1 n 65535)) "Between 1 and 65535")) #:on-change ...)
;;
;; What is typed stays as typed, "1." too, for as long as the value is the one it stands for. A wrong text is not
;; called wrong while it is being typed: the problem shows (the state 'invalid, on-problem, and to assistive technology)
;; when the field is left or Enter is pressed, or by text-field-check!, and goes as soon as the text is right. Until then
;; it is in no value: (text-field-pending? el) is a signal that says so, for a program that asks before it is lost.
;;
;; #:obscured? #t is for a password: a dot is drawn for each character, Copy and Cut do nothing, the keys that go by word
;; do not stop at its words, and assistive technology is given the dots.
;;
;; Keys: typing, Backspace and Delete (with Alt, by word), Left and Right (as drawn or in reading order,
;; text-layout.rkt's current-caret-order; with Alt, by word; with Shift, extending), Home and End, the shortcut modifier (Command on macOS, Control elsewhere) with
;; A, C, X, V, Z and Shift-Z. Enter calls on-enter. The pointer places the caret; a drag selects.
;; A second click selects the word, a third all of the text, and a drag then goes by words (rally #326).
;; A press on the selection drags its text once it moves (rally #248), and puts the caret there if it does not; a password
;; is not dragged. Text dropped on the field goes in where the pointer is, as one edit. #:drag and #:drop come first.
;; A right press, on the selection or off it, opens a menu of the editing commands (edit-menu.rkt); #:context-menu gives
;; another, and #f none.
;; #:suggestions is a list-view that a popup of the kind 'suggestions shows while the field is typed in, as
;; controls/combo-box.rkt does. While it is open Up, Down and the paging keys move in it, Return chooses its row, and
;; assistive technology follows that row. While it is closed the field leaves Up and Down to whoever would open it.
;; #:on-edit gets the text after each edit, right or wrong, where #:on-change gets right values.
;; Labels are separate elements beside it (a grid row), so this has no label of its own.
;; Input methods (input.rkt's text-event): a composition is drawn inline at the caret, in place of
;; the selection and underlined, with the caret at its selected part, until it is committed (inserted
;; as one edit) or emptied. The painter keeps the caret's rectangle under 'caret-rect in the
;; element's data, where the host finds it for the candidate window (root.rkt's root-caret-rect).
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" "../signal.rkt" "../root.rkt" "../input.rkt" "../private/paste.rkt" "../private/text-drag.rkt" "../drag.rkt"
         (only-in "../keys.rkt" default-text-keymap keymap-lookup)
         "../field-model.rkt" "../text-layout.rkt" "../pango-text.rkt"
         (only-in "../text-lib.rkt" grapheme-next grapheme-previous editor-state-text) (only-in "../text-view-state.rkt" word-range)
         (only-in "../action.rkt" edit/c) (only-in "../edit-menu.rkt" edit-menu edit-commands) (only-in "../look.rkt" focus-margin box-pad-x text-pad-y)
         "../controls/base.rkt")
(provide (rename-out [make-text-field text-field]) text-field-type text-field?
         (contract-out [text-field-value (-> text-field? any/c)]
                       [text-field-text (-> text-field? string?)]
                       [set-text-field-value! (-> text-field? any/c any)]
                       [text-field-enter-value! (-> text-field? any/c any)]
                       [text-field-reset! (-> text-field? any)]
                       [text-field-problem (-> text-field? (or/c #f string?))]
                       [text-field-pending? (-> text-field? signal?)]
                       [text-field-check! (-> text-field? (or/c #f string?))]
                       [struct invalid ([message string?])]
                       [parse-with (-> (-> string? any/c) string? (-> string? any/c))]
                       [text-field-select-all! (-> text-field? any)]
                       [draw-text-input*
                        (->* (gfx? real? real? string? (or/c #f (>=/c 0)) exact-nonnegative-integer? exact-nonnegative-integer?
                                   exact-nonnegative-integer? hash? hash? hash?)
                             (#:placeholder string? #:focused? any/c
                              #:marked (or/c #f (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))
                              #:affinity affinity/c)
                             rect?)]
                       [text-input-scroll
                        (->* (string? any/c (or/c #f (>=/c 0)) exact-nonnegative-integer? (>=/c 0)) (affinity/c)
                             (or/c #f (>=/c 0)))]
                       [text-input-arrow (-> any/c key-event? string? any/c affinity/c (values any/c affinity/c))]
                       [text-input-press
                        (->* (any/c string? any/c (or/c #f (>=/c 0)) (>=/c 0) real? exact-positive-integer?) (#:obscured? any/c)
                             (values any/c list? affinity/c))]
                       [text-input-drag
                        (-> any/c list? string? any/c (or/c #f (>=/c 0)) (>=/c 0) real? (values any/c affinity/c))]
                       [line-break-symbols (-> string? string?)]
                       [text-input-edit (->* (any/c edit/c) (#:obscured? any/c) any)]
                       [text-input-key (->* (any/c key-event?) (#:obscured? any/c) any/c)]))

(define min-box-width 120)

;; ---- the painter ----------------------------------------------------------------------------------

;; s as one line in font, its characters from a to b in ink2. s holds no line break (line-break-symbols).
(define (lay s font [ink "black"] [a 0] [b 0] [ink2 ink])
  (define n (string-length s))
  (define runs (if (and (< a b) (not (equal? ink ink2)))
                   (for/list ([from (in-list (list 0 a b))] [to (in-list (list a b n))] [i (in-list (list ink ink2 ink))] #:when (< from to))
                     (styled-run (substring s from to) font i))
                   (list (styled-run s font ink))))
  (lay-out-text (current-text-shaper) runs))

;; Where the line's left edge goes in a box inner-w wide. scroll: how much of a line too long for the box is hidden
;; at its left, or #f to show the line's start, which is at the right in right-to-left text.
(define (origin l scroll inner-w)
  (define spare (- inner-w (text-layout-width l)))
  (cond [(>= spare 0) (if (text-layout-rtl? l) spare 0)]
        [scroll (- (min scroll (- spare)))]
        [else (if (text-layout-rtl? l) spare 0)]))

;; The scroll that shows the caret in inner-w, moving as little as it can from scroll; #f when the line fits. For
;; any element that draws a line of text with draw-text-input* (a grid's cell editor).
(define (text-input-scroll s font scroll caret inner-w [affinity 'after])
  (define l (lay s font))
  (define hidden (- (text-layout-width l) inner-w))
  (cond
    [(<= hidden 0) #f]
    [else
     (define x (rect-x (text-layout-caret l caret affinity)))
     (define now (- (origin l scroll inner-w)))
     (max 0 (min hidden (max (- x inner-w) (min now x))))]))

;; Whether typing goes to el, or will again when its menu closes: it shows its caret and its ring.
(define (active? el) (and (or (has-state? el 'focused) (has-state? el 'menu)) (element-enabled? el)))

;; look: the box and its text; sel-look: the 'selection part; ph-look: the 'placeholder part.
;; scroll: text-input-scroll's. affinity: the caret's side (text-layout.rkt).
;; marked: (cons a b), the characters of s that are an input method's composition, underlined.
;; -> the caret's rectangle, in the element's coordinates.
(define (draw-text-input* g w h s scroll from to caret look sel-look ph-look
                          #:placeholder [placeholder ""] #:focused? [focused? #f] #:marked [marked #f] #:affinity [affinity 'after])
  (define box-height (look-ref look 'control-height 22))
  (define font (look-ref look 'font)) (define ink (look-ref look 'foreground))
  (define by (floor (/ (- h box-height) 2)))
  (draw-box* g 0 by w box-height look)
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
      (define ground (look-ref sel-look 'background))
      (when (and selected? ground)
        (each-span from to (lambda (x sw) (fill-rect! g ground x (+ by text-pad-y) sw (- box-height (* 2 text-pad-y))))))
      (cond
        [(and (string=? s "") (not (string=? placeholder "")))
         (define p (lay (line-break-symbols placeholder) font (look-ref ph-look 'foreground ink)))
         (draw-line! p (+ inner-x (origin p #f inner-w)))]
        [else (draw-line! l tx)])
      (when marked
        (each-span (car marked) (cdr marked) (lambda (x mw) (fill-rect! g ink x (+ ty th) mw 1))))))
  (define caret-x (floor (+ tx (rect-x (text-layout-caret l caret affinity)))))
  (when (and focused? (= from to))
    (fill-rect! g ink caret-x (+ by 4) 1 (- box-height 8)))
  (when focused? (draw-focus-ring* g 0 by w box-height look))
  (rect caret-x (+ by 4) 1 (- box-height 8)))

;; Left or Right without a modifier but Shift, for any element that edits a line of text: the next state and the
;; caret's affinity, or #f and the old affinity when e is another key. s is the state's text as it is drawn. The
;; step follows current-caret-order; on a selection, without Shift, the caret goes to the edge on that side.
(define (text-input-arrow st e s font affinity)
  (define dir (key-event-key e))
  (cond
    [(or (not (memq dir '(left right))) (shortcut? e) (mod? e 'alt) (mod? e 'control) (mod? e 'meta)) (values #f affinity)]
    [else
     (define l (lay s font))
     (define extend? (mod? e 'shift))
     (define-values (from to) (field-range st))
     (define-values (p side)
       (cond
         [(and (< from to) (not extend?))
          (define from-left? (<= (rect-x (text-layout-caret l from 'after)) (rect-x (text-layout-caret l to 'before))))
          (if (eq? from-left? (eq? dir 'left)) (values from 'after) (values to 'before))]
         [(eq? (current-caret-order) 'visual) (text-layout-move l (field-caret st) affinity dir)]
         [(eq? (eq? dir 'left) (text-layout-rtl? l)) (values (grapheme-next s (field-caret st)) 'after)]
         [else (values (grapheme-previous s (field-caret st)) 'after)]))
     (values (field-place st p #:extend? extend?) side)]))

;; The place in s, a line drawn in font in inner-w with this scroll, nearest x from where that room starts; and which side
;; of the place.
(define (text-input-hit s font scroll inner-w x)
  (define l (lay s font))
  (text-layout-hit l (- x (origin l scroll inner-w)) 0))
;; What a click at p selects, the first, the second or a later one: nothing, the word, all of the text. The words of a
;; password are not shown by what is selected either.
(define (unit-at st p n obscured?)
  (define all (string-length (field-text st)))
  (cond [(= n 1) (values p p)]
        [(or (>= n 3) obscured?) (values 0 all)]
        [else (word-range (editor-state-text st) p)]))
;; The pointer on a line of text, for any element that edits one. s is the state's text as it is drawn, the rest as in
;; text-input-hit. A press, the clicks-th in a row, puts the caret there or selects such a unit: the next state, the press,
;; and the caret's affinity. A drag extends the selection from that press's unit to the one at x.
(define (text-input-press st s font scroll inner-w x clicks #:obscured? [obscured? #f])
  (define n (min 3 clicks))
  (define-values (p side) (text-input-hit s font scroll inner-w x))
  (define-values (from to) (unit-at st p n obscured?))
  (values (between st from to) (list n from to obscured?) (if (= n 1) side 'after)))
(define (text-input-drag st press s font scroll inner-w x)
  (define-values (n a b obscured?) (apply values press))
  (define-values (p side) (text-input-hit s font scroll inner-w x))
  (cond [(= n 1) (values (field-place st p #:extend? #t) side)]
        [else (define-values (from to) (unit-at st p n obscured?))
              (values (if (< from a) (between st b from) (between st a (max to b))) 'after)]))
(define (between st anchor caret) (field-place (field-place st anchor) caret #:extend? #t))

;; Line breaks and tabs as symbols, one character for one, so positions in the text are positions in
;; what is drawn: how a field that keeps them (#:line-breaks 'keep) and a grid's cells show them.
(define (line-break-symbols s)
  (if (regexp-match? #rx"[\r\n\t\u2028\u2029]" s)
      (list->string (for/list ([ch (in-string s)])
                      (case ch [(#\newline #\u2028 #\u2029) #\u23CE] [(#\return) #\u21B5] [(#\tab) #\u2192] [else ch])))
      s))
;; What a field draws for s: a dot for each character of a password.
(define (shown-text el s) (if (property el 'obscured?) (make-string (string-length s) #\u2022) (line-break-symbols s)))

;; ---- the element ----------------------------------------------------------------------------------

;; What #:parse answers for a text that is no value, and why.
(struct invalid (message) #:transparent)
;; A #:parse from a procedure that answers #f for a text it cannot read, as string->number does.
(define ((parse-with proc message) s) (or (proc s) (invalid message)))

;; A value's text.
(define (text-of el v)
  (define fmt (property el 'format))
  (cond [fmt (fmt v)]
        [(string? v) v]
        [else (raise-arguments-error 'text-field "a value that is not a string needs #:format" "value" v)]))
;; A text's value, or an `invalid`.
(define (read-value el s)
  (define parse (property el 'parse)) (define validate (property el 'validate))
  (define v (if parse (parse s) s))
  (define problem (and validate (not (invalid? v)) (validate v)))
  (if problem (invalid problem) v))

;; The editing state, kept with the element, and under 'for the value it was made for or last stood for. Another
;; 'value, set from outside, starts a new state; typing keeps the two in step, so its own changes never do.
(define (state el)
  (define v (property el 'value))
  (define d (element-data el))
  (define st (hash-ref d 'state #f))
  (cond [(and st (equal? v (hash-ref d 'for))) st]
        [else (define new (make-field-state (text-of el v) #:line-breaks (property el 'line-breaks)))
              (hash-set! d 'state new)
              (hash-set! d 'for v)
              (for ([k (in-list '(scroll problem edited?))]) (hash-remove! d k))
              new]))
(define (scroll-of el) (hash-ref (element-data el) 'scroll #f))
(define (affinity-of el) (hash-ref (element-data el) 'affinity 'after))
(define (text-field-text el) (field-text (state el)))
(define (text-field-value el) (property el 'value))
(define (set-text-field-value! el v)
  (text-of el v)   ; one with no text is refused before it is the value
  (set-property! el 'value v)
  (text-field-reset! el))
;; Puts v's text in as if it were typed: one edit, which undo takes back, checked and reported as typing is.
(define (text-field-enter-value! el v)
  (define s (text-of el v))
  (unless (string=? s (text-field-text el))   ; no change, and nothing to undo
    (update! el (field-insert (field-select-all (state el)) s #:line-breaks (property el 'line-breaks)))))
;; Puts back the text of the value the field has, in place of what was typed. A field that follows a signal still does.
(define (text-field-reset! el)
  (unless (string=? (text-of el (property el 'value)) (text-field-text el))
    (hash-remove! (element-data el) 'state)
    (invalidate! el '(paint accessibility)))
  (set-problem! el #f)
  (sync-pending! el))

;; Whether what is typed is no value, and so is nowhere but here: a signal, made when it is first asked for.
(define (text-field-pending? el)
  (signal-map values
    (hash-ref! (element-data el) 'pending
               (lambda ()
                 (watch-properties! el '(value parse validate) (lambda () (sync-pending! el)))
                 (signal (pending-now? el))))))
(define (pending-now? el)
  (define s (text-field-text el))
  (and (not (string=? s (text-of el (property el 'value)))) (invalid? (read-value el s))))
(define (sync-pending! el)
  (define pending (hash-ref (element-data el) 'pending #f))
  (when pending (signal-set! pending (pending-now? el))))

;; What is shown to be wrong with the text, or #f.
(define (text-field-problem el) (state el) (hash-ref (element-data el) 'problem #f))
(define (set-problem! el message)
  (unless (equal? message (text-field-problem el))
    (if message (hash-set! (element-data el) 'problem message) (hash-remove! (element-data el) 'problem))
    (invalidate! el '(style paint accessibility))
    (run-callback! el 'on-problem message)))
;; Shows what is wrong with the text now, and answers it.
(define (text-field-check! el)
  (define v (read-value el (text-field-text el)))
  (set-problem! el (and (invalid? v) (invalid-message v)))
  (text-field-problem el))
;; The field was left: a text that was typed in is checked, and a right one becomes its value's own text.
(define (settle! el)
  (define st (state el))
  (when (and (hash-ref (element-data el) 'edited? #f) (not (text-field-check! el)) (property el 'format))
    (define s (text-of el (property el 'value)))
    (unless (string=? s (field-text st))
      (hash-set! (element-data el) 'state (field-insert (field-select-all st) s #:line-breaks (property el 'line-breaks))))))
;; Selects the whole text, as Tab into a field does on macOS: a program that hands the field the
;; keyboard (a find bar opening over a query) selects what is there so typing replaces it.
(define (text-field-select-all! el) (update! el (field-select-all (state el))))

(define (inner-w el) (max 0 (- (rect-w (element-bounds el)) (* 2 box-pad-x))))
(define (font el) (hash-ref (element-look el) 'font))

;; A new state: scroll to the caret, repaint, and report a changed text. After an edit the caret stays by what was
;; typed, the character before it.
(define (update! el new [side 'after])
  (define old (state el))
  (hash-set! (element-data el) 'state new)
  (define affinity (if (string=? (field-text new) (field-text old)) side 'before))
  (hash-set! (element-data el) 'affinity affinity)
  (hash-set! (element-data el) 'scroll
             (text-input-scroll (shown-text el (field-text new)) (font el) (scroll-of el) (field-caret new) (inner-w el) affinity))
  (invalidate! el '(paint accessibility))
  (unless (string=? (field-text new) (field-text old))
    (hash-set! (element-data el) 'edited? #t)
    (define v (read-value el (field-text new)))
    (cond
      ;; not a value yet: the last right one stays, and nothing is said unless something was already wrong
      [(invalid? v) (when (text-field-problem el) (set-problem! el (invalid-message v)))]
      [else
       (set-problem! el #f)
       (unless (equal? v (property el 'value))
         (hash-set! (element-data el) 'for v)
         (set-uncontrolled! el 'value v)
         (run-callback! el 'on-change v))])
    (sync-pending! el)
    (run-callback! el 'on-edit (field-text new))))

;; Its suggestions, while they are open, or #f.
(define (open-suggestions el)
  (define s (property el 'suggestions)) (define r (element-root-of el))
  (and s r (memq s (root-overlays r)) s))
;; What a key does to the suggestions: #t when it was theirs, 'leave when the field is to leave it alone, #f when it is
;; the field's.
(define (suggestions-key! el e)
  (define s (open-suggestions el))
  (define k (key-event-key e))
  (cond
    [(not (and (property el 'suggestions) (null? (event-mods e)))) #f]
    [(and s (memq k '(up down page-up page-down))) (fire! s e) #t]
    [(and s (eq? k 'enter)) (and (property s 'selected) (begin (fire! s e) #t))]
    [else (and (memq k '(up down)) 'leave)]))

;; The place in the text nearest x, and which side of it.
(define (position-at el x)
  (text-input-hit (shown-text el (field-text (state el))) (font el) (scroll-of el) (inner-w el) (- x box-pad-x)))
;; Whether x is on the selection as it was last drawn, which may be in two pieces. A field that had not the keyboard
;; showed none, though a press has given it the keyboard by the time it asks.
(define (on-selection? el x)
  (define-values (from to) (field-range (state el)))
  (define l (lay (shown-text el (field-text (state el))) (font el)))
  (define tx (- x box-pad-x (origin l (scroll-of el) (inner-w el))))
  (and (< from to) (hash-ref (element-data el) 'selection-drawn? #f) (for/or ([s (in-list (text-layout-selection l from to))]) (<= (rect-x s) tx (rect-right s)))))
;; Its own menu: a password can be put in, but not taken out.
(define (own-menu el) (edit-menu #:commands (if (property el 'obscured?) '(paste select-all) edit-commands)))

;; Puts the caret, or with extend? the selection's end, at the character nearest x.
(define (place-at! el x extend?)
  (define-values (pos side) (position-at el x))
  (update! el (field-place (state el) pos #:extend? extend?) side))

;; The press is 'press in the element's data until the button is let go.
(define (press-at! el x clicks)
  (define-values (st press side)
    (text-input-press (state el) (shown-text el (text-field-text el)) (font el) (scroll-of el) (inner-w el) (- x box-pad-x) clicks
                      #:obscured? (property el 'obscured?)))
  (hash-set! (element-data el) 'press press)
  (update! el st side))
(define (extend-to! el x)
  (define press (hash-ref (element-data el) 'press #f))
  (cond
    [press (define-values (st side)
             (text-input-drag (state el) press (shown-text el (text-field-text el)) (font el) (scroll-of el) (inner-w el) (- x box-pad-x)))
           (update! el st side)]
    [else (place-at! el x #t)]))

;; ---- dragging text ----------------------------------------------------------------------------------
;; 'pressed-on, in the element's data: the button went down on the selection, and has not moved yet nor been let go.
;; 'dragged: what is being dragged out, (vector data text from to), with the field's text as it was then.
;; 'drop-at: where what is over the field would go, (cons position side).

(define (drags-at? el x)
  (and (element-enabled? el) (not (property el 'obscured?)) (not (composition el)) (on-selection? el x)))
(define (drag-of el x y)
  (define d (element-data el))
  (and (hash-ref d 'pressed-on #f)
       (let* ([st (state el)] [data (drag-data #:text (field-selected-text st))])
         (define-values (from to) (field-range st))
         (hash-remove! d 'pressed-on)
         (hash-set! d 'dragged (vector data (field-text st) from to))
         (text-drag data #:actions '(move copy) #:on-end (lambda (action) (dragged-away! el action))))))
;; Elsewhere took it: what was moved goes, if the text is still the one it was dragged from.
(define (dragged-away! el action)
  (define was (dragged el))
  (hash-remove! (element-data el) 'dragged)
  (when (and was (eq? action 'move))
    (define-values (from to) (values (vector-ref was 2) (vector-ref was 3)))
    (update! el (field-delete (field-place (field-place (state el) from) to #:extend? #t) 'back)))
  ;; what the field put off when it was left
  (unless (has-state? el 'focused) (settle! el) (hash-remove! (element-data el) 'scroll) (invalidate! el '(paint))))
(define (dragged el)
  (define was (hash-ref (element-data el) 'dragged #f))
  (and was (string=? (vector-ref was 1) (text-field-text el)) was))

(define (set-drop-at! el at)
  (unless (equal? at (hash-ref (element-data el) 'drop-at #f))
    (if at (hash-set! (element-data el) 'drop-at at) (hash-remove! (element-data el) 'drop-at))
    (invalidate! el '(paint))))
;; Where e's text would go: (values position side moved), moved the range that goes from this same field. The position is
;; #f when a drop there leaves the text as it is: on the very text that is dragged.
(define (drop-place el e action)
  (define-values (p side) (position-at el (drop-event-x e)))
  (define was (dragged el))
  (define own (and was (eq? (vector-ref was 0) (drop-event-data e)) (cons (vector-ref was 2) (vector-ref was 3))))
  (define moved (and own (eq? action 'move) own))
  (values (and (not (and own (if moved (<= (car own) p (cdr own)) (< (car own) p (cdr own))))) p) side moved))
(define (drop-of el)
  (drop-target
   #:over (lambda (e)
            (define action (and (dropped-text (drop-event-data e)) (not (composition el)) (drop-event-action e)))
            (define-values (p side _moved) (if action (drop-place el e action) (values #f #f #f)))
            (set-drop-at! el (and p (cons p side)))
            action)
   #:on-leave (lambda () (set-drop-at! el #f))
   #:on-drop (lambda (e action)
               (define-values (p _side moved) (drop-place el e action))
               (define own? (let ([was (dragged el)]) (and was (eq? (vector-ref was 0) (drop-event-data e)))))
               (when own? (hash-remove! (element-data el) 'dragged))   ; nothing is left for dragged-away!
               (define r (element-root-of el))
               (when r (root-focus! r el))
               (when p
                 (update! el (field-drop (state el) (dropped-text (drop-event-data e)) (min p (string-length (text-field-text el)))
                                         #:moved moved #:line-breaks (property el 'line-breaks)))))))

;; A sideways step of the wheel, which a drag held at the field's edge takes too: a line too long for the box moves.
;; #f when it cannot.
(define (scroll-sideways! el steps)
  (define l (lay (shown-text el (text-field-text el)) (font el)))
  (define hidden (- (text-layout-width l) (inner-w el)))
  (define now (- (origin l (scroll-of el) (inner-w el))))
  (define next (max 0 (min hidden (+ now (* steps wheel-step)))))
  (and (> hidden 0) (not (= next now))
       (begin (hash-set! (element-data el) 'scroll next) (invalidate! el '(paint accessibility)) #t)))

;; One key on a field state, for any element that edits a line of text (this field, a grid's cell
;; editor): the next state, #t when the key was used with no change of state (a copy), 'paste when the
;; element is to ask for the clipboard's text (paste-clipboard!), or #f when the key is not an editing
;; key (Enter, Tab, Escape and the shortcuts it does not know are the element's).
(define (text-input-edit st edit #:obscured? [obscured? #f])
  (define-values (from to) (field-range st))
  (case (if (and obscured? (memq edit '(copy cut))) 'refused edit)
    [(refused) #t]
    [(select-all) (field-select-all st)]
    [(copy) (copy! st) #t]
    [(cut) (copy! st) (if (< from to) (field-delete st 'back) #t)]
    [(paste) 'paste]
    [(undo) (field-undo st)]
    [(redo) (field-redo st)]))

(define (whole-for-word command)
  (case command [(word-back) 'text-start] [(word-forward) 'text-end]
    [(delete-word-back) 'delete-to-row-start] [(delete-word-forward) 'delete-forward] [else command]))
(define (text-input-key st e #:obscured? [obscured? #f])
  (define k (key-event-key e))
  (define-values (command shift?) (keymap-lookup (default-text-keymap) k (key-event-mods e)))
  (define (move where) (field-move st where #:extend? shift?))
  (define (delete what) (field-delete st what #:time (event-time e)))
  (define (insert s) (field-insert st s #:time (event-time e)))
  ;; where the words of a password are is not shown by the caret either
  (case (if obscured? (whole-for-word command) command)
    [(left right) (move command)]
    [(word-back) (move 'word-left)] [(word-forward) (move 'word-right)]
    ;; there is one line, so Up goes to its start and Down to its end
    [(up row-start text-start) (move 'start)] [(down row-end text-end) (move 'end)]
    [(delete-back) (delete 'back)] [(delete-forward) (delete 'forward)]
    [(delete-word-back) (delete 'word-back)] [(delete-word-forward) (delete 'word-forward)]
    [(delete-to-row-start) (delete 'to-start)]
    [(select-all copy cut paste undo redo) (text-input-edit st command #:obscured? obscured?)]
    [(#f) (cond [(or (mod? e 'control) (mod? e 'meta)) #f]
                [(and (char? k) (not (char-iso-control? k))) (insert (string k))]
                [else #f])]
    [else #f]))

;; The keys that step a field with #:on-step: by one, or by ten.
(define (key-step e)
  (and (null? (event-mods e))
       (case (key-event-key e) [(up) 1] [(down) -1] [(page-up) 10] [(page-down) -10] [else #f])))
(define (on-key el e)
  (cond
    [(suggestions-key! el e) => (lambda (whose) (eq? whose #t))]
    [(and (property el 'on-step) (key-step e)) => (lambda (by) (run-callback! el 'on-step by) #t)]
    [(and (eq? (key-event-key e) 'enter) (not (shortcut? e)) (not (mod? e 'control)) (not (mod? e 'meta)))
     (let ([s (open-suggestions el)]) (when s (root-dismiss-overlay! (element-root-of el) s)))
     (unless (text-field-check! el) (run-callback! el 'on-enter (read-value el (text-field-text el))))
     #t]
    [else
     (define-values (moved side) (text-input-arrow (state el) e (shown-text el (field-text (state el))) (font el) (affinity-of el)))
     (define r (or moved (text-input-key (state el) e #:obscured? (property el 'obscured?))))
     (take! el r (if moved side 'after))]))
(define (on-edit el e) (take! el (text-input-edit (state el) (event-type e) #:obscured? (property el 'obscured?)) 'after))
;; What text-input-key or text-input-edit answered: the field's new state, 'paste, #t for used, #f for not.
(define (take! el r side)
  (cond [(eq? r 'paste)
         (paste-clipboard! el (lambda (s) (update! el (field-insert (state el) s #:event 'paste
                                                                    #:line-breaks (property el 'line-breaks)) 'after)))
         #t]
        [(eq? r #t) #t]
        [r (update! el r side) #t]
        [else #f]))

(define (copy! st)
  (define s (field-selected-text st))
  (unless (string=? s "") (copy-to-clipboard! s)))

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
    [(copy cut paste select-all undo redo) (and (element-enabled? el) (on-edit el e))]
    [(pointer-down)
     (hash-remove! (element-data el) 'pressed-on)
     (hash-remove! (element-data el) 'press)
     (cond
       [(and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift)) (drags-at? el (event-x e)))
        (hash-set! (element-data el) 'pressed-on #t)]
       [else
        (claim-press! el)
        ;; the other button keeps a selection it is pressed on, for the menu about it
        (unless (and (eq? (pointer-event-button e) 'right) (on-selection? el (event-x e)))
          (if (mod? e 'shift) (place-at! el (event-x e) #t) (press-at! el (event-x e) (pointer-event-clicks e))))])
     #t]
    [(pointer-move)
     (cond [(not (has-state? el 'pressed)) #f]
           [else (unless (hash-ref (element-data el) 'pressed-on #f) (extend-to! el (event-x e))) #t])]
    [(pointer-up)
     (when (hash-ref (element-data el) 'pressed-on #f)
       (hash-remove! (element-data el) 'pressed-on)
       (place-at! el (event-x e) #f))
     #f]
    [(wheel) (and (not (zero? (wheel-event-dx e))) (scroll-sideways! el (wheel-event-dx e)))]
    ;; the menu about the field takes the keys for a while: the field is not left
    ;; nor is one whose text is on its way elsewhere, which the text it was dragged from has to wait for
    [(blur) (unless (or (has-state? el 'menu) (hash-ref (element-data el) 'dragged #f)) (settle! el) (hash-remove! (element-data el) 'scroll))
            (hash-remove! (element-data el) 'composition)
            (invalidate! el '(paint)) #f]
    [else #f]))

;; A field that is stepped offers it to assistive technology, with the number and the range it is in.
(define (step-actions el h)
  (define (by n) (lambda (arg) (run-callback! el 'on-step n)))
  (if (property el 'on-step) (hash-set* h 'increment (by 1) 'decrement (by -1)) h))
(define (number-extras el)
  (define range (property el 'range)) (define v (property el 'value))
  (for/list ([name (in-list '(number min max))] [n (in-list (if range (list v (car range) (cdr range)) '()))] #:when (rational? n))
    (cons name n)))

;; The field's text is one run, its selection the caret and the other end. set-value replaces the text
;; and replace-selection the selection, each as one edit, so it can be undone.
(define (field-semantics el)
  (define st (state el))
  (define shown (shown-text el (field-text st)))
  (define text (if (property el 'obscured?) shown (field-text st)))
  (define (insert! st s) (update! el (field-insert st s #:line-breaks (property el 'line-breaks))))
  (define (inside p) (max 0 (min p (string-length (field-text (state el))))))
  (semantics
   #:role 'text-input #:value text #:text text
   #:states (append (cond [(not (property el 'suggestions)) '()] [(open-suggestions el) '(expanded)] [else '(collapsed)])
                    (if (text-field-problem el) '(invalid) '()) (if (property el 'obscured?) '(protected) '()))
   #:relations (let ([s (open-suggestions el)]) (if s (hasheq 'controls (list s)) (hasheq)))
   #:extras (append (let ([p (text-field-problem el)]) (if p (list (cons 'description p)) '()))
                    (number-extras el))
   #:text-runs (lambda ()
                 (define b (element-bounds el))
                 (text-content (list (text-run 0 text (rect 0 0 (rect-w b) (rect-h b)))) (field-anchor st) (field-caret st) (string-length text)))
   #:text-bounds (lambda (from to)
                   (define l (lay shown (font el)))
                   (define n (string-length text))
                   (define x (+ box-pad-x (origin l (scroll-of el) (inner-w el))))
                   (define h (rect-h (element-bounds el)))
                   (define-values (a b) (values (min from n) (min to n)))
                   (define spans (if (< a b) (text-layout-selection l a b) (list (text-layout-caret l a 'after))))
                   (for/list ([s (in-list spans)]) (rect (+ x (rect-x s)) 0 (if (< a b) (rect-w s) 0) h)))
   #:actions
   (step-actions el
    (hasheq 'set-value (lambda (s) (insert! (field-select-all (state el)) (if (string? s) s "")))
           'replace-selection (lambda (s) (when (string? s) (insert! (state el) s)))
           'set-selection (lambda (p)
                            (when (and (pair? p) (exact-integer? (car p)) (exact-integer? (cdr p)))
                              (update! el (field-place (field-place (state el) (inside (car p))) (inside (cdr p))
                                                       #:extend? #t))))))))

(define-element text-field
  #:keeps '(state for edited? problem scroll affinity)
  #:properties (append look-properties
                  (properties [value "" style paint accessibility] [obscured? #f paint accessibility #:contract boolean?] [line-breaks 'space paint #:contract (or/c 'space 'keep)] [placeholder "" paint accessibility #:contract string?]
                              [format #f #:contract (or/c #f (takes/c (-> any/c string?)))]
                              [parse #f #:contract (or/c #f (takes/c (-> string? (or/c any/c invalid?))))]
                              [validate #f #:contract (or/c #f (takes/c (-> any/c (or/c #f string?))))]
                              [on-change #f #:contract (or/c #f (takes/c (-> any/c any)))]
                              [on-enter #f #:contract (or/c #f (takes/c (-> any/c any)))]
                              ;; what Up, Down and the paging keys do instead of moving the caret: a number of steps
                              [on-step #f accessibility #:contract (or/c #f (takes/c (-> exact-integer? any)))]
                              [range #f accessibility #:contract (or/c #f (cons/c real? real?))]
                              [on-problem #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
                              [on-edit #f #:contract (or/c #f (takes/c (-> string? any)))]
                              [suggestions #f accessibility #:contract (or/c #f element?)]
                              [context-menu own-menu #:contract (or/c #f list? (takes/c (-> (or/c #f list? element?))) (takes/c (-> element? (or/c #f list? element?))))]))
  #:content 'value
  #:intrinsic (lambda (el) (size (+ min-box-width (* 2 box-pad-x)) (hash-ref (element-look el) 'control-height)))
  #:outline (lambda (el w h)
              (define box-height (look-ref (element-look el) 'control-height 22))
              (rect 0 (floor (/ (- h box-height) 2)) w box-height))
  #:overflow (lambda (el) (if (active? el) focus-margin 0))
  #:paint (lambda (el g w h)
            (define st (state el))
            (define-values (from to) (field-range st))
            (define focused? (active? el))
            (define c (composition el))
            (define caret-rect
              (cond
                [c ;; the composition in place of the selection, the caret at its selected part
                 (define-values (t cs) (values (vector-ref c 0) (vector-ref c 1)))
                 (define s (shown-text el (field-text st)))
                 (define shown (string-append (substring s 0 from) (shown-text el t) (substring s to)))
                 (define caret (+ from (min cs (string-length t))))
                 (define scroll (text-input-scroll shown (font el) (scroll-of el) caret (inner-w el) 'before))
                 (draw-text-input* g w h shown scroll caret caret caret
                                   (element-look el) (element-look el 'selection) (element-look el 'placeholder)
                                   #:focused? focused? #:affinity 'before #:marked (cons from (+ from (string-length t))))]
                [else
                 (draw-text-input* g w h (shown-text el (field-text st)) (scroll-of el) from to (field-caret st)
                                   (element-look el) (element-look el 'selection) (element-look el 'placeholder)
                                   #:placeholder (property el 'placeholder) #:focused? focused? #:affinity (affinity-of el))]))
            (hash-set! (element-data el) 'selection-drawn? (and focused? (not c) (< from to)))
            (define at (hash-ref (element-data el) 'drop-at #f))
            (when at
              (define l (lay (shown-text el (field-text st)) (font el)))
              (define x (+ box-pad-x (origin l (scroll-of el) (inner-w el)) (rect-x (text-layout-caret l (min (car at) (string-length (field-text st))) (cdr at)))))
              (fill-rect! g (look-ref (element-look el) 'foreground) (floor (max box-pad-x (min x (+ box-pad-x (inner-w el)))))
                          (rect-y caret-rect) 1 (rect-h caret-rect)))
            (hash-set! (element-data el) 'caret-rect caret-rect))
  #:on-event on-event
  #:cursor (lambda (el x y)
             (define pressed-on? (hash-ref (element-data el) 'pressed-on #f))
             (if (or pressed-on? (and (not (has-state? el 'pressed)) (drags-at? el x))) 'default 'text))
  #:drag drag-of
  #:drop drop-of
  #:states (lambda (el) (if (text-field-problem el) '(invalid) '()))
  #:active-row (lambda (el) (let ([s (open-suggestions el)]) (and s (property s 'selected) (focus-in s))))
  #:edits (lambda (el) (cond [(not (element-enabled? el)) (hasheq)]
                        [(property el 'obscured?) (hash-set* (field-edits (state el)) 'copy #f 'cut #f)]
                        [else (field-edits (state el))]))
  #:focusable? #t
  #:role 'text-input
  #:semantics field-semantics)

;; A value with no text is refused where the field is made, not when it is first drawn.
(define make-text-field
  (element-constructor-of 'text-field
    (make-keyword-procedure
     (lambda (kws vals . content)
       (define el (keyword-apply text-field kws vals content))
       (text-of el (property el 'value))
       el))
    text-field-type))
