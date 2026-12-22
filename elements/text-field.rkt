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
;; #:obscured? #t is for a password: a dot is drawn for each character, Copy and Cut do nothing, the keys that go by word
;; do not stop at its words, and assistive technology is given the dots.
;;
;; Keys: typing, Backspace and Delete (with Alt, by word), Left and Right (as drawn or in reading order,
;; text-layout.rkt's current-caret-order; with Alt, by word; with Shift, extending), Home and End, the shortcut modifier (Command on macOS, Control elsewhere) with
;; A, C, X, V, Z and Shift-Z. Enter calls on-enter. The pointer places the caret; a drag selects.
;; A right press, on the selection or off it, opens a menu of the editing commands (edit-menu.rkt); #:context-menu gives
;; another, and #f none.
;; Labels are separate elements beside it (a grid row), so this has no label of its own.
;; Input methods (input.rkt's text-event): a composition is drawn inline at the caret, in place of
;; the selection and underlined, with the caret at its selected part, until it is committed (inserted
;; as one edit) or emptied. The painter keeps the caret's rectangle under 'caret-rect in the
;; element's data, where the host finds it for the candidate window (root.rkt's root-caret-rect).
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" "../root.rkt" "../input.rkt" "../private/paste.rkt"
         (only-in "../keys.rkt" default-text-keymap keymap-lookup)
         "../field-model.rkt" "../text-layout.rkt" "../pango-text.rkt"
         (only-in "../text-lib.rkt" grapheme-next grapheme-previous)
         (only-in "../action.rkt" edit/c) (only-in "../edit-menu.rkt" edit-menu edit-commands) (only-in "../look.rkt" focus-margin box-pad-x text-pad-y)
         "../controls/base.rkt")
(provide text-field text-field-type text-field?
         (contract-out [text-field-value (-> text-field? string?)]
                       [set-text-field-value! (-> text-field? string? any)]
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

;; look: the box and its text; sel-look: the 'selection part; ph-look: the 'placeholder part.
;; scroll: text-input-scroll's. affinity: the caret's side (text-layout.rkt).
;; marked: (cons a b), the characters of s that are an input method's composition, underlined.
;; -> the caret's rectangle, in the element's coordinates.
(define (draw-text-input* g w h s scroll from to caret look sel-look ph-look
                          #:placeholder [placeholder ""] #:focused? [focused? #f] #:marked [marked #f] #:affinity [affinity 'after])
  (define box-height (look-ref look 'control-height 22))
  (define font (look-ref look 'font)) (define ink (look-ref look 'foreground))
  (define bx focus-margin) (define bw (max 0 (- w (* 2 focus-margin))))
  (define by (floor (/ (- h box-height) 2)))
  (define r (look-ref look 'radius 0))
  (fill-rounded-rect! g (look-ref look 'background) bx by bw box-height r)
  (stroke-rounded-rect! g (look-ref look 'border) 1 (+ bx 0.5) (+ by 0.5) (- bw 1) (- box-height 1) r)
  (define inner-x (+ bx box-pad-x)) (define inner-w (max 0 (- bw (* 2 box-pad-x))))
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
        (each-span from to (lambda (x sw) (fill-rect! g (look-ref sel-look 'background) x (+ by text-pad-y) sw (- box-height (* 2 text-pad-y))))))
      (cond
        [(and (string=? s "") (not (string=? placeholder "")))
         (define p (lay (line-break-symbols placeholder) font (look-ref ph-look 'foreground)))
         (draw-line! p (+ inner-x (origin p #f inner-w)))]
        [else (draw-line! l tx)])
      (when marked
        (each-span (car marked) (cdr marked) (lambda (x mw) (fill-rect! g ink x (+ ty th) mw 1))))))
  (define caret-x (floor (+ tx (rect-x (text-layout-caret l caret affinity)))))
  (when (and focused? (= from to))
    (fill-rect! g ink caret-x (+ by 4) 1 (- box-height 8)))
  (when focused? (draw-focus-ring* g bx by bw box-height look))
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

;; The editing state, kept with the element. A 'value set from outside (one the state does not
;; already hold) starts a new state; typing keeps 'value in step, so its own changes never do.
(define (state el)
  (define v (property el 'value))
  (define st (hash-ref (element-data el) 'state #f))
  (cond [(and st (equal? v (field-text st))) st]
        [else (define new (make-field-state v #:line-breaks (property el 'line-breaks)))
              (hash-set! (element-data el) 'state new)
              (hash-remove! (element-data el) 'scroll)
              new]))
(define (scroll-of el) (hash-ref (element-data el) 'scroll #f))
(define (affinity-of el) (hash-ref (element-data el) 'affinity 'after))
(define (text-field-value el) (field-text (state el)))
(define (set-text-field-value! el s) (set-property! el 'value s))
;; Selects the whole text, as Tab into a field does on macOS: a program that hands the field the
;; keyboard (a find bar opening over a query) selects what is there so typing replaces it.
(define (text-field-select-all! el) (update! el (field-select-all (state el))))

(define (inner-w el) (max 0 (- (rect-w (element-bounds el)) (* 2 focus-margin) (* 2 box-pad-x))))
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
    (set-uncontrolled! el 'value (field-text new))
    (run-callback! el 'on-change (field-text new))))

;; The place in the text nearest x, and which side of it.
(define (position-at el x)
  (define l (lay (shown-text el (field-text (state el))) (font el)))
  (text-layout-hit l (- x focus-margin box-pad-x (origin l (scroll-of el) (inner-w el))) 0))
;; Whether x is on the selection as it is drawn, which may be in two pieces.
(define (on-selection? el x)
  (define-values (from to) (field-range (state el)))
  (define l (lay (shown-text el (field-text (state el))) (font el)))
  (define tx (- x focus-margin box-pad-x (origin l (scroll-of el) (inner-w el))))
  (and (< from to) (for/or ([s (in-list (text-layout-selection l from to))]) (<= (rect-x s) tx (rect-right s)))))
;; Its own menu: a password can be put in, but not taken out.
(define (own-menu el) (edit-menu #:commands (if (property el 'obscured?) '(paste select-all) edit-commands)))

;; Puts the caret, or with extend? the selection's end, at the character nearest x.
(define (place-at! el x extend?)
  (define-values (pos side) (position-at el x))
  (update! el (field-place (state el) pos #:extend? extend?) side))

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
                [(eq? k 'space) (insert " ")]
                [(and (char? k) (not (char-iso-control? k))) (insert (string k))]
                [else #f])]
    [else #f]))

(define (on-key el e)
  (cond
    [(and (eq? (key-event-key e) 'enter) (not (shortcut? e)) (not (mod? e 'control)) (not (mod? e 'meta)))
     (run-callback! el 'on-enter (field-text (state el))) #t]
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
    [(copy cut paste select-all undo redo) (and (element-enabled? el) (on-edit el e))]
    [(pointer-down)
     ;; the other button keeps a selection it is pressed on, for the menu about it
     (unless (and (eq? (pointer-event-button e) 'right) (on-selection? el (event-x e)))
       (place-at! el (event-x e) (mod? e 'shift)))
     #t]
    [(pointer-move)
     (cond [(has-state? el 'pressed) (place-at! el (event-x e) #t) #t]
           [else #f])]
    [(blur) (unless (has-state? el 'menu) (hash-remove! (element-data el) 'scroll)) (hash-remove! (element-data el) 'composition)
            (invalidate! el '(paint)) #f]
    [else #f]))

;; The field's text is one run, its selection the caret and the other end. set-value replaces the text
;; and replace-selection the selection, each as one edit, so it can be undone.
(define (field-semantics el)
  (define st (state el))
  (define shown (shown-text el (field-text st)))
  (define text (if (property el 'obscured?) shown (field-text st)))
  (define (insert! st s) (update! el (field-insert st s #:line-breaks (property el 'line-breaks))))
  (define (inside p) (max 0 (min p (string-length (field-text (state el))))))
  (semantics
   #:role 'text-input #:value text #:text text #:states (if (property el 'obscured?) '(protected) '())
   #:text-runs (lambda ()
                 (define b (element-bounds el))
                 (text-content (list (text-run 0 text (rect 0 0 (rect-w b) (rect-h b)))) (field-anchor st) (field-caret st) (string-length text)))
   #:text-bounds (lambda (from to)
                   (define l (lay shown (font el)))
                   (define n (string-length text))
                   (define x (+ focus-margin box-pad-x (origin l (scroll-of el) (inner-w el))))
                   (define h (rect-h (element-bounds el)))
                   (define-values (a b) (values (min from n) (min to n)))
                   (define spans (if (< a b) (text-layout-selection l a b) (list (text-layout-caret l a 'after))))
                   (for/list ([s (in-list spans)]) (rect (+ x (rect-x s)) 0 (if (< a b) (rect-w s) 0) h)))
   #:actions
   (hasheq 'set-value (lambda (s) (insert! (field-select-all (state el)) (if (string? s) s "")))
           'replace-selection (lambda (s) (when (string? s) (insert! (state el) s)))
           'set-selection (lambda (p)
                            (when (and (pair? p) (exact-integer? (car p)) (exact-integer? (cdr p)))
                              (update! el (field-place (field-place (state el) (inside (car p))) (inside (cdr p))
                                                       #:extend? #t)))))))

(define-element text-field
  #:properties (append look-properties
                  (properties [value "" paint accessibility #:contract string?] [obscured? #f paint accessibility #:contract boolean?]
                              [line-breaks 'space paint #:contract (or/c 'space 'keep)] [placeholder "" paint accessibility #:contract string?] 
                              [on-change #f #:contract (or/c #f (takes/c (-> string? any)))] 
                              [on-enter #f #:contract (or/c #f (takes/c (-> string? any)))]
                              [context-menu own-menu #:contract (or/c #f list? (takes/c (-> (or/c #f list? element?))) (takes/c (-> element? (or/c #f list? element?))))]))
  #:content 'value
  #:intrinsic (lambda (el) (size (+ min-box-width (* 2 box-pad-x) (* 2 focus-margin)) (+ (hash-ref (element-look el) 'control-height) (* 2 focus-margin))))
  #:paint (lambda (el g w h)
            (define st (state el))
            (define-values (from to) (field-range st))
            (define focused? (and (or (has-state? el 'focused) (has-state? el 'menu)) (element-enabled? el)))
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
            (hash-set! (element-data el) 'caret-rect caret-rect))
  #:on-event on-event
  #:cursor (lambda (el x y) 'text)
  #:edits (lambda (el) (cond [(not (element-enabled? el)) (hasheq)]
                        [(property el 'obscured?) (hash-set* (field-edits (state el)) 'copy #f 'cut #f)]
                        [else (field-edits (state el))]))
  #:focusable? #t
  #:role 'text-input
  #:semantics field-semantics)
