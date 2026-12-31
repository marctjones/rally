#lang racket/base
;; The single-line text input as a Rally element (layer 4; design §11). It is edited by line-editing.rkt
;; (on a rally-text editor state, with undo) and drawn by line-input.rkt; the element keeps the state, how far the text is scrolled, and the caret's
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
;; #:problem is for a program that knows by itself what is wrong, and when to say so: the field shows it as it shows its own, whatever is typed.
;; #:on-leave is called when the field is left, after its own check, also when nothing was typed (rally #597).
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
(require (only-in "../base/site.rkt" placed) "../base/contract.rkt" "../base/invalid.rkt" (only-in "../base/words.rkt" word) racket/math "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" (only-in "../tree/action.rkt" perform) "../tree/semantics.rkt" "../tree/signal.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" "paste.rkt" "text-drag.rkt" "../tree/drag.rkt"
         "../mechanisms/line-editing.rkt"
         (only-in "../mechanisms/text-editing.rkt" view-compose initial-text-view-state text-view-state-preedit)
         "line-input.rkt" "../drawing/text-layout.rkt"
         (only-in "../mechanisms/edit-menu.rkt" edit-entries edit-commands) (only-in "../drawing/look.rkt" box-pad-x box-top)
         "../paint-kit/base.rkt")
(provide invalid invalid? invalid-message parse-with    ; base/invalid.rkt has them
         (rename-out [make-text-field text-field]) text-field-type text-field-style-names text-field?
         (contract-out [text-field-value (-> text-field? any/c)]
                       [text-field-text (-> text-field? string?)]
                       [set-text-field-value! (-> text-field? any/c any)]
                       [text-field-enter-value! (-> text-field? any/c any)]
                       [text-field-reset! (-> text-field? any)]
                       [text-field-problem (-> text-field? (or/c #f string?))]
                       [text-field-pending? (-> text-field? signal?)]
                       [text-field-check! (-> text-field? (or/c #f string?))]
                       [text-field-select-all! (-> text-field? any)]))

(define min-box-width 120)


;; Whether typing goes to el, or will again when its menu closes: it shows its caret and its ring.
(define (active? el) (and (or (has-state? el 'focused) (has-state? el 'menu)) (element-enabled? el)))

;; What a field draws for s: a dot for each character of a password.
(define (shown-text el s) (if (property el 'obscured?) (make-string (string-length s) #\u2022) (line-break-symbols s)))

;; ---- the element ----------------------------------------------------------------------------------

;; A value's text. A #:format that raises is told to the invoker, and the text is the value as it is written.
(define (text-of el v)
  (define fmt (property el 'format))
  (cond [fmt (perform #:default (format "~a" v) #:element el #:name 'format fmt v)]
        [(string? v) v]
        [else (placed (raise-arguments-error 'text-field "a value that is not a string needs #:format" "value" v))]))
;; A text's value, or an `invalid`, which it also is where #:parse or #:validate raises.
(define (read-value el s)
  (define parse (property el 'parse)) (define validate (property el 'validate))
  (define v (if parse (perform #:default (invalid (word 'not-right)) #:element el #:name 'parse parse s) s))
  (define problem (and validate (not (invalid? v)) (perform #:default (word 'not-right) #:element el #:name 'validate validate v)))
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
(define (text-field-problem el) (or (property el 'problem) (own-problem el)))
(define (own-problem el) (state el) (hash-ref (element-data el) 'problem #f))
(define (set-problem! el message)
  (unless (equal? message (own-problem el))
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
  (when (and (hash-ref (element-data el) 'edited? #f) (begin (text-field-check! el) (not (own-problem el))) (property el 'format))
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
      [(invalid? v) (when (own-problem el) (set-problem! el (invalid-message v)))]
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
  (and s r (eq? (element-root-of s) r) (element-visible? s) s))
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
;; Whether x is on the selection as it was last drawn. A field that had not the keyboard
;; showed none, though a press has given it the keyboard by the time it asks.
(define (on-selection? el x)
  (and (hash-ref (element-data el) 'selection-drawn? #f)
       (text-input-on-selection? (state el) (shown-text el (text-field-text el)) (font el) (scroll-of el) (inner-w el) (- x box-pad-x))))
;; Its own menu: a password can be put in, but not taken out.
(define (own-menu el) (edit-entries #:commands (if (property el 'obscured?) '(paste select-all) edit-commands)))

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
;; elements/text-drag.rkt has what a field and a grid's cell editor do alike.
(define (line-of el)
  (text-line (lambda () (state el)) (lambda (x) (position-at el x)) (lambda (st) (update! el st)) (lambda () (composition el))
             (property el 'line-breaks)
             ;; what the field put off when it was left
             (lambda () (settle! el) (hash-remove! (element-data el) 'scroll) (invalidate! el '(paint)))))
(define (drags-at? el x)
  (and (element-enabled? el) (not (property el 'obscured?)) (not (composition el)) (on-selection? el x)))
;; A sideways step of the wheel, which a drag held at the field's edge takes too: a line too long for the box moves.
;; #f when it cannot.
(define (scroll-sideways! el steps)
  (define l (lay (shown-text el (text-field-text el)) (font el)))
  (define hidden (- (text-layout-width l) (inner-w el)))
  (define now (- (origin l (scroll-of el) (inner-w el))))
  (define next (max 0 (min hidden (+ now (* steps wheel-step)))))
  (and (> hidden 0) (not (= next now))
       (begin (hash-set! (element-data el) 'scroll next) (invalidate! el '(paint accessibility)) #t)))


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
     (submit! el)]
    [else (edit-by-key! el e)]))
(define (edit-by-key! el e)
  (define st (state el))
  (define-values (r side)
    (field-key st e #:affinity (affinity-of el) #:layout (lambda () (lay (shown-text el (field-text st)) (font el))) #:obscured? (property el 'obscured?)))
  (take! el r side))
;; What Return does, and the action 'submit of a field with #:on-enter. With none, a right value leaves the key to what the
;; field is in: a dialog's default button (rally #215).
(define (submit! el)
  (cond [(text-field-check! el) #t]
        [(property el 'on-enter) (run-callback! el 'on-enter (read-value el (text-field-text el))) #t]
        [else #f]))
(define (on-edit el e)
  (define-values (r side) (field-command (state el) (event-type e) #:time (event-time e) #:affinity (affinity-of el) #:obscured? (property el 'obscured?)))
  (take! el r side))
;; What came of a key or a command (line-editing.rkt): the field's new state, 'paste, #t for used, #f for not.
(define (take! el r side)
  (cond [(eq? r 'paste)
         (paste-clipboard! el (lambda (s) (update! el (field-insert (state el) s #:event 'paste
                                                                    #:line-breaks (property el 'line-breaks)) 'after)))
         #t]
        [(eq? r #t) #t]
        [r (update! el r side) #t]
        [else #f]))

;; The composition in progress, a preedit on the editing core's view, or #f.
(define (field-view el)
  (or (hash-ref (element-data el) 'view #f) initial-text-view-state))
(define (composition el)
  (define v (hash-ref (element-data el) 'view #f))
  (and v (text-view-state-preedit v)))
(define (set-composition! el text start length)
  (hash-set! (element-data el) 'view (view-compose (field-view el) text start length)))
(define (clear-composition! el)
  (hash-remove! (element-data el) 'view))

(define (on-text el e)
  (define t (text-event-text e))
  (case (text-event-type e)
    [(compose)
     (if (string=? t "") (clear-composition! el) (set-composition! el t (text-event-start e) (text-event-length e)))
     (invalidate! el '(paint))
     #t]
    [(commit)
     (clear-composition! el)
     (if (string=? t "") (invalidate! el '(paint)) (update! el (field-insert (state el) t #:time (event-time e) #:line-breaks (property el 'line-breaks))))
     #t]
    [else #f]))

(define (on-event el e)
  (case (event-type e)
    [(key-down) (and (element-enabled? el) (on-key el e))]
    [(key-sequence) (and (element-enabled? el) (edit-by-key! el e))]
    [(compose commit) (and (element-enabled? el) (on-text el e))]
    [(copy cut paste select-all undo redo) (and (element-enabled? el) (on-edit el e))]
    [(pointer-down)
     (release-selection! el)
     (hash-remove! (element-data el) 'press)
     (cond
       [(and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift)) (drags-at? el (event-x e)))
        (hold-selection! el)]
       [else
        (claim-press! el)
        ;; the other button keeps a selection it is pressed on, for the menu about it
        (unless (and (eq? (pointer-event-button e) 'right) (on-selection? el (event-x e)))
          (if (mod? e 'shift) (place-at! el (event-x e) #t) (press-at! el (event-x e) (pointer-event-clicks e))))])
     #t]
    [(pointer-move)
     (cond [(not (has-state? el 'pressed)) #f]
           [else (unless (selection-held? el) (extend-to! el (event-x e))) #t])]
    [(pointer-up)
     (when (release-selection! el) (place-at! el (event-x e) #f))
     #f]
    [(wheel) (and (not (zero? (wheel-event-dx e))) (scroll-sideways! el (wheel-event-dx e)))]
    ;; the menu about the field takes the keys for a while: the field is not left
    ;; nor is one whose text is on its way elsewhere, which the text it was dragged from has to wait for
    [(blur) (unless (or (has-state? el 'menu) (dragged-out? el)) (settle! el) (hash-remove! (element-data el) 'scroll) (run-callback! el 'on-leave))
            (clear-composition! el)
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
    (submit-action el
     'set-value (lambda (s) (insert! (field-select-all (state el)) (if (string? s) s "")))
     'replace-selection (lambda (s) (when (string? s) (insert! (state el) s)))
     'set-selection (lambda (p)
                      (when (and (pair? p) (exact-integer? (car p)) (exact-integer? (cdr p)))
                        (update! el (field-place (field-place (state el) (inside (car p))) (inside (cdr p))
                                                 #:extend? #t))))))))

;; The actions, and 'submit where Return does something: a script sets the text and then submits it (#404).
(define (submit-action el . actions)
  (define as (apply hasheq actions))
  (if (property el 'on-enter) (hash-set as 'submit (lambda (_) (submit! el))) as))

(define-element text-field
  #:style-names (#:parts (selection placeholder) #:states (invalid))
  #:keeps '(state for edited? problem scroll affinity)
  #:properties (append look-properties
                  (properties [value "" style paint accessibility] [obscured? #f paint accessibility #:contract boolean?] [line-breaks 'space paint #:contract (or/c 'space 'keep)] [placeholder "" paint accessibility #:contract string?]
                              [format #f #:contract (or/c #f (takes/c (-> any/c string?)))]
                              [parse #f #:contract (or/c #f (takes/c (-> string? (or/c any/c invalid?))))]
                              [validate #f #:contract (or/c #f (takes/c (-> any/c (or/c #f string?))))]
                              [on-change #f #:event ((lambda (el v) v) value) #:contract (or/c #f (takes/c (-> any/c any)))]
                              [on-enter #f accessibility #:event (lambda (el v) v) #:contract (or/c #f (takes/c (-> any/c any)))]
                              ;; what Up, Down and the paging keys do instead of moving the caret: a number of steps
                              [on-step #f accessibility #:contract (or/c #f (takes/c (-> exact-integer? any)))]
                              [range #f accessibility #:undescribed #:contract (or/c #f (cons/c real? real?))]
                              [on-problem #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
                              [problem #f style paint accessibility #:contract (or/c #f string?)]
                              [on-leave #f #:contract (or/c #f (takes/c (-> any)))]
                              [on-edit #f #:contract (or/c #f (takes/c (-> string? any)))]
                              [suggestions #f accessibility #:undescribed #:contract (or/c #f element?)]
                              [context-menu own-menu #:undescribed #:contract (or/c #f list? (takes/c (-> (or/c #f list? element?))) (takes/c (-> element? (or/c #f list? element?))))]))
  #:content 'value
  #:intrinsic (lambda (el) (size (+ min-box-width (* 2 box-pad-x)) (hash-ref (element-look el) 'control-height)))
  #:outline (lambda (el w h)
              (define box-height (look-ref (element-look el) 'control-height))
              (rect 0 (box-top h box-height) w box-height))
  #:overflow (lambda (el) (if (active? el) (ring-reach el) 0))
  #:paint (lambda (el g w h)
            (define st (state el))
            (define-values (from to) (field-range st))
            (define focused? (active? el))
            (define ring (ring-look el (element-look el)))
            (define c (composition el))
            (define caret-rect
              (cond
                [c ;; the composition in place of the selection, the caret at its selected part
                 (define-values (t caret marked) (field-composed st c))
                 (define shown (shown-text el t))
                 (define scroll (text-input-scroll shown (font el) (scroll-of el) caret (inner-w el) 'before))
                 (draw-text-input! g w h shown scroll caret caret caret
                                   (element-look el) (element-look el 'selection) (element-look el 'placeholder)
                                   #:focused? focused? #:affinity 'before #:marked marked #:ring ring)]
                [else
                 (draw-text-input! g w h (shown-text el (field-text st)) (scroll-of el) from to (field-caret st)
                                   (element-look el) (element-look el 'selection) (element-look el 'placeholder)
                                   #:placeholder (property el 'placeholder) #:focused? focused? #:affinity (affinity-of el) #:drop-at (drop-mark el) #:ring ring)]))
            (hash-set! (element-data el) 'selection-drawn? (and focused? (not c) (< from to)))
            (hash-set! (element-data el) 'caret-rect caret-rect))
  #:on-event on-event
  #:cursor (lambda (el x y)
             (if (or (selection-held? el) (and (not (has-state? el 'pressed)) (drags-at? el x))) 'default 'text))
  #:pans (lambda (el)
           (if (> (text-layout-width (lay (shown-text el (text-field-text el)) (font el))) (inner-w el)) '(x) '()))
  #:drag (lambda (el x y) (drag-selection el (line-of el)))
  #:drop (lambda (el) (text-line-drop el (line-of el)))
  #:states (lambda (el) (if (text-field-problem el) '(invalid) '()))
  #:active-row (lambda (el) (let ([s (open-suggestions el)]) (and s (property s 'selected) (focus-in s))))
  #:edits (lambda (el) (cond [(not (element-enabled? el)) (hasheq)]
                        [(property el 'obscured?) (hash-set* (field-edits (state el)) 'copy #f 'cut #f)]
                        [else (field-edits (state el))]))
  #:focusable? #t
  #:role 'text-input
  #:semantics field-semantics)

;; A value with no text is refused where the field is made, not when it is first drawn.
(define-constructor make-text-field text-field-type '() '()
  (element-constructor-of 'text-field
    (make-keyword-procedure
     (lambda (kws vals . content)
       (define el (keyword-apply text-field kws vals content))
       (text-of el (property el 'value))
       el))
    text-field-type))
