#lang racket/base
;; What the keys do, the editing commands of a menu, and typed text.
(require "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "../../mechanisms/grid-source.rkt" "../../mechanisms/line-editing.rkt" (only-in "../../base/text-lib.rkt" editor-state?)
         (only-in "../../mechanisms/text-editing.rkt" view-compose initial-text-view-state) (only-in "../line-input.rkt" lay) "state.rkt" "table.rkt" "styled.rkt" "geometry.rkt"
         "scroll.rkt" "selection.rkt" "editing.rkt" "editor.rkt" "copy.rkt" "headings.rkt")
(provide on-edit-key on-edit-command on-grid-key on-text)

(define (plain-char? e k)
  (and (char? k) (not (char-iso-control? k))
       (not (mod? e 'control)) (not (mod? e 'meta))))

(define (on-edit-key el e)
  ;; a later key of a sequence is no Escape, Return or Tab: only the editor's own keymap knows it
  (define k (and (eq? (event-type e) 'key-down) (key-event-key e)))
  (define shift? (mod? e 'shift))
  (cond
    [(eq? k 'escape) (grid-view-cancel-edit! el) #t]
    [(and (eq? k 'enter) (shortcut? e)) (grid-view-commit! el #:all? #t) #t]
    [(and (eq? k 'enter) (mod? e 'alt))
     (update-draft! el (field-insert (draft-field (edit el)) "\n" #:line-breaks 'keep #:time (event-time e))) #t]
    [(eq? k 'enter) (when (grid-view-commit! el) (move! el (if shift? -1 1) 0)) #t]
    [(eq? k 'tab) (when (grid-view-commit! el) (move! el 0 (if shift? -1 1))) #t]
    [else
     (define st (draft-field (edit el)))
     (define-values (r side)
       (field-key st e #:words (property el 'words) #:affinity (grid-state-affinity (state el)) #:layout (lambda () (lay (display-text (field-text st)) (editor-font el)))))
     (cond [(eq? r 'paste) (paste-draft! el) #t]
           [(eq? r #t) #t]
           [r (update-draft! el r side) #t]
           ;; a shortcut the editor does not use: commit, then let the application have it
           [else (when (or (not k) (shortcut? e) (mod? e 'control) (mod? e 'meta)) (grid-view-commit! el)) #f])]))

;; An editing command from a menu: all of it for the cell being edited; else Copy and Select All, and the rest is the
;; application's, whose data it is.
(define (on-edit-command el e)
  (define edit* (event-type e))
  (cond
    [(grid-view-editing? el)
     (define-values (r side) (field-command (draft-field (edit el)) edit* #:words (property el 'words) #:time (event-time e) #:affinity (grid-state-affinity (state el))))
     (cond [(eq? r 'paste) (paste-draft! el)]
           [(editor-state? r) (update-draft! el r side)])
     #t]
    [(eq? edit* 'copy) (copy! el)]
    [(eq? edit* 'select-all) (and (current el) (select-all! el))]
    [else #f]))

(define (on-grid-key el e)
  (define k (key-event-key e))
  (define shift? (mod? e 'shift)) (define cmd? (shortcut? e))
  (define s (current el))
  (define (go! dr dc) (move! el dr dc #:extend? shift? #:edge? cmd?) #t)
  (cond
    [(not s) #f]
    [(heading-on el) (or (heading-key! el k (key-event-mods e)) (on-grid-key el e))]
    [(and (eq? k 'up) (not shift?) (not cmd?) (not (mod? e 'alt)) (zero? (grid-selection-row s)) (to-heading! el (grid-selection-column s))) #t]
    [(and (mod? e 'alt) (memq k '(up down left right))) #f]     ; the application's: a list opened in a cell (#502)
    [(and cmd? (eqv? k #\a)) (select-all! el)]
    [(and cmd? (not shift?) (eqv? k #\c) (copy! el)) #t]
    [(eq? k 'up) (go! -1 0)]
    [(eq? k 'down) (go! 1 0)]
    [(eq? k 'left) (go! 0 -1)]
    [(eq? k 'right) (go! 0 1)]
    [(eq? k 'home)
     (if cmd? (go-to! el 0 0 #:extend? shift?) (go-to! el (grid-selection-end-row s) 0 #:extend? shift?)) #t]
    [(eq? k 'end)
     (if cmd?
         (go-to! el (last-row el) (sub1 (ncols el)) #:extend? shift?)
         (go-to! el (grid-selection-end-row s) (sub1 (ncols el)) #:extend? shift?))
     #t]
    [(eq? k 'page-down)
     (define n (grid-view-visible-rows el))
     (scroll-rows! el n)
     (move! el n 0 #:extend? shift?) #t]
    [(eq? k 'page-up)
     (define n (let-values ([(i _shift) (place el)]) (page-rows el i -1)))
     (scroll-rows! el (- n))
     (move! el (- n) 0 #:extend? shift?) #t]
    [(eq? k 'tab) (move! el 0 (if shift? -1 1)) #t]
    [(and (eq? k 'enter) (not cmd?) (not (mod? e 'control)) (not (mod? e 'meta))) (grid-view-begin-edit! el) #t]
    [(and (memq k '(delete backspace)) (not cmd?))
     (define f (property el 'on-clear))
     (when (and f (property el 'on-edit) (element-enabled? el) (not (new-row? el (grid-selection-row s)))) (perform #:element el f (selected-range el s)))
     (and f #t)]
    [(plain-char? e k)
     (and (grid-view-begin-edit! el (string k)) #t)]
    [else #f]))

;; Input methods: a composition starts an edit (replacing the cell's text, as typing does) and is
;; drawn in the editor; a commit is typed text.
(define (on-text el e)
  (define t (text-event-text e))
  (case (text-event-type e)
    [(compose)
     (cond
       [(string=? t "") (set-grid-state-view! (state el) #f) (invalidate! el '(paint)) #t]
       [(or (grid-view-editing? el) (grid-view-begin-edit! el ""))
        (set-grid-state-view! (state el) (view-compose (or (grid-state-view (state el)) initial-text-view-state)
                                                      t (text-event-start e) (text-event-length e)))
        (invalidate! el '(paint)) #t]
       [else #f])]
    [(commit)
     (set-grid-state-view! (state el) #f)
     (cond
       [(string=? t "") (invalidate! el '(paint)) #t]
       [(grid-view-editing? el)
        (update-draft! el (field-insert (draft-field (edit el)) t #:line-breaks 'keep #:time (event-time e))) #t]
       [else (and (grid-view-begin-edit! el t) #t)])]
    [else #f]))
