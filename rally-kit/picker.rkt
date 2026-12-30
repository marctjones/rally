#lang racket/base
;; A picker (#416): one of many things, found by typing: a file to open, a heading to go to, a value for a command.
;;
;;   (define asking? (signal #f))
;;   (picker (picker-step files #:title "Open a file" #:label file-name #:detail file-folder #:on-choose open-file!)
;;           #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f)))
;;
;; It takes no room where it is put, and opens near the top of the window. The focus stays in its field; the arrows move in the
;; list, Return or a click chooses, and Escape or a press elsewhere closes it.
;;
;; What it asks is a picker-step:
;;   items         a list, any items (mutable-items, arriving-items: rows show as they come), or a signal of either
;;   #:title       what it asks, said by the window and the field; #:prompt is the field's, when that is another
;;   #:key         what tells an item from the others, itself unless this says otherwise, as in an item source
;;   #:label #:icon #:detail     of an item: its text, its icon, and what stands at the end of its row
;;   #:enabled?    of an item: #t, or an off-because. One that is off is shown after the others, dimmed, with the reason at the end of its row, and
;;                 choosing it shows that and offers the step that would allow it. Left out when this is #f
;;   #:rank        (rank typed item) -> a number, higher first, or #f to leave the item out. Those that go equally well keep their order.
;;                 #f: the items are shown as they are, for a source that searches itself (#:on-type)
;;   #:on-choose   gets the item. What it gives says what comes next:
;;                   a picker-step   the next question, in the same place. Backspace in an empty field, or the button, goes back
;;                   a procedure     the picker closes, and it is called when the focus is where it was before
;;                   anything else   the picker closes
;;   #:row-actions (item -> actions), what else can be done with the row: buttons under the list, and their keys
;;
;; Instead of a step, a procedure of no arguments that makes it is called each time the picker opens.
(require racket/contract/base racket/list racket/string "../rally/main.rkt" "../rally/draw.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(define of-item/c (-> any/c any/c))
(provide picker
         (contract-out
          [picker-step (->* ((or/c items? signal?) #:title string?)
                            (#:prompt string? #:key of-item/c #:label (-> any/c string?) #:icon of-item/c #:detail (-> any/c (or/c #f string?)) #:enabled? (-> any/c (or/c boolean? off-because?))
                             #:rank (or/c #f (-> string? any/c (or/c #f real?))) #:on-choose (-> any/c any) #:row-actions (or/c #f (-> any/c (listof action?)))
                             #:on-type (or/c #f (-> string? any)) #:empty string?)
                            step?)]
          [rename step? picker-step? (-> any/c boolean?)]
          [text-rank (-> string? string? (or/c #f real?))]))

(struct step (items title prompt key label icon detail enabled? rank on-choose row-actions on-type empty))

(define (picker-step items #:title title #:prompt [prompt title] #:key [key values] #:label [label ~a*] #:icon [icon (lambda (_) #f)] #:detail [detail (lambda (_) #f)] #:enabled? [enabled? (lambda (_) #t)]
                     #:rank [rank (lambda (typed item) (text-rank typed (label item)))] #:on-choose [on-choose void]
                     #:row-actions [row-actions #f] #:on-type [on-type #f] #:empty [empty (kit-word 'nothing-found)])
  (step items title prompt key label icon detail enabled? rank on-choose row-actions on-type empty))
(define (~a* v) (if (string? v) v (format "~a" v)))

;; Each word typed is in the text. Best when the text starts with what is typed, then when each word starts one of its words.
(define (text-rank typed text)
  (define sought (string-foldcase (string-trim typed)))
  (cond
    [(string=? sought "") 2]
    [else
     (define in (string-foldcase text))
     (define words (string-split sought))
     (cond [(not (for/and ([w (in-list words)]) (string-contains? in w))) #f]
           [(string-prefix? in sought) 2]
           [(for/and ([w (in-list words)]) (starts-a-word? w in)) 1]
           [else 0])]))
(define (starts-a-word? w in)
  (define n (string-length w))
  (for/or ([at (in-range (add1 (- (string-length in) n)))])
    (and (or (zero? at) (char-whitespace? (string-ref in (sub1 at))))
         (for/and ([a (in-string w)] [b (in-string in at)]) (char=? a b)))))

;; The items that go with what is typed, the likeliest first. They follow the source, so what arrives takes its place.
(define (likeliest rank items typed)
  (define keep? (signal-map (lambda (s) (lambda (item) (rank s item))) typed #:equal? eq?))
  ;; it holds the text to be another procedure for each, by which the order is made again: the ranks are others
  (define before? (signal-map (lambda (s) (lambda (a b) (and s (> a b)))) typed #:equal? eq?))
  (items-sort before? (items-filter keep? items) #:key (lambda (item) (rank (signal-peek typed) item))))

;; ---- items that are off (rally #697) ----
(define (why-off s item) (let ([on ((step-enabled? s) item)]) (and (off-because? on) on)))
(define (detail-of s)
  (lambda (item) (let ([why (why-off s item)]) (if why (off-because-why why) ((step-detail s) item)))))
;; After all that can be chosen, among themselves as the step ranks them
(define ((rank-of s) typed item)
  (define n (and ((step-enabled? s) item) ((step-rank s) typed item)))
  (if (and n (why-off s item)) (- n 1000000) n))
;; The question that choosing one leads to: why, and the step that it offers
(define (why-step why perform!)
  (define offer (let ([a (off-because-offer why)]) (and a (action-enabled-now? a) a)))
  (picker-step (if offer (list offer) '()) #:title (off-because-why why) #:prompt (kit-word 'instead) #:empty (kit-word 'nothing-instead)
               #:label (lambda (a) (menu-label-text (action-title a))) #:icon action-icon
               #:on-choose (lambda (a) (lambda () (perform! a)))))

(define widest 560) (define highest 320)
(define from-top 48)   ; how far below the window's top it opens

(define nothing (picker-step '() #:title ""))

(define-control picker popup-type #:without '(anchor placement kind match-width?)
  (properties [open? #f #:contract boolean?] [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))])
  (lambda (opts pass first-step)
    (define given (hash-ref opts '#:open?))
    (define open? (->signal given))
    (define on-dismiss (hash-ref opts '#:on-dismiss))
    (define now (signal nothing #:equal? eq?))        ; the step that is asked
    (define earlier (signal '() #:equal? eq?))        ; those before it, the last first: (list step typed chosen)
    (define typed (signal ""))
    (define chosen (signal #f #:equal? eq?))          ; the item the person moved to; #f: the first there is
    ;; what the step shows, as items; made again for another step, and for another value of a signal
    (define shown
      (computed (lambda ()
                  (define s (signal-ref now))
                  (define given (step-items s))
                  (define items (if (signal? given) (signal-ref given) given))
                  (if (step-rank s) (likeliest (rank-of s) items typed) items))
                #:equal? eq?))
    (define current
      (computed (lambda ()
                  (define items (signal-ref shown))
                  (define revision (items-revision items))
                  (when revision (signal-ref revision))
                  (or (signal-ref chosen) (and (positive? (items-count items)) (items-ref items 0))))
                #:equal? eq?))
    (define anchor (signal #f))
    (define width (signal widest))
    (define height (signal highest))

    (define (close!)
      (unless (signal? given) (signal-set! open? #f))
      (when on-dismiss (on-dismiss)))
    ;; Closes, and calls after when the frame that closes it is laid out: the focus is where it was then.
    (define (close-then! after)
      (close!)
      (element-after-layout! el after))
    (define (ask! s before typed-then chosen-then)
      (with-transaction
        (signal-set! now s) (signal-set! earlier before) (signal-set! typed typed-then) (signal-set! chosen chosen-then)))
    (define (choose! item)
      (define s (signal-peek now))
      (define why (why-off s item))
      (define next (if why (why-step why perform!) ((step-on-choose s) item)))
      (cond [(step? next) (ask! next (cons (list (signal-peek now) (signal-peek typed) item) (signal-peek earlier)) "" #f)]
            [(and (procedure? next) (procedure-arity-includes? next 0)) (close-then! next)]
            [else (close!)]))
    (define (back!)
      (define before (signal-peek earlier))
      (when (pair? before) (ask! (first (first before)) (rest before) (second (first before)) (third (first before)))))
    (define (type! s)
      (with-transaction (signal-set! typed s) (signal-set! chosen #f))
      (define on-type (step-on-type (signal-peek now)))
      (when on-type (on-type s)))

    ;; ---- what can be done with the row ----
    (define actions
      (computed (lambda ()
                  (define of (step-row-actions (signal-ref now)))
                  (define item (signal-ref current))
                  (if (and of item) (of item) '()))
                #:equal? eq?))
    (define (perform! act) (root-perform! (element-root-of el) act))
    (define (run! act) (close-then! (lambda () (perform! act))))
    ;; an element's keys come before what it does with them itself
    (define keys
      (computed (lambda ()
                  (define of-row
                    (for*/hash ([act (in-list (signal-ref actions))] #:when (action-offered? act) [k (in-list (action-keys-now act))])
                      (values k (lambda () (run! act)))))
                  (if (and (pair? (signal-ref earlier)) (string=? (signal-ref typed) "")) (hash-set of-row 'backspace back!) of-row))
                #:equal? eq?))

    (define rows
      (list-view #:source (signal-map (lambda (s items) (list-source items #:key (step-key s) #:label (step-label s) #:icon (step-icon s) #:detail (detail-of s) #:dimmed? (lambda (item) (why-off s item))))
                                      now shown #:equal? eq?)
                 #:activate-on 'click #:copy #f #:style 'popup-list #:name (signal-map step-title now) #:height height
                 #:empty (signal-map step-empty now) #:empty-while-arriving (kit-word 'looking)
                 #:selected (signal-map (lambda (s item) (and item ((step-key s) item))) now current)
                 #:on-select (lambda (item) (signal-set! chosen item)) #:on-activate choose!))
    (define later? (signal-map pair? earlier))
    (define el
      (pass popup #:open? open? #:on-dismiss close! #:anchor anchor
            (column #:role 'dialog #:name (signal-map step-title now) #:width width #:padding 8 #:gap 6
                    #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 'radius-lg)
                    #:shadow (shadow #:y 8 #:blur 16) #:shadow-radius 'radius-lg
                    (row #:gap 4 #:align 'center #:visible? later?
                         (icon-button 'arrow-left #:name (kit-word 'step-back) #:action back!)
                         (text (signal-map step-title now) #:style-class 'subtitle #:live 'polite #:wrap? #t #:grow 1))
                    (text-field typed #:name (signal-map step-prompt now) #:placeholder (signal-map step-prompt now) #:keys keys
                                #:suggestions rows #:on-edit type!)
                    rows
                    (signal-view actions
                                 (lambda (acts)
                                   (if (null? acts)
                                       (row #:visible? #f)
                                       (apply wrap-row #:gap 4 #:line-gap 4 (map (lambda (act) (action-button act run!)) acts))))))))
    ;; each time it opens: the first step, nothing typed, and in the middle of the window as wide as that is now
    (define (begin! now?)
      (define r (element-root-of el))
      ;; the way back goes as it closes: what is in a closed popup hears of no change, and the focus would go to that button first
      (unless now? (signal-set! earlier '()))
      (when (and now? r)
        (define at (let ([p (element-parent el)]) (if p (element-absolute-bounds p) (rect 0 0 0 0))))
        (define w (min widest (max 0 (- (root-width r) 24))))
        (define s (if (procedure? first-step) (first-step) first-step))
        (with-transaction
          (ask! s '() "" #f) (signal-set! width w)
          (signal-set! height (max 60 (min highest (- (root-height r) from-top 64))))
          (signal-set! anchor (rect (- (/ (- (root-width r) w) 2) (rect-x at)) (- from-top (rect-y at)) w 0)))))
    (while-attached! el (lambda () (begin! (signal-peek open?)) (signal-observe! open? begin!)))
    el))

;; What can be done with the row, with its key: "Copy path  Ctrl+Shift+C".
(define (action-button act run!)
  (define title (menu-label-text (action-title act)))
  (define shortcuts (action-keys-now act))
  (button #:style-class 'subtle #:enabled? (or (action-offered? act) (action-off-because act) #f) #:action (lambda () (run! act)) #:name title
          (text title)
          (text (if (pair? shortcuts) (shortcut->string (first shortcuts)) "") #:style-class 'secondary)))
