#lang racket/base
;; description-view (layer 4; docs/DESIGN.md §11, C3; rally #127, #128): draws a view described as data
;; (describe.rkt) and reports what happens in it as data.
;;
;;   (define described (signal (column/data (button/data "Save" #:action 'save))))
;;   (description-view described #:on-event (lambda (e) (match e [(view-event 'save _ _) (save!)])))
;;
;; Setting the signal to another description changes the elements made for the last one, matched by
;; key, or by order for those without, so focus, a caret and a scroll position stay. A description, or a part of
;; one, that is equal? to the last costs a comparison and touches nothing (rally #146).
;;
;; A description is checked whole before any of it is drawn. One that is malformed is reported to the
;; invoker and the last good view stays: its author may be an extension that is trusted with nothing.
;;
;; What a person changes in a described field, list or toggle shows at once and is reported. It stays
;; until the description asks for something else: a value that is neither what it gave last nor one
;; that was reported and is only now coming back. So the answer to one keystroke, arriving after the
;; next (from another place), does not undo the next. While such an answer is awaited every description is taken as it
;; comes, not only the last before a frame: one that was passed over may have been the answer.
;;
;; An editor and a grid (rally #407) hold more than a description says: the edits an author has not answered, and the cells sent
;; before. description/view-editor.rkt and description/view-grid.rkt keep those. So a description with one of them is taken as it comes
;; too, and not only the last before a frame. That is bounded, since an author may never pause: between two frames `most`
;; are taken, or most-weight of what is in them; the rest are joined into one (description/view-queue.rkt), which the next frame takes.
;;
;; #:kept-keys are the keys the program keeps for itself (rally #407): nothing in the view gets one, whatever the description
;; says, and its author is not told which they are. Such a key is as if the view had the focus itself: its own
;; #:keys come first, then what it is in, the window's shortcuts and Tab.
;;
;; Each element is made from inputs (tree/element.rkt) of the type description/view-kinds.rkt names, so it is the
;; element the constructor would make. Two kinds of field, 'check and 'choice, are controls made of
;; several elements (checkbox, choice); their constructors make those.
(require racket/contract/base racket/list "../tree/action.rkt" "../mechanisms/layout.rkt" "../tree/signal.rkt"
         (only-in "../tree/keys.rkt" key-spec/c) (only-in "../runtime/element-services.rkt" element-keep-keys! element-after-layout!)
         "../tree/element.rkt" "../tree/view-values.rkt" "view-kinds.rkt" "view-queue.rkt" "view-editor.rkt" "view-grid.rkt"
         "../elements/button.rkt" "../elements/image.rkt" "../elements/signal-view.rkt" "../paint-kit/base.rkt" "../controls/choice.rkt"
         "../controls/simple.rkt" "view-node.rkt" "view-arguments.rkt"
         "../controls/menu.rkt")   ; how a list of actions becomes a context menu
(provide description-view
         (contract-out [render-view (->* (any/c) (#:on-event (-> view-event? any)) element?)]))

(define-control description-view signal-view-type
  (properties [on-event void #:contract (takes/c (-> view-event? any))]
              [kept-keys '() #:contract (listof key-spec/c)])
  (lambda (opts pass description)
    (define on-event (hash-ref opts '#:on-event))
    (define shown #f)                              ; the last good view's node
    (define tried #f)                              ; the last one handed over, good or bad: it is reported once
    (define taken 0) (define taken-weight 0)       ; since the last frame
    (define waiting #f)                            ; a checked description: those over what may be taken, as one
    ;; v: a description to check, or one place-view has checked
    (define (show! v)
      (unless (or (eq? v tried) (and shown (equal? (view-of v) (node-description shown))))
        (set! tried v)
        (show-checked! (if (checked? v) v (weigh-view v)))))
    (define (show-checked! c)
      (set! taken-weight (+ taken-weight (checked-weight c)))
      (set! shown (render shown (checked-view c) nowhere on-event)))
    (define described (if (signal? description) description (signal description)))
    (define early? #f)                             ; whether one was taken since the last frame: then the next ones are too
    ;; for the frame: then one is new also when it says what the last frame showed
    (define to-show (signal-map values described #:equal? (lambda (a b) (and (not early?) (equal? (view-of a) (view-of b))))))
    (define this #f)                               ; el, once there is one
    (define el
      (pass signal-view (signal-map arrival to-show)
            (lambda (a)
              (set! early? #f) (set! taken 0) (set! taken-weight 0)
              (define late waiting)                ; the last one is in it
              (set! waiting #f)
              (if late (perform #:element this #:name 'description show-checked! late) (perform #:element this #:name 'description show! (arrival-description a)))
              (if shown (node-element shown) (column)))))
    (define (take! v)
      (when (and shown (or early? (awaits-answer? shown) (adds-up? (view-of v))))
        (perform #:element el #:name 'description take-early! v)))
    (define (take-early! v)
      (cond
        [(and (< taken most) (< taken-weight most-weight))
         (define before shown)
         (show! v)
         (unless (eq? shown before)
           (set! taken (add1 taken))
           (set! early? #t))]
        [else
         (set! tried v)
         (define c (if (checked? v) v (weigh-view v)))
         (set! waiting (if waiting (joined waiting c) c))
         (set! early? #t)]))
    (set! this el)
    (element-keep-keys! el (hash-ref opts '#:kept-keys))
    (while-attached! el (lambda () (signal-observe! described take!)))))
(define (view-of v) (if (checked? v) (checked-view v) v))
(struct arrival (description))                     ; equal to no other, so that signal-view asks for each

(define (render-view v #:on-event [on-event void])
  (node-element (render #f (check-view v) nowhere on-event)))

;; The node for v, given the one now in its place, or #f.
(define (render old v placed on-event)
  (define was (and old (continues? (node-description old) v) old))
  (cond
    [(and was (equal? v (node-description was)) (equal? placed (node-placed was))) was]
    [(and was (older? (node-description was) v)) (render old (node-description was) placed on-event)]    ; it came late
    [else
     (define self (if was (node-live was) (live #f (make-hasheq) (case (description-kind v) [(editor) (make-editing)] [(grid) (make-table)] [else #f]))))
     (define arguments (join (arguments-of was v self on-event) placed))
     (if (and (eq? (description-kind v) 'field) (memq (given v 'kind 'text) '(check choice)))
         (render-control was v placed arguments self on-event)
         (render-element was v placed arguments self on-event))]))

(define (render-element was v placed arguments0 self on-event)
  (define k (description-kind v))
  (define nodes
    (render-children (if was (node-children was) '()) (description-children v)
                     (if (eq? k 'form) (lambda (i) (hasheq 'grid-row i 'grid-column 1)) (lambda (i) nowhere))
                     on-event))
  (define arguments
    (case k
      [(row) (hash-set arguments0 'orientation 'horizontal)]
      [(column) (hash-set arguments0 'orientation 'vertical)]
      [(table) (hash-set arguments0 'role (hash-ref arguments0 'role 'table))]
      [(form) (join form-gaps arguments0 (hasheq 'columns form-columns 'rows (map (lambda (_) auto) nodes)))]
      [else arguments0]))
  (define children
    (case k
      [(form) (append* (for/list ([n (in-list nodes)] [i (in-naturals)]) (form-row (node-description n) i (node-element n))))]
      [(button) (button-content v)]
      [else (map node-element nodes)]))
  (define i (checked-inputs (kind-type k) (description-key v) arguments children))
  (set-live-element! self (if was (update-element! (live-element self) i) (inputs->element i)))
  (case k [(editor grid) (settle-part! k (live-part self) (live-element self) (not was))])
  (node v placed arguments nodes self #f))

;; What an editor or a grid has to tell its author once a description is taken: not while the view is laid out, which may be now.
(define (settle-part! k part el new?)
  (define settle! (if (eq? k 'editor) editing-settle! table-settle!))
  (define leave! (if (eq? k 'editor) editing-leave! table-leave!))
  (when new?
    (when (eq? k 'grid) (table-attach! part el))
    (while-attached! el (lambda () (settle! part) (lambda () (leave! part)))))
  (element-after-layout! el (lambda () (settle! part)))
  (invalidate! el '(arrange)))

;; The children's nodes: a child with a key continues the old one with that key, and one without the
;; next old one without. (place i) is what the parent adds to child i.
(define (render-children old vs place on-event)
  (define (key-of n) (description-key (node-description n)))
  (define by-key (for/hash ([n (in-list old)] #:when (key-of n)) (values (key-of n) n)))
  (for/fold ([acc '()] [unkeyed (filter (lambda (n) (not (key-of n))) old)] #:result (reverse acc))
            ([v (in-list vs)] [i (in-naturals)])
    (define key (description-key v))
    (define was (if key (hash-ref by-key key #f) (and (pair? unkeyed) (car unkeyed))))
    (values (cons (render was v (place i) on-event) acc)
            (if (or key (null? unkeyed)) unkeyed (cdr unkeyed)))))

;; ---- the kinds that are not their element as it stands -------------------------------------------------

;; What (button (image icon #:look-from 'parent) label) holds.
(define (button-content v)
  (define icon (given v 'icon)) (define label (given v 'label))
  (append (if icon (list (inputs image-type icon #:size #f #:look-from 'parent)) '())
          (if label (list (inputs text-type label #:look-from 'parent)) '())))

;; A form is a grid: the labels in a column as wide as the widest, the fields in the rest. A check
;; field carries its own label.
(define form-columns (list auto (fr 1)))
(define form-gaps (hasheq 'column-gap 8 'row-gap 6))
(define (form-row v i field)
  (define label (given v 'label))
  (if (and label (not (eq? (given v 'kind) 'check)))
      (list (inputs text-type label #:grid-row i #:grid-column 0 #:visible? (given v 'visible? #t)) field)
      (list field)))

;; A 'check or 'choice field: made by its control's constructor, then changed argument by argument.
;; What the constructor builds in (the label, the choices) makes a new one.
(define (render-control was v placed arguments0 self on-event)
  (define choice? (eq? (given v 'kind) 'choice))
  (define arguments                                  ; those its button has
    (for/hasheq ([(name x) (in-hash arguments0)]
                 #:when (type-property button-type name)
                 #:unless (and choice? (memq name '(value on-change))))
      (values name x)))
  (define old (and was (node-description was)))
  (define keep?
    (and was
         (for/and ([n (in-hash-keys (node-arguments was))]) (hash-has-key? arguments n))
         (for/and ([n (in-list (if choice? '(choices on-change) '(label)))]) (equal? (given old n) (given v n)))))
  (define choices (given v 'choices '()))
  (define chosen (given v 'value))
  (define selection (cond [keep? (node-selection was)] [choice? (signal chosen)] [else #f]))
  (cond
    [keep?
     (update-arguments! (live-element self) (node-arguments was) arguments)
     (when (and choice? (eq? (asks was v self 'value) 'set)) (signal-set! selection chosen))]
    [else
     (define report (hash-ref arguments0 'on-change #f))
     (define el
       (if choice?
           (construct choice (description-key v) (map car choices)
                      (hash-set* arguments 'selected selection
                                 'label (lambda (c) (cdr (assoc c choices)))
                                 'on-change (lambda (c)
                                              (signal-set! selection c)
                                              (when report (report c)))))
           (construct checkbox (description-key v) (given v 'label "") arguments)))
     (when choice? (own-signal! el 'selected selection))
     (set-live-element! self el)])
  (node v placed arguments '() self selection))

(define (construct make key content arguments)
  (define pairs (sort (for/list ([(n x) (in-hash (hash-set arguments 'key key))]) (cons (string->keyword (symbol->string n)) x))
                      keyword<? #:key car))
  (keyword-apply make (map car pairs) (map cdr pairs) (list content)))
