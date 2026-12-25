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
(require racket/contract/base racket/list racket/set (only-in racket/string string-join)
         "../tree/action.rkt" "../tree/clipboard.rkt" "../tree/drag.rkt" "../mechanisms/input.rkt" "../mechanisms/item-source.rkt" "../mechanisms/layout.rkt" "../tree/property.rkt" "../tree/signal.rkt"
         (only-in "../tree/keys.rkt" key-spec/c) (only-in "../runtime/element-services.rkt" element-keep-keys! element-after-layout!) "../mechanisms/grid-source.rkt"
         "../tree/element.rkt" "../tree/view-values.rkt" "view-kinds.rkt" "view-queue.rkt" "view-editor.rkt" "view-grid.rkt"
         "../elements/button.rkt" "../elements/image.rkt" (only-in "../elements/grid-view.rkt" grid-drop) (only-in "../elements/list-view.rkt" row-drop) "../elements/signal-view.rkt"
         "../elements/text.rkt" "../paint-kit/base.rkt" "../controls/choice.rkt" "../controls/simple.rkt"
         "../controls/menu.rkt")   ; how a list of actions becomes a context menu
(provide description-view
         (contract-out [render-view (->* (any/c) (#:on-event (-> view-event? any)) element?)]))

;; An element on show: the description it was made from; the arguments its parent added (its place in a
;; form); the arguments the description's properties became; the children's nodes; what lives as
;; long as the element; and the signal of a 'choice's selection.
(struct node (description placed arguments children live selection))
;; The element, which its callbacks reach through this, and per property the values reported that no
;; description has given back yet, oldest first.
;; part: what an editor (view-editor.rkt) or a grid (view-grid.rkt) keeps, else #f.
(struct live ([element #:mutable] reported part))
(define (node-element n) (live-element (node-live n)))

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

;; ---- reconciling ------------------------------------------------------------------------------------

(define nowhere (hasheq))
(define (given v name [default #f]) (hash-ref (description-properties v) name default))
(define (join . hs) (for*/fold ([all (hasheq)]) ([h (in-list hs)] [(k v) (in-hash h)]) (hash-set all k v)))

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
  (append (if icon (list (inputs image-type icon #:look-from 'parent)) '())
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
  (define chosen (index-where choices (lambda (c) (equal? (car c) (given v 'value)))))
  (define selection (cond [keep? (node-selection was)] [choice? (signal chosen)] [else #f]))
  (cond
    [keep?
     (update-arguments! (live-element self) (node-arguments was) arguments)
     (when (and choice? (eq? (asks was v self 'value) 'set)) (signal-set! selection chosen))]
    [else
     (define report (hash-ref arguments0 'on-change #f))
     (define el
       (if choice?
           (construct choice (description-key v) (map cdr choices)
                      (hash-set* arguments 'selection selection
                                 'on-change (lambda (i)
                                              (signal-set! selection i)
                                              (when report (report (car (list-ref choices i)))))))
           (construct checkbox (description-key v) (given v 'label "") arguments)))
     (when choice? (own-signal! el 'selection selection))
     (set-live-element! self el)])
  (node v placed arguments '() self selection))

(define (construct make key content arguments)
  (define pairs (sort (for/list ([(n x) (in-hash (hash-set arguments 'key key))]) (cons (string->keyword (symbol->string n)) x))
                      keyword<? #:key car))
  (keyword-apply make (map car pairs) (map cdr pairs) (list content)))

;; ---- what a person changed ----------------------------------------------------------------------------------

(define most-reported 200)
(define (reported! self name x)
  (define all (append (hash-ref (live-reported self) name '()) (list x)))
  (hash-set! (live-reported self) name (if (> (length all) most-reported) (cdr all) all)))

;; Whether anything reported in n's view has not come back in a description.
(define (awaits-answer? n)
  (or (for/or ([all (in-hash-values (live-reported (node-live n)))]) (pair? all))
      (ormap awaits-answer? (node-children n))))

;; What v asks of a property a person can change too: the 'same as the last description did; an 'echo
;; of a value reported, which is no request; or to 'set it.
(define (asks was v self name)
  (define x (asked v name))
  (define waiting (member x (hash-ref (live-reported self) name '())))
  (cond [(and was (equal? x (asked (node-description was) name))) 'same]
        [waiting (hash-set! (live-reported self) name (cdr waiting)) 'echo]
        [else (hash-remove! (live-reported self) name) 'set]))
(define unset (string->uninterned-symbol "unset"))
;; What v gives for a property, to compare: the keys of the rows chosen are a set, whatever their order.
(define (asked v name)
  (define x (given v name unset))
  (if (and (eq? name 'selected-keys) (list? x)) (list->set x) x))

;; ---- from a description's properties to an element's arguments -------------------------------------------

;; name -> value. An argument that is not itself data (a callback, a source) is the one made last time
;; while the properties it is made from are equal, so the skip check sees it is the same.
(define (arguments-of was v self on-event)
  (define k (description-kind v)) (define key (description-key v))
  (define now (description-properties v))
  (define before (if was (description-properties (node-description was)) (hasheq)))
  (define (made-from names name make)
    (define last (and was (hash-ref (node-arguments was) name #f)))
    (if (and last (for/and ([n (in-list names)]) (equal? (hash-ref now n #f) (hash-ref before n #f)))) last (make)))
  (define number-field? (and (eq? k 'field) (eq? (given v 'kind) 'number)))
  (define list? (memq k '(list table)))
  (define (report id value) (on-event (view-event id key value)))
  ;; what an action or a key in a list is about: the selected row, or the rows chosen where several can be
  (define (report-selection id)
    (define el (live-element self))
    (report id (cond [(eq? k 'grid) (selection->list (property el 'selection))]
                     [(not list?) #f]
                     [(eq? (property el 'selection) 'many) (set->list (property el 'selected-keys))]
                     [else (property el 'selected)])))
  ;; the callback for an event: it sends what the property's table says the event carries (tree/property.rkt)
  (define (callback p id)
    (define form (property-spec-described p))
    (define of (event-form-of form))
    (lambda arguments
      (define el (live-element self))
      (define told (apply (event-form-value form) el arguments))
      (define value (if number-field? (read-number told) told))
      (when (or value (not number-field?))      ; a number half typed is no news
        (when of (reported! self of (reported-as el of value)))
        (report id value))))
  ;; what a description would give for the property el has now
  (define (reported-as el name value)
    (case name
      [(value selection) value]
      [else (property el name)]))
  ;; the argument for a property a person can change too
  (define (shared name argument make)
    (case (if (and was (hash-has-key? (node-arguments was) argument)) (asks was v self name) 'set)
      [(same) (hash-ref (node-arguments was) argument)]
      [(echo) (property (live-element self) argument)]
      [(set) (make)]))

  ;; what an editor or a grid makes of its properties, and those that are for that
  (define last (and was (node-arguments was)))
  (define-values (apart special)
    (case k
      [(editor) (values editing-properties (editing-arguments (live-part self) (live-element self) now before last report))]
      [(grid) (table-take! (live-part self) now (and was before) report)
              (values grid-properties (table-arguments (live-part self) now))]
      [else (values '() (hasheq))]))
  (define own
    (for/fold ([args special]) ([p (in-list (kind-properties k))]
                                #:when (hash-has-key? now (property-spec-name p))
                                #:unless (memq (property-spec-name p) apart))
      (define name (property-spec-name p))
      (define x (hash-ref now name))
      (cond
        [(callback-property? p) (if x (hash-set args name (made-from (list name 'kind) name (lambda () (callback p x)))) args)]
        [else
         (case name
           [(items actions keys label icon kind choices) args]
           [(columns) (hash-set args name (for/list ([c (in-list x)]) (if (string? c) (list c #f) c)))]
           [(drag) (hash-set args name (and x (made-from '(drag) name (lambda () (drag-made x report)))))]
           [(drop) (hash-set args name (and x (made-from '(drop) name (lambda () (drop-made x report)))))]
           [(drag-row)
            (hash-set args name (and x (made-from '(drag-row items) name
                                                  (lambda () (row-drag-made x (given v 'items '()) (lambda () (live-element self)) report)))))]
           [(drop-row) (hash-set args name (and x (made-from '(drop-row) name (lambda () (row-drop-made x report)))))]
           [(drag-cells) (hash-set args name (and x (made-from '(drag-cells) name (lambda () (cells-drag-made x (live-part self) report)))))]
           [(drop-cells) (hash-set args name (and x (made-from '(drop-cells) name (lambda () (cells-drop-made x (live-part self) report)))))]
           [(value)
            (case (given v 'kind)
              [(choice) args]                      ; its selection, in render-control
              [(check) (hash-set args 'checked? (shared name 'checked? (lambda () x)))]
              [else (hash-set args 'value (shared name 'value (lambda () (cond [(not x) ""] [number-field? (number->string x)] [else x]))))])]
           [(selected-keys) (hash-set args name (shared name name (lambda () (list->set x))))]
           [(selection) (hash-set args name (if (eq? k 'grid) (shared name name (lambda () (and x (apply grid-selection x)))) x))]
           [(checked? selected expanded column-widths) (hash-set args name (shared name name (lambda () x)))]
           [else (hash-set args name x)])])))
  (define keys (given v 'keys (hash))) (define actions (given v 'actions '()))
  (define (menu)
    (made-from '(actions) 'context-menu
               (lambda ()
                 (for/list ([a (in-list actions)])
                   (action (action-data-id a) (action-data-title a) #:keys (action-data-keys a)
                           #:enabled? (action-data-enabled? a)
                           #:checked? (action-data-checked? a) #:icon (action-data-icon a)
                           #:run (lambda () (report-selection (action-data-id a))))))))
  (define extra
    (case k
      [(list table)
       (define source (hasheq 'source (made-from '(items role) 'source (lambda () (items-source (given v 'items '()) (given v 'role))))))
       (if (null? actions) source (hash-set source 'context-menu (menu)))]
      ;; as the button constructor does for a button with text
      [(button) (if (and (given v 'label) (not (hash-has-key? now 'min-width))) (hasheq 'min-width 64) (hasheq))]
      [(field) (if (and (given v 'label) (not (given v 'name))) (hasheq 'name (given v 'label)) (hasheq))]
      [else (hasheq)]))
  (define (bindings)
    (for/fold ([h (for/hash ([(k id) (in-hash keys)]) (values k (lambda () (report-selection id))))])
              ([a (in-list (hash-ref extra 'context-menu '()))])
      (for/fold ([h h]) ([k (in-list (action-keys a))]) (hash-set h k a))))
  (define bound
    (if (and (hash-empty? keys) (andmap (lambda (a) (null? (action-data-keys a))) actions))
        (hasheq)
        (hasheq 'keys (made-from '(keys actions) 'keys bindings))))
  (join own extra bound))

(define (selection->list s)
  (and s (list (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s))))

;; ---- drag and drop (rally #249) ---------------------------------------------------------------------------
;; (report id value) sends the event. What a drop takes is settled here from the description alone: its author may
;; be in another place, and the pointer does not wait for it.

(define ((end-of id report) action) (when id (report id action)))
(define ((drag-made d report) x y)
  (define parts
    (append (if (drag-description-text d) (list (as-text (drag-description-text d))) '())
            (if (drag-description-html d) (list (as-html (drag-description-html d))) '())
            (if (pair? (drag-description-files d)) (list (as-files (map path->complete-path (drag-description-files d)))) '())))
  (drag (drag-data #:clip (apply clip parts) #:value (drag-description-value d))
        #:actions (drag-description-actions d) #:on-end (end-of (drag-description-on-end d) report)))

;; The pressed row, or all the rows chosen when it is one of them, in the list's order.
(define ((row-drag-made d items list-element report) pressed)
  (define el (list-element))
  (define chosen (if (eq? (property el 'selection) 'many) (property el 'selected-keys) (set)))
  (define dragged
    (if (set-member? chosen (item-key pressed))
        (let chosen-in ([items items])
          (append* (for/list ([i (in-list items)])
                     (define under (chosen-in (item-children i)))
                     (if (set-member? chosen (item-key i)) (cons i under) under))))
        (list pressed)))
  (drag (drag-data #:text (string-join (map item-copy dragged) "\n")
                   #:value (cons (row-drag-description-tag d) (map item-key dragged)))
        #:actions (row-drag-description-actions d) #:on-end (end-of (row-drag-description-on-end d) report)))

;; The first of what d takes that the drag has: its form, or #f.
(define (form-taken d data)
  (define value (drag-data-value data))
  (define forms (drag-data-forms data))
  (for/or ([t (in-list (drop-description-takes d))])
    (cond [(symbol? t) (and (if (eq? t 'value) (and value (plain-data? value)) (member t forms)) t)]
          [else (and (pair? value) (eq? (car value) (cadr t)) (plain-data? value) 'value)])))
;; How a drop at e would be taken, or #f.
(define (action-taken d e)
  (define allowed (filter (lambda (a) (memq a (drop-description-actions d))) (drop-event-actions e)))
  (and (pair? allowed) (form-taken d (drop-event-data e))
       (drop-event-action (drop-event (drop-event-data e) (drop-event-x e) (drop-event-y e) allowed (drop-event-mods e)))))
;; Reports it, once what was dropped has been read; what another application fails to give is no event.
(define (report-drop d e action row place report #:as [as (lambda (form value) (dropped form value action row place))])
  (define data (drop-event-data e))
  (define form (form-taken d data))
  (define (tell value) (report (drop-description-id d) (as form value)))
  (cond [(eq? form 'value) (tell (drag-data-value data))]
        [form (request-drag-data data (list form) (lambda (got value) (when got (tell value))))]))
(define (drop-made d report)
  (drop-target #:over (lambda (e) (action-taken d e))
               #:on-drop (lambda (e action) (report-drop d e action #f #f report))))
;; An empty list has no row to be before or after: a drop there is 'on no row, whatever the places.
(define (row-drop-made d report)
  (row-drop #:over (lambda (e it place) (and (or (not it) (memq place (drop-description-places d))) (action-taken d e)))
            #:on-drop (lambda (e action it place) (report-drop d e action (and it (item-key it)) place report))))

;; Cells (rally #434). What is dragged says the version its places are of, for whoever it is dropped on; its text goes along when all of it is there.
(define ((cells-drag-made d table report) what range)
  (define text (table-text table range))
  (drag (drag-data #:text text
                   #:value (list (row-drag-description-tag d) (table-version table) what
                                 (list (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range))))
        #:actions (row-drag-description-actions d) #:on-end (end-of (row-drag-description-on-end d) report)))
;; 'on is a cell, and 'before or 'after a line between two rows or columns.
(define (cells-drop-made d table report)
  (define places (drop-description-places d))
  (grid-drop #:over (lambda (e place) (and (if (eq? (car place) 'cell) (memq 'on places) (or (memq 'before places) (memq 'after places))) (action-taken d e)))
             #:on-drop (lambda (e action place)
                         (table-send! table)
                         (define-values (version number) (values (table-version table) (table-number table)))
                         (report-drop d e action #f #f report #:as (lambda (form value) (cells-dropped version number form value action place))))))

;; Digits with a sign and a point: what is still being typed ("-", "3e") is not reported.
(define (read-number s)
  (and (regexp-match? #px"^\\s*[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)\\s*$" s)
       (string->number (regexp-replace* #px"\\s" s "") 10)))

(define (items-source items role)
  (if (or (eq? role 'tree) (ormap (lambda (i) (pair? (item-children i))) items))
      (tree-source items item-children #:label item-label #:icon item-icon #:key item-key #:enabled? item-enabled?
                   #:detail item-detail #:cells item-cells #:presents item-presents #:text item-copy)
      (list-source items #:label item-label #:icon item-icon #:key item-key #:enabled? item-enabled?
                   #:detail item-detail #:cells item-cells #:presents item-presents #:text item-copy)))
(define (item-copy i) (or (item-text i) (item-label i)))
