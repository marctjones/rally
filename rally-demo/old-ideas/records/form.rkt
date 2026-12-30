#lang racket/base
;; The form of a table: the same boxes in the same places, to read and type in, to say what to look for, or to be moved about.
(require racket/contract/base racket/list racket/string
         "../../../rally/main.rkt" "../../../rally/element.rkt" "../../../rally/transfer.rkt" (only-in "../../../rally/draw.rkt" rect-w)
         (only-in "../base/store.rkt" store-thing thing-field thing-id) "../base/merge.rkt" "model.rkt" "desk.rkt")
(provide (contract-out [form-view (-> desk? element?)] [box-settings (-> desk? element?)] [links-here (-> desk? element?)]))

(define row-height 60)          ; of a box while the form is changed
(define line-height 48)         ; of a label with one line below it
(define gap 12)
(define columns (for/list ([_ (in-range grid-columns)]) (fr 1)))

;; A signal of what find gives, which keeps the last there was: an element may live a moment longer than what it shows
(define (steady find)
  (define last #f)
  (computed (lambda () (define v (find)) (when v (set! last v)) last)))
(define (live-part d id) (steady (lambda () (findf (lambda (p) (equal? id (part-id p))) (signal-ref (desk-parts d))))))
(define (placed p get) (signal-map get p))

(define (form-view d)
  ;; made anew when boxes come and go or a field is of another type; all else is followed by what is there
  (define shape (computed (lambda () (cons (signal-ref (desk-mode d)) (for/list ([p (in-list (signal-ref (desk-parts d)))]) (cons (part-id p) (field-type (part-field p))))))
                          #:name 'shape))
  (define steady-shape (signal-map (lambda (s) (cons (car s) (sort (cdr s) string<? #:key car))) shape))
  (signal-view steady-shape #:align-self 'stretch
               (lambda (s) (if (eq? 'change (car s)) (change-view d (map car (cdr s))) (fill-view d (car s) (map car (cdr s)))))))

;; ---- reading, typing and looking --------------------------------------------------------------------

(define (fill-view d mode ids)
  (define places (map part-id (signal-peek (desk-parts d))))
  (define boxes
    (for/list ([id (in-list (sort ids < #:key (lambda (id) (or (index-of places id) 0))))])     ; Tab goes by the place on the form
      (define p (live-part d id))
      (define f (part-field (signal-peek p)))
      (define now (signal-map part-field p))
      (define alone? (and (equal? "yes-no" (field-type f)) (eq? mode 'browse)))
      (column #:key id #:gap 4 #:align 'stretch
              #:grid-row (placed p part-row) #:grid-column (placed p part-column) #:column-span (placed p part-width) #:row-span (placed p part-lines)
              (if alone? (text "" #:height 18) (text (signal-map field-label now) #:style-class 'secondary))
              (if (eq? mode 'find) (wanted-box d f now) (value-box d f now p))
              (and (eq? mode 'browse) (two-versions d f)))))
  (apply grid #:columns columns #:rows (signal-map rows-to-fill (desk-parts d)) #:column-gap gap #:row-gap gap boxes))

;; A row is as high as what begins and ends in it. One that only a higher box runs through has the height of a line.
(define (rows-to-fill ps)
  (define n (for/fold ([n 1]) ([p (in-list ps)]) (max n (+ (part-row p) (part-lines p)))))
  (define single (for/hash ([p (in-list ps)] #:when (= 1 (part-lines p))) (values (part-row p) #t)))
  (for/list ([i (in-range n)]) (if (hash-ref single i #f) auto (px line-height))))

(define (value-box d f now p)
  (define value (computed (lambda () (define r (signal-ref (desk-current d))) (if r (thing-field r (field-key f)) ""))))
  (define words (computed (lambda () (signal-ref (desk-store d)) (value-text (desk-now d) f (signal-ref value)))))
  (define name (signal-map field-label now))
  (define (put! v #:whole? [whole? #f])
    (define r (signal-peek (desk-current d)))
    (when r (edit! d (thing-id r) (signal-peek now) v #:whole? whole?)))
  (case (field-type f)
    [("formula") (text (computed (lambda () (define r (signal-ref (desk-current d))) (if r (record-text (signal-ref (desk-store d)) r (signal-ref now)) ""))) #:wrap? #t)]
    [("yes-no") (checkbox name #:checked? (signal-map (lambda (v) (eq? v #t)) value) #:on-change (lambda (v) (put! v #:whole? #t)))]
    [("long") (text-area words #:name name #:height (signal-map (lambda (p) (- (* (part-lines p) (+ line-height gap)) gap 22)) p) #:on-change put!)]
    [("choice" "link")
     (define link? (equal? "link" (field-type f)))
     (define options
       (computed (lambda ()
                   (define s (signal-ref (desk-store d)))
                   (define known (if link? (map thing-id (let ([rs (table-records s (field-to (signal-ref now)))]) (sort rs string-ci<? #:key (lambda (r) (record-title s (thing-id r))))))
                                     (field-choices (signal-ref now))))
                   (define v (signal-ref value))
                   (remove-duplicates (append '("") known (if (string? v) (list v) '()))))))
     (define pick
       (signal-view options #:grow 1
                    (lambda (options)
                      (choice options #:name name #:selected value #:align-self 'stretch
                              #:label (lambda (v) (if (equal? v "") "None" (value-text (desk-now d) f v)))
                              #:on-change (lambda (v) (put! v #:whole? #t))))))
     (if link?
         (row #:gap 4 #:align 'center pick
              (icon-button 'arrow-right #:name (signal-map (lambda (n) (format "Go to this ~a" (string-downcase n))) name)
                           #:enabled? (signal-map (lambda (v) (and (string? v) (not (string=? v "")))) value)
                           #:action (lambda () (go-to! d (signal-peek value)))))
         pick)]
    [("number" "date")
     (text-field value #:name name #:placeholder (if (equal? "date" (field-type f)) "Year-month-day" "") #:format (lambda (v) (value-text (desk-now d) f v))
                 #:parse (lambda (t) (define wrong (text-problem f t)) (if wrong (invalid wrong) (text->value (desk-now d) f t)))
                 #:on-change put!)]
    [else (text-field words #:name name #:on-change put!)]))

(define (wanted-box d f now)
  (text-field (signal-map (lambda (h) (hash-ref h (field-id f) "")) (desk-wanted d)) #:name (signal-map field-label now) #:placeholder "Anything"
              #:on-change (lambda (t) (signal-update! (desk-wanted d) (lambda (h) (hash-set h (field-id f) t))))
              #:on-enter (lambda (_) (leave-mode! d))))

;; Under a box whose value two copies disagree on: each value, whose it is, and a button to keep it
(define (two-versions d f)
  (define mine
    (computed (lambda ()
                (define id (signal-ref (desk-record d)))
                (findf (lambda (c) (and (equal? id (conflict-id c)) (eq? (field-key f) (conflict-field c)))) (signal-ref (desk-conflicts d))))))
  (signal-view mine #:visible? (signal-map conflict? mine) #:align-self 'stretch
               (lambda (c)
                 (if c
                     (text (format "Two versions: ~a" (string-join (map (lambda (v) (format "~a (~a)" (version-words (desk-now d) c v) (version-author v))) (conflict-versions c)) " or "))
                           #:foreground 'caution #:wrap? #t)
                     (text "")))))

;; The records whose links lead to this one, each a way to go there
(define (links-here d)
  (define there
    (computed (lambda ()
                (define s (signal-ref (desk-store d)))
                (define r (signal-ref (desk-current d)))
                (if (and r (eq? 'browse (signal-ref (desk-mode d))))
                    (for/list ([l (in-list (leading-here s (thing-id r)))])
                      (define table (record-table-id s (thing-id (first (cdr l)))))
                      (list (format "~a with this as ~a" (thing-field (store-thing s table) 'name) (string-downcase (field-label (car l))))
                            (for/list ([r (in-list (cdr l))]) (cons (thing-id r) (record-title s (thing-id r))))))
                    '()))))
  (signal-view there #:visible? (signal-map pair? there) #:align-self 'stretch
               (lambda (groups)
                 (column #:gap 8 #:align 'stretch
                         (for/list ([g (in-list groups)])
                           (column #:gap 4 #:align 'stretch
                                   (text (first g) #:style-class 'secondary)
                                   (text (add-between (for/list ([r (in-list (second g))]) (text-link (cdr r) (lambda () (go-to! d (car r))))) "   ") #:wrap? #t)))))))

;; ---- changing the form ------------------------------------------------------------------------------

;; Around the boxes: it uses up a press on one, or the split pane they are in would take it for a press on its divider, and
;; nothing could be dragged (rally #722; with that corrected, this goes)
(define-element press-end
  #:intrinsic (lambda (el) (intrinsic-size (only-child el)))
  #:min-content (lambda (el) (min-content-width (only-child el)))
  #:layout (lambda (el c) (define k (only-child el)) (begin0 (layout-child! k c) (place-child! k 0 0)))
  #:on-event (lambda (el e) (eq? (event-type e) 'pointer-down)))
(define (only-child el) (first (element-children el)))

(struct held (id left top))      ; a box that is being dragged, and where in it the pointer is
(define (change-view d ids)
  (define rows (signal-map (lambda (ps) (+ 2 (for/fold ([n 0]) ([p (in-list ps)]) (max n (+ (part-row p) (part-lines p)))))) (desk-parts d)))
  (define (cell-width) (/ (+ (rect-w (element-bounds board)) gap) grid-columns))
  (define (at x y) (values (inexact->exact (floor (/ y (+ row-height gap)))) (inexact->exact (round (/ x (cell-width))))))
  (define board
    (apply grid #:name "Boxes of the form" #:columns columns #:rows (signal-map (lambda (n) (for/list ([_ (in-range n)]) (px row-height))) rows) #:column-gap gap #:row-gap gap
           #:drop (drop-target
                   #:over (lambda (e) (and (held? (drag-data-value (drop-event-data e))) 'move))
                   #:on-drop (lambda (e _)
                               (define h (drag-data-value (drop-event-data e)))
                               (define-values (row column) (at (- (drop-event-x e) (held-left h)) (+ (- (drop-event-y e) (held-top h)) (/ row-height 2))))
                               (move-box! d (held-id h) row column)))
           (for/list ([id (in-list ids)]) (box-view d id))))
  (press-end board))

(define (box-view d id)
  (define p (live-part d id))
  (define (step! rows columns) (lambda () (define q (signal-peek p)) (move-box! d id (+ (part-row q) rows) (+ (part-column q) columns))))
  (define (grow! width lines) (lambda () (define q (signal-peek p)) (size-box! d id (+ (part-width q) width) (+ (part-lines q) lines))))
  (define chosen? (signal-map (lambda (now) (equal? now id)) (desk-part d)))
  (define (ink plain) (signal-map (lambda (on?) (if on? 'on-accent plain)) chosen?))
  (button #:key id #:name (signal-map (lambda (p) (format "~a, line ~a, column ~a, ~a wide" (field-label (part-field p)) (add1 (part-row p)) (add1 (part-column p)) (part-width p))) p)
          #:grid-row (placed p part-row) #:grid-column (placed p part-column) #:column-span (placed p part-width) #:row-span (placed p part-lines)
          #:height (signal-map (lambda (p) (- (* (part-lines p) (+ row-height gap)) gap)) p) #:cursor 'grab #:style-class (signal-map (lambda (on?) (if on? 'accent #f)) chosen?)
          #:action (lambda () (signal-set! (desk-part d) id))
          #:drag (lambda (x y) (signal-set! (desk-part d) id) (drag (drag-data #:value (held id x y)) #:actions '(move) #:within-window? #t))
          #:keys (hash 'left (step! 0 -1) 'right (step! 0 1) 'up (step! -1 0) 'down (step! 1 0)
                       '(shift left) (grow! -1 0) '(shift right) (grow! 1 0) '(shift up) (grow! 0 -1) '(shift down) (grow! 0 1)
                       'delete (lambda () (take-off! d id)) 'backspace (lambda () (take-off! d id)))
          (column #:gap 2 #:align 'center
                  (text (signal-map (lambda (p) (field-label (part-field p))) p) #:foreground (ink 'text))
                  (text (signal-map (lambda (p) (cdr (assoc (field-type (part-field p)) types))) p) #:font 'caption #:foreground (ink 'text-2)))))

;; Beside the form while it is changed: the chosen box, and the fields that are on no box
(define (box-settings d)
  (define chosen (signal-map (lambda (id ps) (and id (findf (lambda (p) (equal? id (part-id p))) ps))) (desk-part d) (desk-parts d)))
  (define off
    (signal-map (lambda (fs ps) (filter (lambda (f) (not (findf (lambda (p) (equal? (field-id f) (field-id (part-field p)))) ps))) fs)) (desk-fields d) (desk-parts d)))
  (column #:gap 16 #:align 'stretch
          (button "New Box" #:style-class 'accent #:action (lambda () (new-box! d)))
          (signal-view (signal-map (lambda (p) (and p (cons (part-id p) (field-type (part-field p))))) chosen)
                       (lambda (c) (if c (settings-of d (live-part d (car c)) (cdr c)) (text "Choose a box to change what it is." #:style-class 'secondary #:wrap? #t))))
          (signal-view off #:visible? (signal-map pair? off)
                       (lambda (fs)
                         (column #:gap 6 #:align 'stretch
                                 (text "Not on the form. What was typed there is kept." #:style-class 'secondary #:wrap? #t)
                                 (for/list ([f (in-list fs)])
                                   (row #:align 'center #:gap 8 (text (field-label f) #:grow 1) (button "Put Back" #:name (format "Put back ~a" (field-label f)) #:action (lambda () (put-back! d f))))))))))
(define (settings-of d p type)
  (define f (signal-map part-field p))
  (define (labelled name control) (column #:gap 4 #:align 'stretch (text name #:style-class 'secondary) control))
  (define others (map thing-id (tables (desk-now d))))
  (column #:gap 12 #:align 'stretch
          (labelled "Name" (text-field (signal-map field-label f) #:name "Name of the box" #:on-change (lambda (t) (set-field-part! d (signal-peek f) 'label t "Name a Box"))))
          (labelled "What it holds"
                    (choice (remove "formula" (map car types)) #:label (lambda (t) (cdr (assoc t types))) #:name "What it holds" #:selected (signal-map field-type f)
                            #:on-change (lambda (t)
                                          (when (and (equal? t "link") (not (field-to (signal-peek f)))) (set-field-part! d (signal-peek f) 'to (first others) "Link a Box"))
                                          (set-field-part! d (signal-peek f) 'type t "Change What a Box Holds"))))
          (and (equal? type "choice")
               (labelled "The list, a line for each"
                         (text-area (signal-map (lambda (f) (string-join (field-choices f) "\n")) f) #:name "The list" #:height 96
                                    #:on-change (lambda (t) (set-field-part! d (signal-peek f) 'choices (string-split t "\n" #:trim? #f) "Change a List")))))
          (and (equal? type "link")
               (labelled "Records of"
                         (choice others #:label (lambda (id) (thing-field (store-thing (desk-now d) id) 'name)) #:name "Records of" #:selected (signal-map field-to f)
                                 #:on-change (lambda (id) (set-field-part! d (signal-peek f) 'to id "Link a Box")))))
          (labelled "Width"
                    (slider #:name "Width" #:min 2 #:max grid-columns #:step 1 #:value (signal-map part-width p)
                            #:on-change (lambda (w) (size-box! d (part-id (signal-peek p)) (inexact->exact (round w)) (part-lines (signal-peek p))))))
          (button "Take Off the Form" #:align-self 'start #:action (lambda () (take-off! d (part-id (signal-peek p)))))))
