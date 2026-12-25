#lang racket/base
;; Rows as elements (#:row; rally #137).
(require racket/math racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../runtime/element-services.rkt"
         "../../mechanisms/input.rkt" "../../mechanisms/item-source.rkt" "../../base/row-scroll.rkt" "state.rkt" "kind.rkt" "rows.rkt" "measured.rkt"
         "geometry.rkt" "scroll.rkt" "selection.rkt")
(provide on-row-control? control-at? row-view-of layout)

;; Whether a pointer event that climbed to the list is on a control in a row's element (#:row): a button or a
;; field there takes its own presses, which then neither select nor activate the row.
(define (on-row-control? el e) (control-at? el (event-x e) (event-y e)))
(define (control-at? el x y)
  (define r (and (pair? (element-children el)) (element-root-of el)))
  (define b (element-absolute-bounds el))
  (define target (and r (root-hit r (+ (rect-x b) x) (+ (rect-y b) y))))
  (and target (not (eq? target el))
       (for/or ([t (in-list (cons target (element-ancestors target)))] #:break (eq? t el)) (element-focusable? t))))

;;
;; With #:row, each row in view is an element, a child of the list, that (row item selected?) made. It is kept
;; under its row's key while the row is in view, its item is the same (equal?) and it is selected or not as it
;; was; otherwise the function is asked again. What it gives then replaces the element, and takes over what the person
;; was doing in it: the focus, the caret, what is typed (carry-state!, rally #308). When it gives inputs (element.rkt)
;; the element made before stays, and is brought up to date in what differs. A row that leaves the view lets its element go. The list still draws
;; the row's background, the selection's mark and a tree's chevron, and gives the element the room after them.
;; With #:row-height 'content that is the width; the height is the element's.

(define (row-view-of el key)
  (define kept (list-state-row-views (state el)))
  (define v (and kept (hash-ref kept key #f)))
  (and v (vector-ref v 2)))

(define (pressed-within? view)
  (or (has-state? view 'pressed) (ormap pressed-within? (element-children view))))

(define (layout el c)
  (define s (constraints-clamp c (intrinsic el)))
  (when (and (eq? (property el 'selection) 'many) (measured? el))
    (raise-arguments-error 'list-view "#:selection 'many is for a list or a tree (no menu, tab strip or list box)"
                           "role" (list-view-role el)))
  (glide-on! el)
  (define make (property el 'row))
  (cond
    [make
     (when (measured? el)
       (raise-arguments-error 'list-view "#:row is for a list or a tree (no menu, tab strip or list box)"
                              "role" (list-view-role el)))
     (when (property el 'columns)
       (raise-arguments-error 'list-view "#:row and #:columns are not for one list: a row's element is the whole row"))
     ;; a selection the application sets asks for the rows again, as one the list sets does (shown-changed)
     (unless (list-state-row-watch? (state el))
       (set-list-state-row-watch?! (state el) #t)
       (watch-properties! el '(selected selected-keys) (lambda () (when (property el 'row) (invalidate! el '(measure))))))
     (place-row-views! el make (size-w s) (size-h s))]
    [(content-height? el) (raise-arguments-error 'list-view "#:row-height 'content is the height of a row's element, so it needs #:row")]
    [(pair? (element-children el)) (set-list-state-row-views! (state el) #f) (set-children! el '())]
    [else (void)])
  s)

(define (place-row-views! el make w h)
  (define inset (inset-of el))
  (define rs (list-view-rows el))
  (define sel (selected-index el))
  (define kept (list-state-row-views (state el)))
  (define tree? (eq? (list-view-role el) 'tree))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define r (element-root-of el))
  (define focused (and r (root-focused r)))
  (define heir #f)   ; the element made in place of the one that has the focus
  (define (replace! old new)
    (unless (eq? old new)
      (carry-state! old new (lambda (from to) (when (eq? from focused) (set! heir to)))))
    new)
  ;; the rows to ask for again whatever was kept: #t (all: another function), or indices (their items changed inside)
  (define stale (if (eq? (list-state-row-views-by (state el)) make) (list-state-row-views-stale (state el)) #t))
  (set-list-state-row-views-by! (state el) make)
  (set-list-state-row-views-stale! (state el) '())
  ;; the row's entry: its item, whether it was selected, and the element made for the two
  (define (entry-of i)
    (define r (rows-ref rs i))
    (define key (source-row-key r)) (define it (source-row-item r)) (define sel? (selected-row? el i key sel))
    (define old (and kept (hash-ref kept key #f)))
    (cond
      [(and old (not (or (eq? stale #t) (memv i stale))) (eq? (vector-ref old 1) sel?) (equal? (vector-ref old 0) it))
       old]
      ;; a press that began in the row is still down, and its element would be replaced: it stays, as it
      ;; is, until the release, so that the press that selected the row is also the click its content hears
      [(and old (not (element-inputs (vector-ref old 2))) (pressed-within? (vector-ref old 2)))
       (set-list-state-row-views-held! (state el) #t)
       old]
      [else
       (define made (make it sel?))
       (vector it sel?
               (cond [(element? made) (if old (replace! (vector-ref old 2) made) made)]
                     ;; inputs: the element made before is brought up to date in what differs, and stays
                     [(inputs? made) (if (and old (element-inputs (vector-ref old 2)))
                                         (update-element! (vector-ref old 2) made)
                                         (inputs->element made))]
                     [else (raise-arguments-error 'list-view "#:row did not give an element or inputs"
                                                  "item" it "it gave" made)]))]))
  (define entries (make-hasheqv))     ; row -> its entry, for this layout; two rows of one key are refused
  (define rows-of (make-hash))
  (define (entry! i)
    (hash-ref! entries i
               (lambda ()
                 (define key (source-row-key (rows-ref rs i)))
                 (when (hash-has-key? rows-of key)
                   (raise-arguments-error 'list-view "two rows have the same key" "key" key))
                 (hash-set! rows-of key i)
                 (entry-of i))))
  (define (view-of i) (vector-ref (entry! i) 2))
  (define (x-of i) (+ inset (* indent (source-row-depth (rows-ref rs i))) (if tree? (+ chevron gap) 0)))
  (define (width-of i) (max 0 (- w (x-of i) inset)))
  ;; what a row's element comes to at its row's width, in whole pixels, as rows are placed. It has its look
  ;; from the list, so it is a child first.
  (define (content-height i)
    (define view (view-of i))
    (unless (eq? (element-parent view) el)
      (replace-children! el (append (element-children el) (list view))))
    (define width (width-of i))
    (max 1 (exact-ceiling (size-h (layout-child! view (constraints width width 0 +inf.0))))))
  (define placed (if (content-height? el) (settle-content! el h content-height) (rows-shown el h)))
  (define shown (filter-not (lambda (p) (sep? el (placed-row-index p))) placed))
  ;; the focus in a row that leaves the view, or whose new element has nothing in its place, comes to the list
  (define held? (and focused (not (eq? focused el)) (memq el (element-ancestors focused))))
  (set-children! el (for/list ([p (in-list shown)]) (view-of (placed-row-index p))))
  (set-list-state-row-views! (state el)
             (for/hash ([p (in-list shown)])
               (define i (placed-row-index p))
               (values (source-row-key (rows-ref rs i)) (entry! i))))
  (when (and held? (not (memq el (element-ancestors focused))))
    (root-focus! r (if (and heir (memq el (element-ancestors heir))) heir el)))
  (for ([p (in-list shown)])
    (define i (placed-row-index p)) (define width (width-of i)) (define x (x-of i))
    (unless (content-height? el) (layout-child! (view-of i) (tight width (placed-row-height p))))
    (place-child! (view-of i) (if rtl? (- w x width) x) (+ (header-h el) (placed-row-y p)))))

;; Carries out what moves the list waited for (move!), with rows as high as measure says, and keeps where that leads and
;; the rows in view there. -> those rows
(define (settle-content! el h measure)
  (define st (state el))
  (define n (n-rows el))
  (define seps? (source-has-separators? (src el)))
  (define (height i) (if (and seps? (sep? el i)) sep-h (measure i)))
  (define room (rows-room el h))
  (define-values (top0 shift0) (kept-place el))
  (define-values (top1 shift1)
    (for/fold ([t top0] [s shift0]) ([m (in-list (list-state-moves st))]) (moved el m t s height room)))
  (define-values (top shift) (settle top1 shift1 n height room))
  (keep-place! el top shift)
  (set-list-state-moves! st '())
  (define placed (rows-from top (exact-round shift) n height (max 0 (- h (header-h el)))))
  (set-list-state-placed! st placed)
  (when (list-state-hover st)
    (define at (list-state-pointer st))
    (set-list-state-hover! st (row-under el (car at) (cdr at))))
  placed)
