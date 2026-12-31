#lang racket/base
;; A text in a margin of a page, or at its foot, edited where it stands (rally #622): what a page-setup's header, footer or foot answers with a margin-text. It is edited in a text
;; view of its own, a child that lies over the place where the text is drawn and lays it out alike, on one sheet without margins as wide as the text (page-setup-as-sheet). So the caret, the
;; commands, input methods, the clipboard and what a screen reader is told are a text view's. Its document stays the program's: each edit goes to the margin-text's on-change, and the
;; document that the setup answers from then on is shown here and on every page that has it.
;;
;; The view here says what of the text shows, since a text at the foot may go on over several pages: the part with the caret does, on its page. The child never scrolls by itself
;; (margin-view?, state.rkt).
(require racket/list "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/element.rkt" "../../tree/floating.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/layout.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "../../mechanisms/page-layout.rkt" "../../runtime/element-services.rkt" "state.rkt" "document.rkt" "column.rkt" "edge-lines.rkt" "sheets.rkt" "edges.rkt" "change.rkt")
(provide edit-margin! close-margin! text-view-margin-view settle-margin! lay-margin! margin-edited? press-margin!)

;; side, where: 'header or 'footer and the page, from 1; or 'foot and the name. view: the child. said: the margin-text as it was last given. show?: whether its caret is to be brought in sight
;; floating: what the child is told for #:floating, with what it was made of, or #f
(struct open-margin (side where view [said #:mutable] [show? #:mutable] [floating #:mutable]))
(define (text-view-margin-view el) (let ([m (text-state-margin (state el))]) (and m (open-margin-view m))))
;; Whether an edge is what is edited, which its view draws
(define (margin-edited? el e)
  (define m (text-state-margin (state el)))
  (and m (eq? (edge-side e) (open-margin-side m)) (edge-said e) (at-edge? m e) #t))
(define (at-edge? m e)
  (if (eq? (open-margin-side m) 'foot) (equal? (edge-part e) (list (open-margin-where m))) (= (edge-page e) (open-margin-where m))))

;; What the setup answers now, when that is a margin-text, else #f
(define (said-now el side where)
  (define f (flow-of el)) (define p (pages-of el f))
  (define v (if (eq? side 'foot)
                (let ([foot (page-setup-foot (paper el))]) (and foot (foot where)))
                (and (page-there? p f (sub1 where)) (margin-said el side (sub1 where)))))
  (and (margin-text? v) v))

;; Opens the text for editing with the caret at a position, or at its end for #f, and the focus there. -> its view, or #f when nothing there can be edited.
(define (edit-margin! el side where [at #f])
  (define v (and (paper el) (laid-out? el) (said-now el side where)))
  (define m (text-state-margin (state el)))
  (cond
    [(not v) #f]
    [else
     (define view
       (cond
         [(and m (eq? (open-margin-side m) side) (equal? (open-margin-where m) where)) (open-margin-view m)]
         [else
          (when m (take-away! el m))
          (define view (make-view el v))
          (set-text-state-margin! (state el) (open-margin side where view v #t #f))
          (append-child! el view)
          (run-callback! el 'on-margin view)
          view]))
     (define end (sub1 (editor-state-length (margin-text-document v))))
     (define pos (if at (min at end) end))
     (text-view-select! view pos pos)
     (show-caret! el)
     (define r (element-root-of el))
     (when r (root-focus! r view))
     view]))
(define (close-margin! el)
  (define m (text-state-margin (state el)))
  (when m
    (define r (element-root-of el))
    (define focused? (holds-focus? el (open-margin-view m)))
    (take-away! el m)
    (when (and r focused?) (root-focus! r el))
    (run-callback! el 'on-margin #f)))
(define (take-away! el m)
  (set-text-state-margin! (state el) #f)
  (remove-child! el (open-margin-view m))
  (invalidate! el '(arrange paint accessibility)))
(define (show-caret! el)
  (define m (text-state-margin (state el)))
  (when m (set-open-margin-show?! m #t) (invalidate! el '(arrange paint accessibility))))

;; The child. What it does by itself is as in the view that it is in.
(define (make-view el v)
  (define (now) (let ([m (text-state-margin (state el))]) (if m (open-margin-said m) v)))
  (define same '(styled? typed-properties words keymap on-undo can-undo? can-redo?))
  (define view
    (inputs->element
     (checked-inputs (element-type el) #f
                     (for/fold ([h (hasheq 'document (margin-text-document v)
                                           'pages (sheet-for 100 100 1 beside 0)
                                           'on-change (lambda (d tr) (define proc (margin-text-on-change (now))) (when proc (proc d tr)) (show-caret! el))
                                           'on-selection (lambda (from to) (define proc (margin-text-on-selection (now))) (when proc (proc from to)) (show-caret! el)))])
                               ([name (in-list same)])
                       (hash-set h name (property el name)))
                     '())))
  (make-margin-view! view)
  (make-printed! view)
  view)
;; Paper with the text's width and nothing around it but room for a caret at either end, and less than a pixel above
(define beside 2)
(define (sheet-for width height scale left top)
  (page-setup-as-sheet (page-setup #:paper (cons (/ (+ left width beside) scale) (/ (max (+ top height) (+ top (* 40 scale))) scale)) #:margins (list (/ top scale) (/ beside scale) 0 (/ left scale)) #:scale scale)))

;; A press on a text at the foot, or a second one on a header or a footer, opens it with the caret there. -> whether it did
(define (press-margin! el x y clicks)
  (define e (and (paper el)
                 (for/first ([e (in-list (edges-in-view el))]
                             #:when (and (edge-said e) (or (eq? (edge-side e) 'foot) (>= clicks 2)) (<= (rect-y (edge-bounds e)) y (rect-bottom (edge-bounds e)))))
                   e)))
  (and e
       (let-values ([(pos _side) (placement-position-at (edge-placement e) x y)])
         (edit-margin! el (edge-side e) (if (eq? (edge-side e) 'foot) (car (edge-part e)) (edge-page e)) pos))
       #t))

;; ---- its place ------------------------------------------------------------------------------------------

;; The edge that has the caret, on the page where it is now, with the sheet's top at y; or #f when it is nowhere any more. A text at the foot starts on the page of its place, or after it.
(define (edge-with-caret el m)
  (define f (flow-of el)) (define p (pages-of el f))
  (define caret (text-view-state-caret (view (open-margin-view m))))
  (define (on-sheet n) (filter (lambda (e) (and (edge-said e) (eq? (edge-side e) (open-margin-side m)) (at-edge? m e)))
                               (edges-of-sheet el n (exact-round* (- (sheet-top el p n) (desk-top el))))))
  (define (has-caret? e)
    (define rows (map placed-row-row (placement-rows (edge-placement e))))
    (<= (flow-row-start (car rows)) caret (flow-row-end* (last rows))))
  (cond
    [(eq? (open-margin-side m) 'foot)
     (define place (for/first ([r (in-list (sort (property-set-of-key (text-flow-properties f) 'foot) < #:key first))] #:when (equal? (third r) (open-margin-where m))) (first r)))
     (and place
          (let look ([n (page-of el place 'after)] [last-one #f] [left 1000])
            (define e (and (> left 0) (page-there? p f n) (findf values (on-sheet n))))
            (cond [(and e (has-caret? e)) e]
                  [(or e (and (not last-one) (> left 990) (page-there? p f n))) (look (add1 n) (or e last-one) (sub1 left))]
                  [else last-one])))]
    [else (and (page-there? p f (sub1 (open-margin-where m))) (let ([all (on-sheet (sub1 (open-margin-where m)))]) (and (pair? all) (car all))))]))
(define (flow-row-end* r) (if (flow-line? r) (flow-row-end r) (text-table-to (flow-row-table r))))
(define (exact-round* x) (inexact->exact (round x)))

;; Before the rest is laid out: the text as the setup has it now, and the view scrolled so that its caret shows. What is no longer there is closed.
(define (settle-margin! el)
  (define m (text-state-margin (state el)))
  (when m
    (define v (and (paper el) (said-now el (open-margin-side m) (open-margin-where m))))
    (define inner (open-margin-view m))
    (when v
      (set-open-margin-said! m v)
      (define d (margin-text-document v))
      (unless (eq? d (property inner 'document)) (set-property! inner 'document d))
      (define read-only? (or (property el 'read-only?) (not (margin-text-on-change v))))
      (unless (eq? read-only? (property inner 'read-only?)) (set-property! inner 'read-only? read-only?)))
    (define e (and v (edge-with-caret el m)))
    (cond
      [(not e) (element-after-layout! el (lambda () (when (eq? m (text-state-margin (state el))) (close-margin! el))))]
      [(open-margin-show? m)
       (set-open-margin-show?! m #f)
       (define caret (text-view-state-caret (view inner)))
       (define rows (placement-rows (edge-placement e)))
       (define row (or (for/last ([r (in-list rows)] #:when (<= (flow-row-start (placed-row-row r)) caret)) r) (car rows)))
       (define-values (top bottom) (values (- (placed-row-y row) pad) (+ (placed-row-y row) (flow-row-height (placed-row-row row)) pad)))
       (define by (cond [(< top 0) top] [(> bottom (full-height el)) (min top (- bottom (full-height el)))] [else 0]))
       (unless (= by 0) (keep-view! el (state-at-desk el (view el) (+ (desk-top el) by))))])))
;; The child's paper is as wide as the text, so what goes by the page across is told as a place beside the text (rally #537). The view here draws it (floats.rkt), and in the child the
;; rows make room for it.
(define (floating-in m say on)
  (define-values (before paper) (beside-text on))
  (define key (list say before paper))
  (define (told name)
    (define v (say name))
    (define c (and v (floating-content v)))
    (cond
      [(and v (eq? (floating-x-from v) 'page) (inline-image? c))
       (define x (floating-x v)) (define over (- paper (inline-image-width c)))
       (floating c #:stands (floating-stands v) #:x (- (case x [(left) 0] [(center) (/ over 2)] [(right) over] [else x]) before) #:y (floating-y v) #:y-from (floating-y-from v) #:apart (floating-apart v))]
      [else v]))
  (unless (and (open-margin-floating m) (equal? key (car (open-margin-floating m)))) (set-open-margin-floating! m (cons key (and say told))))
  (cdr (open-margin-floating m)))
;; Lays the child over its text.
(define (lay-margin! el)
  (define m (text-state-margin (state el)))
  (when m
    (define inner (open-margin-view m))
    (define e (and (paper el) (edge-with-caret el m)))
    (cond
      [e
       (define z (sheet-zoom el))
       (define on (paged-page-setup (pages-of el (flow-of el)) (sub1 (edge-page e))))
       (define-values (tx tw) (sheet-column el (sub1 (edge-page e))))
       (define rows (placement-rows (edge-placement e)))
       (define y (placed-row-y (car rows)))
       (define end (min (placed-row-bottom (last rows)) (+ (placed-row-y (last rows)) (flow-row-height (placed-row-row (last rows))))))
       (define high (for/sum ([r (in-list (foot-rows el (edge-said e) tw on))]) (flow-row-height r)))
       (define (say! name v) (unless (equal? v (property inner name)) (set-property! inner name v)))
       ;; the child starts at a whole pixel, and its text where it stands without the child
       (define-values (x0 y0) (values (floor (* z (- tx beside))) (floor (* z y))))
       (define-values (left top) (values (- tx (/ x0 z)) (- y (/ y0 z))))
       (say! 'pages (sheet-for tw high (page-setup-scale on) left top))
       (say! 'decorations (margin-text-decorations (edge-said e)))
       (say! 'name (margin-text-name (edge-said e)))
       (say! 'floating (floating-in m (property el 'floating) on))
       (for ([name (in-list '(font foreground))]) (say! name (property el name)))
       (for ([name (in-list '(zoom line-spacing paragraph-space))]) (say! name (property el name)))
       ;; half a pixel more than the sheet, whose place is a whole number of them
       (define-values (w h) (values (+ (* z (+ left tw beside)) 1/2) (max 1 (* z (+ top (- end y))))))
       (void (layout-child! inner (constraints w w h h)))
       (place-child! inner x0 y0)
       (define s (view inner))
       (unless (< (abs (- (desk-top inner) (edge-from e))) 1/100)
         (keep-view! inner (state-at-desk inner s (edge-from e)))
         (invalidate! inner '(paint accessibility)))]
      [else   ; until it is closed, once the layout is done
       (void (layout-child! inner (constraints 100 100 20 20)))
       (place-child! inner 0 -1000)])))
