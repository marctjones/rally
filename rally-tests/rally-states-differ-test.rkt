#lang racket/base
;; Two states of a control that a person has to tell apart do not look alike, in any scheme on any system. Both are drawn
;; here and now, off screen, and compared with each other, never with a stored picture: a theme may change its colours as
;; long as its states stay apart.
(require rackunit racket/list racket/math "pixels.rkt"
         "../rally/private/drawing/gfx.rkt" "../rally/private/drawing/picture.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/theme/default.rkt" "../rally/private/theme/families.rkt" "../rally/private/host/headless.rkt"
         (only-in "../rally/main.rkt" checkbox choice icon-button button row text tab tabs tree list-source list-view column) "../rally/grid.rkt" "../rally/system.rkt" "../rally/editor.rkt")

;; ---- how different two pictures are ------------------------------------------------------------------

;; A colour's place in CIE Lab, where a distance of about 2 can just be seen.
(define (lab red green blue)
  (define (linear v) (let ([s (/ v 255.0)]) (if (<= s 0.04045) (/ s 12.92) (expt (/ (+ s 0.055) 1.055) 2.4))))
  (define r (linear red)) (define g (linear green)) (define b (linear blue))
  (define (f t) (if (> t 0.008856) (expt t 1/3) (+ (* 7.787 t) 16/116)))
  (define x (f (/ (+ (* 0.4124 r) (* 0.3576 g) (* 0.1805 b)) 0.9505)))
  (define y (f (+ (* 0.2126 r) (* 0.7152 g) (* 0.0722 b))))
  (define z (f (/ (+ (* 0.0193 r) (* 0.1192 g) (* 0.9505 b)) 1.089)))
  (list (- (* 116 y) 16) (* 500 (- x y)) (* 200 (- y z))))

;; The distance that at least this many pixels have, at two pixels to the unit: a thin outline has more, and a few pixels
;; at the edges of letters are not a difference that anyone sees.
;; Two grounds are compared over more of them than a mark beside a row has.
(define pixels-seen 60)
(define pixels-of-a-ground 4000)
(define (difference a b [pixels pixels-seen])
  (define-values (wa ha as) (picture-pixels a))
  (define-values (wb hb bs) (picture-pixels b))
  (unless (and (= wa wb) (= ha hb)) (raise-arguments-error 'difference "two pictures of one size" "one" (list wa ha) "other" (list wb hb)))
  (define distances
    (for/list ([i (in-range 0 (bytes-length as) 4)]
               #:unless (for/and ([k 3]) (= (bytes-ref as (+ i k)) (bytes-ref bs (+ i k)))))
      (define (place of) (lab (bytes-ref of i) (bytes-ref of (+ i 1)) (bytes-ref of (+ i 2))))
      (sqrt (for/sum ([p (in-list (place as))] [q (in-list (place bs))]) (sqr (- p q))))))
  (if (< (length distances) pixels) 0 (list-ref (sort distances >) (sub1 pixels))))

(test-case "the measure: nothing for the same picture or for a few pixels, and what the colours are apart for a filled box"
  (define (drawn color [w 40])
    (define i (make-image 40 20 #:opaque? #t))
    (fill-rect! (image-gfx i) color 0 0 w 20)
    (image-picture i))
  (check-equal? (difference (drawn "#336699") (drawn "#336699")) 0)
  (check-equal? (difference (drawn "#000000" 1) (drawn "#FFFFFF" 1)) 0)
  (check-= (difference (drawn "#000000") (drawn "#FFFFFF")) 100 0.1))

;; ---- a control in a state ----------------------------------------------------------------------------

(define ((shown make [act void] #:refine [refine values]) theme)
  (define hl (make-headless (column #:padding 8 #:align 'stretch (make)) #:width 230 #:height 120 #:scale 2 #:theme (refine theme)))
  (headless-frame! hl)
  (act hl)
  (headless-frame! hl)
  (headless-picture hl))
(define ((over x y) hl) (headless-move! hl x y))
(define ((held x y) hl) (headless-move! hl x y) (headless-down! hl x y))
(define ((clicked x y) hl) (headless-move! hl x y) (headless-down! hl x y) (headless-up! hl x y) (headless-move! hl 225 115))
(define (opened hl) (headless-key! hl 'tab) (headless-key! hl #\space) (headless-frame! hl))
(define (opened-below hl) (opened hl) (headless-key! hl 'down))
(define (tabbed hl) (headless-key! hl 'tab))

(define names '("Documents" "Pictures" "Projects"))
(define ((a-list selected)) (list-view #:source (list-source names) #:selected selected #:name "Folders" #:grow 1))
(define ((a-tree selected)) (tree names (lambda (_) '()) #:leaf? (lambda (_) #t) #:selected selected #:name "Folders" #:grow 1))
(define (strip) (tabs (for/list ([n (in-list '("Library" "Outline"))]) (tab n (lambda () (text ""))))))
(define ((a-button class [enabled? #t])) (row (button "Open file" #:style-class class #:enabled? enabled?)))
(define ((a-toggle class on?)) (row (button "Open file" #:style-class class #:toggle? #t #:checked? on?)))
(define ((an-icon [enabled? #t])) (row (icon-button 'save #:name "Save" #:enabled? enabled?)))
(define ((a-choice [enabled? #t])) (row (choice names #:selection 0 #:enabled? enabled? #:name "Folder")))
(define ((a-box checked?)) (checkbox "Wrap lines" #:checked? checked?))
;; cells of a grid, as of a grid in a view described as data, which is the same element
(define goods '(("Tea" "30") ("Coffee" "45")))
(define ((a-grid selection))
  (data-grid #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 2) #:cell (lambda (r c) (list-ref (list-ref goods r) c)))
             #:selection selection #:cell-bar? #f #:name "Goods" #:grow 1))
;; and of a table in a text, where whole cells are selected from one into another
(define table-shown #f)
(define (a-table)
  (define empty-text (text-document "" #:extensions (list (rich-text-extension))))
  (define-values (change _selection) (insert-table (state-rich-text empty-text) 0 (table-text goods)))
  (set! table-shown (text-view (apply-transaction empty-text (rich-text-transaction empty-text change)) #:name "Letter" #:grow 1))
  table-shown)
(define (first-row-selected _hl)
  (define cells (text-table-row-cells (first (text-table-rows (text-table-at (state-rich-text (text-view-document table-shown)) 0)))))
  (text-view-select! table-shown (text-table-cell-from (first cells)) (text-table-cell-to (second cells))))
;; a quiet button in a label's colour looks just like a label
(define (as-label theme) (theme-refine theme 'button (element-style [#:class subtle foreground 'text])))

;; What has to differ, and by how much. What stays on the screen has to be told apart at a glance. What answers the pointer
;; is looked at while it changes, so less is enough. The pointer over a row that is selected already says nothing new and
;; is not here.
(define at-a-glance 10)
(define under-the-pointer 2.5)
(define pairs
  (append
   (for*/list ([class (in-list '(#f subtle accent))]
               [p (in-list (list (list "pointer over" (over 30 20) void under-the-pointer) (list "pressed" (held 30 20) (over 30 20) under-the-pointer)
                                 (list "focus" tabbed void at-a-glance)))])
     (list (format "button ~a: ~a" (or class "standard") (first p))
           (shown (a-button class) (second p)) (shown (a-button class) (third p)) (fourth p)))
   (for/list ([class (in-list '(#f subtle accent))])
     (list (format "button ~a: disabled" (or class "standard")) (shown (a-button class #f)) (shown (a-button class)) at-a-glance))
   (list
    (list "a quiet button and a label" (shown (a-button 'subtle)) (shown (a-button 'subtle) #:refine as-label) at-a-glance)
    (list "a standard button and a quiet one" (shown (a-button #f)) (shown (a-button 'subtle)) at-a-glance)
    (list "icon button: pointer over" (shown (an-icon) (over 20 20)) (shown (an-icon)) under-the-pointer)
    (list "icon button: pressed" (shown (an-icon) (held 20 20)) (shown (an-icon) (over 20 20)) under-the-pointer)
    (list "icon button: disabled" (shown (an-icon #f)) (shown (an-icon)) at-a-glance)
    (list "choice: pointer over" (shown (a-choice) (over 30 20)) (shown (a-choice)) under-the-pointer)
    (list "choice: disabled" (shown (a-choice #f)) (shown (a-choice)) at-a-glance)
    (list "toggle button: on" (shown (a-toggle #f #t)) (shown (a-toggle #f #f)) at-a-glance)
    (list "quiet toggle button: on" (shown (a-toggle 'subtle #t)) (shown (a-toggle 'subtle #f)) at-a-glance)
    (list "an open choice: another row marked" (shown (a-choice) opened-below) (shown (a-choice) opened) under-the-pointer pixels-of-a-ground)
    (list "check box: checked" (shown (a-box #t)) (shown (a-box #f)) at-a-glance)
    (list "grid: a selected cell" (shown (a-grid (cell-selection 1 1))) (shown (a-grid #f)) at-a-glance)
    (list "grid: selected cells" (shown (a-grid (grid-selection 0 0 1 1))) (shown (a-grid (cell-selection 0 0))) at-a-glance pixels-of-a-ground)
    (list "table in a text: selected cells" (shown a-table first-row-selected) (shown a-table) at-a-glance)
    (list "tab: selected" (shown strip (clicked 110 22)) (shown strip) at-a-glance)
    (list "tab: pointer over" (shown strip (over 110 22)) (shown strip) under-the-pointer))
   (for*/list ([kind (in-list (list (cons "list" a-list) (cons "tree" a-tree)))]
               [p (in-list (list (list "selected" "Documents" void #f void at-a-glance)
                                 (list "selected, and under the pointer" "Documents" void #f (over 60 22) at-a-glance pixels-of-a-ground)
                                 (list "pointer over" #f (over 60 22) #f void under-the-pointer)
                                 (list "selected with the focus" "Documents" tabbed "Documents" void at-a-glance)))])
     (list (format "~a row: ~a" (car kind) (first p))
           (shown ((cdr kind) (second p)) (third p)) (shown ((cdr kind) (fourth p)) (fifth p)) (sixth p)
           (if (null? (drop p 6)) pixels-seen (seventh p))))))

(define themes
  (append
   (for*/list ([os (in-list '(macos windows linux))] [scheme (in-list '(light dark high-contrast high-contrast-light))])
     (cons (format "~a on ~a" scheme os) (fluent-theme #:scheme scheme #:os os)))
   ;; other accents, a grey one among them (#421)
   (for*/list ([scheme (in-list '(light dark))]
               [accent (in-list '("#8C8C8C" "#FFC600" "#FF5257" "#62BA46" "#A550A7"))])
     (cons (format "~a with ~a" scheme accent) (system-theme (make-system-look #:scheme scheme #:accent accent))))
   (for*/list ([f (in-list (remq rally-family theme-families))] [scheme (in-list '(light dark))])
     (cons (format "~a, ~a" (theme-family-name f) scheme) (fluent-theme #:scheme scheme #:family f)))))

(test-case "a tab strip has no scroll bar at its end"
  (define-values (w h pixels) (picture-pixels ((shown strip) light-theme)))
  ;; down the last pixels of the strip, above its line
  (check-equal? (length (remove-duplicates (for*/list ([x (in-range (- w 34) (- w 18))] [y (in-range 20 50)]) (define at (* 4 (+ x (* w y)))) (subbytes pixels at (+ at 3))))) 1))

;; every pair of a theme that is too alike, with how far apart it is, so that a failure names them all
(for ([t (in-list themes)])
  (test-case (format "states differ: ~a" (car t))
    (check-equal? (for*/list ([p (in-list pairs)]
                              [apart (in-value (difference ((second p) (cdr t)) ((third p) (cdr t)) (if (null? (drop p 4)) pixels-seen (fifth p))))]
                              #:when (< apart (fourth p)))
                    (list (first p) (/ (round (* 10.0 apart)) 10) 'needs (fourth p)))
                  '())))
