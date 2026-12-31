#lang racket/base
;; A theme draws one part of a control (rally #356), headless: each built-in part that is a shape is given a drawer, whose
;; colour is looked for in the picture; what a drawer is handed; what a theme refuses; and a backdrop from a theme.
(require rackunit racket/list racket/string syntax/macro-testing "pixels.rkt"
         "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/drawing/theme.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/dock-layout.rkt" "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/action.rkt"
         "../rally/private/paint-kit/base.rkt" "../rally/private/controls/simple.rkt" "../rally/private/controls/toolbar.rkt"
         "../rally/private/elements/slider.rkt" "../rally/private/elements/progress.rkt" "../rally/private/elements/stepper.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/split-pane.rkt" "../rally/private/elements/tab-strip.rkt"
         "../rally/private/elements/menu-strip.rkt" "../rally/private/elements/dock.rkt" "../rally/private/elements/dialog.rkt"
         "../rally/private/theme/default.rkt" (only-in "../rally/private/mechanisms/page-layout.rkt" page-setup) (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless))

(define (mark! g x y w h look) (fill-rect! g "#FF00FF" x y w h))
;; How many pixels of the picture are the drawer's colour.
(define (marked hl)
  (define p (window-picture hl))
  (define-values (w h) (values (image-width p) (image-height p)))
  (define bs (make-bytes (* 4 w h)))
  (get-argb-pixels p 0 0 w h bs)
  (for/sum ([i (in-range 0 (bytes-length bs) 4)])
    (if (equal? (subbytes bs i (+ i 4)) (bytes 255 255 0 255)) 1 0)))
(define (keyboard! hl el)
  (headless-key! hl 'f24)                 ; so that the ring shows: the person uses the keyboard
  (root-focus! (headless-root hl) el)
  (headless-frame! hl))

(define rows (list-source '("one" "two" "three") #:label values))
(define cells
  (grid-source #:rows (lambda () 40) #:columns (lambda () 3) #:cell (lambda (r c) (format "~a:~a" r c))
               #:cell-kind (lambda (r c) (case r [(0) 'header] [(1) 'section] [else (if (= c 0) 'row-header 'plain)]))))
(define (tall) (column #:height 900))
(define tabs (dock-layout (dock-tabs '(a b))))

;; style, part, a thunk for the element, and what is done to the window before it is looked at
(define (nothing hl el) (void))
(define (over x y) (lambda (hl el) (headless-move! hl x y)))
(define (edit! hl el) (root-focus! (headless-root hl) el) (grid-view-select! el '(cell 2 1)) (grid-view-begin-edit! el))
(define (tab-bounds el id) (element-absolute-bounds (dock-tab-element el id)))
(define (over-second-tab hl el) (define b (tab-bounds el 'b)) (headless-move! hl (+ (rect-x b) 14) (+ (rect-y b) 12)))
(define (over-close hl el) (define b (tab-bounds el 'a)) (headless-move! hl (- (rect-right b) 14) (+ (rect-y b) (/ (rect-h b) 2))))
(define (select-text hl el) (keyboard! hl el) (text-field-select-all! el))
(define parts
  (list
   (list 'slider 'track (lambda () (slider #:value 40)) nothing)
   (list 'slider 'fill (lambda () (slider #:value 40)) nothing)
   (list 'slider 'thumb (lambda () (slider #:value 40)) nothing)
   (list 'slider 'focus-ring (lambda () (slider #:value 40)) keyboard!)
   (list 'progress 'track (lambda () (progress #:value 1/2)) nothing)
   (list 'progress 'fill (lambda () (progress #:value 1/2)) nothing)
   (list 'checkbox 'box (lambda () (checkbox "Keep")) nothing)
   (list 'checkbox 'mark (lambda () (checkbox "Keep" #:checked? #t)) nothing)
   (list 'switch 'box (lambda () (switch "Dark")) nothing)
   (list 'switch 'mark (lambda () (switch "Dark")) nothing)
   (list 'button 'focus-ring (lambda () (button "Save")) keyboard!)
   (list 'stepper 'half (lambda () (stepper)) nothing)
   (list 'stepper 'disabled (lambda () (stepper #:up? #f)) nothing)
   (list 'stepper 'over (lambda () (stepper)) (over 6 4))
   (list 'stepper 'held (lambda () (stepper)) (lambda (hl el) (headless-move! hl 6 4) (headless-down! hl 6 4)))
   (list 'text-field 'selection (lambda () (text-field "some text")) select-text)
   (list 'text-field 'focus-ring (lambda () (text-field "some text")) keyboard!)
   (list 'list-view 'selected (lambda () (list-view #:source rows #:selected "one")) nothing)
   (list 'list-view 'indicator (lambda () (list-view #:source rows #:selected "one")) nothing)
   (list 'list-view 'hover (lambda () (list-view #:source rows)) (over 20 12))
   (list 'list-view 'selected-hover (lambda () (list-view #:source rows #:selected "one")) (over 20 12))
   (list 'list-view 'scroll-bar (lambda () (list-view #:source (list-source (for/list ([i 60]) (format "~a" i)) #:label values))) nothing)
   (list 'grid-view 'gridline (lambda () (grid-view #:source cells)) nothing)
   (list 'grid-view 'heading (lambda () (grid-view #:source cells)) nothing)
   (list 'grid-view 'heading-selected (lambda () (grid-view #:source cells)) (lambda (hl el) (grid-view-select! el '(cell 2 1))))
   (list 'grid-view 'header (lambda () (grid-view #:source cells)) nothing)
   (list 'grid-view 'row-header (lambda () (grid-view #:source cells)) nothing)
   (list 'grid-view 'section (lambda () (grid-view #:source cells)) nothing)
   (list 'grid-view 'selected (lambda () (grid-view #:source cells)) (lambda (hl el) (grid-view-select! el '(row 2))))
   (list 'grid-view 'active (lambda () (grid-view #:source cells)) (lambda (hl el) (grid-view-select! el '(cell 2 1))))
   (list 'grid-view 'editor (lambda () (grid-view #:source cells #:on-edit void)) edit!)
   (list 'grid-view 'editor-selection (lambda () (grid-view #:source cells #:on-edit void))
         (lambda (hl el) (edit! hl el) (headless-key! hl 'home) (headless-key! hl 'end #:mods '(shift))))
   (list 'grid-view 'scroll-bar (lambda () (grid-view #:source cells)) nothing)
   (list 'scroll-area 'scroll-bar (lambda () (scroll-area (tall))) nothing)
   (list 'split-divider 'focus-ring (lambda () (split-pane (column) (column) #:position 100)) keyboard!)
   (list 'toolbar 'band (lambda () (toolbar (button "Save"))) nothing)
   (list 'strip-tab 'selected (lambda () (two-tabs)) nothing)
   (list 'strip-tab 'hover (lambda () (two-tabs)) (lambda (hl el) (hover-tab! hl el 'b 20)))
   (list 'strip-tab 'close-hover (lambda () (two-tabs)) (lambda (hl el) (hover-tab! hl el 'a #f)))
   (list 'tab-strip 'indicator (lambda () (two-tabs)) nothing)
   (list 'dock-tab 'selected (lambda () (dock #:layout tabs #:tab (lambda (id) (dock-tab "A pane")) #:pane (lambda (id) (column)))) nothing)
   (list 'dock-tab 'indicator (lambda () (dock #:layout tabs #:tab (lambda (id) (dock-tab "A pane")) #:pane (lambda (id) (column)))) nothing)
   (list 'dock-tab 'hover (lambda () (dock #:layout (dock-layout (dock-tabs '(a b))) #:tab (lambda (id) (dock-tab "A pane")) #:pane (lambda (id) (column)))) over-second-tab)
   (list 'dock-tab 'close-hover (lambda () (dock #:layout tabs #:tab (lambda (id) (dock-tab "A pane")) #:pane (lambda (id) (column)))) over-close)
   (list 'text-view 'selection (lambda () (text-view (text-document "some text"))) (lambda (hl el) (text-view-select! el 0 4)))
   (list 'text-view 'scroll-bar (lambda () (text-view (text-document (string-append* (for/list ([i 90]) "line\n"))))) nothing)
   (list 'text-view 'page (lambda () (text-view (text-document "some text") #:pages (page-setup #:paper '(200 . 150) #:margins 20))) nothing)
   (list 'text-view 'desk (lambda () (text-view (text-document "some text") #:pages (page-setup #:paper '(200 . 150) #:margins 20))) nothing)
   (list 'menu-strip 'open (lambda () (menu-bar-frame (column) #:bar (menu-bar (bar-menu "File" (menu-command "New" void))) #:os 'unix)) (lambda (hl el) (headless-click! hl 15 12)))
   (list 'menu-strip 'hover (lambda () (menu-bar-frame (column) #:bar (menu-bar (bar-menu "File")) #:os 'unix)) (over 15 12))
   (list 'dialog-layer 'scrim (lambda () (dialog #:title "New" #:open? #t)) nothing)
   (list 'dialog-layer 'box (lambda () (dialog #:title "New" #:open? #t)) nothing)))

(define (two-tabs) (tab-strip #:tabs (list (tab-item 'a "A") (tab-item 'b "B")) #:value 'a #:on-close void))
;; from: how far from the tab's start, or #f for its button
(define (hover-tab! hl el id from)
  (define b (element-absolute-bounds (tab-strip-tab el id)))
  (headless-move! hl (if from (+ (rect-x b) from) (- (rect-right b) 14)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (shown theme make prepare)
  (define el (make))
  (define hl (make-headless el #:width 300 #:height 200 #:theme theme))
  (headless-frame! hl)
  (prepare hl el)
  (headless-frame! hl)
  hl)

(test-case "a theme's drawer draws each part that is a shape, and nothing else uses its colour"
  (for ([p (in-list parts)])
    (define-values (style part make prepare) (apply values p))
    (define theme (theme-refine light-theme style (list (style-rule #:part part 'draw mark!))))
    (check-true (> (marked (shown theme make prepare)) 0) (format "~a ~a" style part))
    (check-equal? (marked (shown light-theme make prepare)) 0 (format "~a ~a, drawn by the control" style part))))

(test-case "a radio group's buttons are drawn in the style 'radio-button"
  (for ([part '(box mark)])
    (define theme (theme-refine light-theme 'radio-button (list (style-rule #:part part 'draw mark!))))
    (check-true (> (marked (shown theme (lambda () (radio-group '("Small" "Large"))) nothing)) 0) (symbol->string part))))

(test-case "a drawer gets the part's rectangle and its look, for the states that its rules name"
  (define calls '())
  (define (note! g x y w h look) (set! calls (cons (list w h (look-ref look 'foreground)) calls)))
  (define theme
    (theme-refine light-theme 'slider (element-style #:for slider [#:part thumb draw note! control-height 20 foreground "#112233"])))
  (void (shown theme (lambda () (slider #:value 40)) nothing))
  (check-equal? (remove-duplicates calls) '((20 20 "#112233")))
  (define only-checked (theme-refine light-theme 'checkbox (element-style #:for checkbox [#:part box #:states (checked) draw mark!])))
  (check-equal? (marked (shown only-checked (lambda () (checkbox "Keep")) nothing)) 0)
  (check-true (> (marked (shown only-checked (lambda () (checkbox "Keep" #:checked? #t)) nothing)) 0)))

(test-case "#f is the control's own drawing"
  (define theme (theme-refine (theme-refine light-theme 'slider (element-style #:for slider [#:part thumb draw mark!]))
                              'slider (element-style #:for slider [#:part thumb draw #f])))
  (check-equal? (marked (shown theme (lambda () (slider #:value 40)) nothing)) 0))

(test-case "a backdrop from a theme draws under a whole control"
  (define (behind! el g w h) (fill-rect! g "#FF00FF" 0 0 w h))
  (define theme (theme-refine light-theme 'button (element-style [background #f border #f backdrop behind!])))
  (check-true (> (marked (shown theme (lambda () (button "Save")) nothing)) 0)))

(test-case "what is no drawer is refused, and draw belongs to a part"
  (define (refine . rule) (lambda () (theme-refine light-theme 'slider (list (apply style-rule rule)))))
  (check-exn #rx"draw is not a procedure of 6" (lambda () (theme-refine light-theme 'slider (list (style-rule #:part 'thumb 'draw 'diamond)))))
  (check-exn #rx"draw is not a procedure of 6" (lambda () (theme-refine light-theme 'slider (list (style-rule #:part 'thumb 'draw (lambda (g) (void)))))))
  (check-exn #rx"backdrop is not a procedure of 4" (refine 'backdrop (lambda (g) g)))
  (define-syntax-rule (refuses rx form) (check-exn rx (lambda () (convert-compile-time-error form))))
  (refuses #rx"unknown style property" (element-style [draw mark!]))
  (refuses #rx"unknown style property" (element-style [#:part focus-ring backdrop mark!])))

(test-case "themes are the same when their drawers are"
  (define (with d) (theme-refine light-theme 'slider (element-style #:for slider [#:part thumb draw d])))
  (check-true (same-theme? (with mark!) (with mark!)))
  (check-false (same-theme? (with mark!) (with (lambda (g x y w h look) (void))))))
