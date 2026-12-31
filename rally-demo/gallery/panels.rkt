#lang racket/base
;; The gallery's pages of arrangement: the layout panels, and the dock.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/dock.rkt" (only-in "../../rally/test.rkt" element-theme headless-down! headless-frame! headless-key! headless-move! headless-up! make-headless root-focus!) (only-in "../../rally/private/elements/dock.rkt" dock-more-buttons) "../../rally/draw.rkt" "../../rally/element.rkt")
(provide (contract-out [panel-pages (listof page?)]))

;; ---- layout -----------------------------------------------------------------------------------------

;; A box to see a panel's work by. Its colour is the theme's.
(define (tile label #:key [key #f] #:role [role 'control-hover] #:grow [grow 0] #:grid-row [r 0] #:grid-column [c 0] #:column-span [span 1])
  (column #:key key #:grow grow #:grid-row r #:grid-column c #:column-span span #:padding 8 #:min-height 34
          #:backdrop (lambda (el g w h) (fill-rounded-rect! g (theme-color (element-theme el) role) 1 1 (- w 2) (- h 2) 4))
          (text label)))

(define (layout-view)
  (define shares
    (column #:gap 8 #:padding 8
            (text "A row: one takes a third of what is left, one two thirds" #:style-class 'heading)
            (row #:gap 4 (tile "Own width") (tile "Grows by 1" #:key 'one #:grow 1) (tile "Grows by 2" #:key 'two #:grow 2))
            (text "A grid: tracks by content, in shares, and a cell over two" #:style-class 'heading)
            (grid #:columns (list auto (fr 1) (fr 2)) #:rows (list auto auto) #:column-gap 4 #:row-gap 4
                  (tile "By content" #:key 'auto) (tile "1 share" #:key 'fr1 #:grid-column 1) (tile "2 shares" #:key 'fr2 #:grid-column 2)
                  (tile "Below" #:grid-row 1) (tile "Over both" #:key 'span #:grid-row 1 #:grid-column 1 #:column-span 2))
            (text "A label that wraps" #:style-class 'heading)
            (text "Drag the divider: this paragraph takes as many lines as the width left to it needs, and what is below it moves down."
                  #:key 'note #:wrap? #t)
            (text "One that grows, in a row too narrow for it" #:style-class 'heading)
            (column #:align 'start
                    (row #:gap 4 #:width 190 (tile "As wide as this")
                         (text "It is never narrower than its longest word, uncharacteristically" #:key 'grows #:wrap? #t #:grow 1)))))
  (define wide
    (scroll-area #:key 'scroll #:grow 1 #:scroll 'both
                 (apply column #:gap 4 #:padding 8
                         (for/list ([r (in-range 24)])
                           (apply row #:gap 4 (for/list ([c (in-range 8)]) (button (format "Row ~a, ~a" (add1 r) (add1 c)) #:key (list r c) #:width 110)))))))
  (split-pane #:key 'split #:name "Width of the left part" #:grow 1 #:position 380 #:min 200 #:max 600
              shares
              (column #:gap 8 #:padding 8
                      (text "Both ways, following the focus" #:style-class 'heading) wide)))

(define (w-of el key) (rect-w (element-bounds (part el key))))
(define (near? a b) (<= (abs (- a b)) 2))

(define layout
  (page 'layout "Layout" #:icon 'more-horizontal #:about "Rows, columns, grids, a divider to drag and an area that scrolls both ways."
        #:view layout-view
        #:exercise (exercise "Move the divider ten pixels"
                             (lambda (el r)
                               (root-focus! r (part el 'split))
                               (lambda (i) (press! r (if (< (modulo i 16) 8) 'right 'left)))))
        #:checks
        (list
         (check "a grid shares its room as asked"
                (lambda (hl el)
                  (expect "1 to 2" (near? (* 2 (w-of el 'fr1)) (w-of el 'fr2)) #t)
                  (expect "over both, with the gap" (near? (w-of el 'span) (+ 4 (w-of el 'fr1) (w-of el 'fr2))) #t)))
         (check "a row gives twice as much more to one that grows by 2"
                (lambda (hl el)
                  (define before (cons (w-of el 'one) (w-of el 'two)))
                  (focus-on! hl (part el 'split)) (for ([_ 9]) (headless-key! hl 'right))
                  (expect "1 to 2" (near? (* 2 (- (w-of el 'one) (car before))) (- (w-of el 'two) (cdr before))) #t)))
         (check "the divider is dragged, and stops at its limits"
                (lambda (hl el)
                  (define s (part el 'split)) (define b (element-absolute-bounds s))
                  (define x (+ (rect-x b) (split-pane-position s) 3)) (define y (+ (rect-y b) 100))
                  (headless-move! hl x y) (headless-down! hl x y) (headless-move! hl (+ x 50) y) (headless-frame! hl)
                  (expect "moved" (near? (split-pane-position s) 430) #t)
                  (headless-move! hl 2000 y) (headless-up! hl 2000 y) (headless-frame! hl)
                  (expect "its limit" (split-pane-position s) 600)))
         (check "a label that wraps takes more lines when it has less width"
                (lambda (hl el)
                  (define (tall) (rect-h (element-bounds (part el 'note))))
                  (define before (tall))
                  (focus-on! hl (part el 'split)) (for ([_ 18]) (headless-key! hl 'left))
                  (expect "taller" (> (tall) before) #t)))
         (check "a label that grows keeps its longest word beside what does not give way"
                (lambda (hl el)
                  (define word (text "uncharacteristically"))
                  (headless-frame! (make-headless (column #:align 'start word)))
                  (expect "wide enough" (>= (w-of el 'grows) (rect-w (element-bounds word))) #t)))
         (check "the focus scrolls to what is out of sight, both ways"
                (lambda (hl el)
                  (define a (part el 'scroll))
                  (focus-on! hl (part el '(20 7)))
                  (expect "down" (positive? (scroll-area-offset a)) #t)
                  (expect "sideways" (positive? (scroll-area-offset-x a)) #t))))))

;; ---- the dock ---------------------------------------------------------------------------------------

(define first-layout
  (dock-layout (dock-split 'horizontal (list (dock-tabs '(letter plan)) (dock-tabs '(notes))) '(2 1))
               (dock-side 'start (dock-tabs '(files)) #:size 150)
               (dock-side 'bottom (dock-tabs '(messages search)) #:size 110)))
;; More than a strip has room for, so that it gets a button with a menu of all its tabs.
(define chapters (for/list ([i (in-range 1 21)]) (string->symbol (format "chapter-~a" i))))
(define (with-chapters l)
  (for/fold ([l l]) ([id (in-list chapters)])
    (dock-insert l id (or (dock-first-group l 'center) '(center)))))     ; the centre has no group once all its tabs are closed
(define titles
  (for/fold ([h (hasheq 'letter "Letter" 'plan "Plan" 'notes "Notes" 'files "Files" 'messages "Messages" 'search "Search")])
            ([id (in-list chapters)] [i (in-naturals 1)])
    (hash-set h id (format "Chapter ~a" i))))
(define icons (hasheq 'letter 'document 'plan 'edit 'notes 'document 'files 'folder 'messages 'info 'search 'search))

(define (dock-view)
  (define now (signal first-layout))
  (define status (signal "Drag a tab to an edge, or a divider."))
  (define (told e)
    (cond [(dock-close-edit? e) (format "Closed ~a" (hash-ref titles (dock-close-edit-pane e)))]
          [(dock-select-edit? e) (format "Showed ~a" (hash-ref titles (dock-select-edit-pane e)))]
          [(dock-move-tab-edit? e) (format "Moved ~a" (hash-ref titles (dock-move-tab-edit-pane e)))]
          [(dock-split-edit? e) (format "Split off ~a" (hash-ref titles (dock-split-edit-pane e)))]
          [else "Changed a size"]))
  (column #:gap 6 #:grow 1
          (row #:gap 8 #:align 'center
               (button "Start again" #:key 'reset #:action (lambda () (with-transaction (signal-set! now first-layout) (signal-set! status "As it was"))))
               (button "Open 20 more" #:key 'more
                       #:action (lambda () (with-transaction (signal-update! now with-chapters)
                                                             (signal-set! status "The button at the end of the strip has them all."))))
               (text status #:key 'status))
          (dock #:key 'dock #:grow 1 #:layout now
                #:pane (lambda (id) (column #:padding 8 #:gap 6 (text (format "This is ~a." (hash-ref titles id)))
                                            (text-field "" #:key (list id 'field) #:name (hash-ref titles id) #:placeholder "Kept wherever the panel goes")))
                #:tab (lambda (id) (dock-tab (hash-ref titles id) #:icon (hash-ref icons id 'document)))
                #:on-edit (lambda (e) (with-transaction (signal-update! now (lambda (l) (dock-apply l e))) (signal-set! status (told e)))))))

(define (drag! hl el x y)
  (define-values (x0 y0) (middle el))
  (headless-move! hl x0 y0) (headless-down! hl x0 y0) (headless-move! hl (+ x0 8) y0) (headless-move! hl x y) (headless-up! hl x y) (headless-frame! hl))

(define docking
  (page 'dock "Dock" #:icon 'folder #:about "Panels in tabs, splits and at the sides, to arrange by dragging or from the keyboard."
        #:view dock-view
        #:exercise (exercise "Move the side panel's divider ten pixels"
                             (lambda (el r)
                               (root-focus! r (car (dock-dividers (part el 'dock))))
                               (lambda (i) (press! r (if (< (modulo i 16) 8) 'right 'left)))))
        #:checks
        (list
         (check "a click on a tab shows its panel"
                (lambda (hl el)
                  (define d (part el 'dock))
                  (expect "not made yet" (dock-pane-element d 'plan) #f)
                  (click! hl (dock-tab-element d 'plan))
                  (expect "shown" (and (dock-pane-element d 'plan) #t) #t)
                  (expect "said" (said el 'status) "Showed Plan")))
         (check "a tab dragged to an edge splits it, and its panel keeps what was typed"
                (lambda (hl el)
                  (define d (part el 'dock))
                  (define pane (dock-pane-element d 'letter))
                  (define field (part pane '(letter field)))
                  (focus-on! hl field) (type! hl "Dear all")
                  (define b (element-absolute-bounds (dock-pane-element d 'notes)))
                  (drag! hl (dock-tab-element d 'letter) (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (rect-h b) -6))
                  (expect "said" (said el 'status) "Split off Letter")
                  (expect "the same panel" (dock-pane-element d 'letter) pane)
                  (expect "the text" (text-field-value field) "Dear all")))
         (check "Control, Shift and an arrow move a tab, and Delete closes it"
                (lambda (hl el)
                  (define d (part el 'dock))
                  (focus-on! hl (dock-tab-element d 'letter))
                  (headless-key! hl 'right #:mods '(control shift))
                  (expect "moved" (said el 'status) "Moved Letter")
                  (headless-key! hl 'delete)
                  (expect "closed" (said el 'status) "Closed Letter")
                  (expect "gone" (dock-tab-element d 'letter) #f)
                  (click! hl (part el 'reset))
                  (expect "back" (and (dock-tab-element d 'letter) #t) #t)))
         (check "a divider gives one side what it takes from the other"
                (lambda (hl el)
                  (define d (part el 'dock))
                  (define (width id) (rect-w (element-bounds (dock-pane-element d id))))
                  (define before (+ (width 'files) (width 'letter) (width 'notes)))
                  (define files (width 'files))
                  (focus-on! hl (car (dock-dividers d))) (headless-key! hl 'right)
                  (expect "wider" (width 'files) (+ files 10))
                  (expect "the same in all" (near? (+ (width 'files) (width 'letter) (width 'notes)) before) #t)))
         (check "a strip with no room for its tabs has a button, whose menu shows any of them"
                (lambda (hl el)
                  (define d (part el 'dock))
                  (expect "room for all" (dock-more-buttons d) '())
                  (click! hl (part el 'more)) (headless-frame! hl)
                  (expect "one crowded strip" (length (dock-more-buttons d)) 1)
                  (click! hl (car (dock-more-buttons d))) (headless-frame! hl)
                  (headless-key! hl 'home) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "said" (said el 'status) "Showed Letter")))
         (check "a tab dragged to a side that has no panel makes that side"
                (lambda (hl el)
                  (define d (part el 'dock))
                  (define b (element-absolute-bounds d))
                  (drag! hl (dock-tab-element d 'letter) (+ (rect-x b) (rect-w b) -4) (+ (rect-y b) (/ (rect-h b) 2)))
                  (expect "said" (said el 'status) "Moved Letter")
                  (expect "on the end" (and (dock-pane-element d 'letter) #t) #t))))))

(define panel-pages (list layout docking))
