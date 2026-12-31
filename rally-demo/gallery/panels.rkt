#lang racket/base
;; The gallery's pages of arrangement: the layout panels, and the dock.
(require racket/contract/base racket/list
         "page.rkt" "../../rally/main.rkt" "../../rally/dock.rkt" (only-in "../../rally/test.rkt" element-theme headless-down! headless-frame! headless-key! headless-move! headless-root headless-up! root-focus! root-focused)
         (only-in "../../rally/transfer.rkt" drag drag-data drag-data-value drop-event-data drop-event-y drop-target) (only-in "../../rally/private/elements/dock.rkt" dock-more-buttons) "../../rally/draw.rkt" "../../rally/element.rkt")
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
                  #:key 'note #:wrap? #t)))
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

;; ---- cards that go from one list into the other (rally #1015) ----------------------------------------

;; A card is an element, and a move takes it as it is: what was typed into it, what is ticked and the focus go with it,
;; since move-child! puts the same element into the other list. Nothing here keeps a card's state anywhere else.
(define (card-box el g w h)
  (define t (element-theme el))
  (fill-rounded-rect! g (theme-color t 'control-hover) 1 1 (- w 2) (- h 2) 6))
(define (list-box el g w h)
  (define t (element-theme el))
  (define over? (has-state? el 'drop-target))
  (fill-rounded-rect! g (theme-color t 'surface) 1 1 (- w 2) (- h 2) 6)
  (stroke-rounded-rect! g (theme-color t (if over? 'accent 'stroke)) (if over? 2 1) 1 1 (- w 2) (- h 2) 6))

;; Where in list a card dropped at y, in the list's coordinates, goes: after the cards whose middle is above it. The card
;; itself is not counted, which is how move-child! counts.
(define (place-at list card y)
  (for/sum ([c (in-list (element-children list))] #:unless (eq? c card))
    (define b (element-bounds c))
    (if (< (+ (rect-y b) (/ (rect-h b) 2)) y) 1 0)))

(define (cards-view)
  (define status (signal "Drag a card by its title, or press its button."))
  (define (tell! card list) (signal-set! status (format "~a is in ~a" (property card 'name) (property list 'name))))
  (define (card-of e) (let ([v (drag-data-value (drop-event-data e))]) (and (element? v) (memq (element-parent v) (list to-do done)) v)))
  (define (card-list key name)
    (define el
      (column #:key key #:name name #:role 'group #:grow 1 #:gap 6 #:padding 8 #:backdrop list-box
              #:drop (drop-target #:over (lambda (e) (and (card-of e) 'move))
                                  #:on-drop (lambda (e action)
                                              (define card (card-of e))
                                              (move-child! card el (place-at el card (drop-event-y e)))
                                              (tell! card el)))))
    el)
  (define to-do (card-list 'to-do "To do")) (define done (card-list 'done "Done"))
  (define (other list) (if (eq? list to-do) done to-do))
  (define (card n title)
    (define el
      (column #:key (list 'card n) #:name title #:role 'group #:gap 4 #:padding 8 #:backdrop card-box
              #:drag (lambda (x y) (drag (drag-data #:text title #:value el) #:actions '(move)))
              (text title #:key (list 'title n) #:style-class 'heading)
              (row #:gap 8 #:align 'center
                   (text-field #:key (list 'note n) #:name (string-append "A note on " title) #:placeholder "A note" #:grow 1)
                   (checkbox "Urgent" #:key (list 'urgent n))
                   (button "Across" #:key (list 'across n) #:name (string-append "Move " title " to the other list")
                           #:action (lambda ()
                                      (define to (other (element-parent el)))
                                      (move-child! el to)
                                      (tell! el to))))))
    el)
  (for ([title (in-list '("Water the plants" "Answer Ada" "Book the train"))] [n (in-naturals)])
    (append-child! to-do (card n title)))
  (append-child! done (card 3 "Buy bread"))
  (column #:gap 8 #:padding 4 #:grow 1
          (row #:gap 24 #:grow 1
               (column #:gap 6 #:grow 1 (text "To do" #:style-class 'heading) to-do)
               (column #:gap 6 #:grow 1 (text "Done" #:style-class 'heading) done))
          (text status #:key 'status)))

(define (titles-in el key) (for/list ([c (in-list (element-children (part el key)))]) (property c 'name)))
;; Presses on a card's title, moves, and lets go so far down the list with that key.
(define (drag-card! hl el n key down)
  (define b (element-absolute-bounds (part el key)))
  (drag! hl (part el (list 'title n)) (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (* down (rect-h b)))))

(define cards
  (page 'cards "Cards between lists" #:icon 'copy
        #:about "Two lists whose cards are dragged across, or sent across by a button. A card is moved as it is: its note, its tick and the focus stay."
        #:view cards-view
        #:exercise (exercise "Send a card across and back"
                             (lambda (el r)
                               (define card (part el '(card 0)))
                               (lambda (i) (move-child! card (part el (if (even? i) 'done 'to-do))))))
        #:checks
        (list
         (check "a card dragged into the other list is the card it was, with what was typed into it"
                (lambda (hl el)
                  (define card (part el '(card 1))) (define note (part el '(note 1)))
                  (focus-on! hl note) (type! hl "by Friday")
                  (click! hl (part el '(urgent 1)))
                  (drag-card! hl el 1 'done 9/10)
                  (expect "to do" (titles-in el 'to-do) '("Water the plants" "Book the train"))
                  (expect "done" (titles-in el 'done) '("Buy bread" "Answer Ada"))
                  (expect "the same card" (part el '(card 1)) card)
                  (expect "its note" (text-field-value note) "by Friday")
                  (expect "its tick" (property (part el '(urgent 1)) 'checked?) #t)
                  (expect "said" (said el 'status) "Answer Ada is in Done")))
         (check "a card lands where it is dropped, in its own list too"
                (lambda (hl el)
                  (drag-card! hl el 2 'to-do 1/50)
                  (expect "first" (titles-in el 'to-do) '("Book the train" "Water the plants" "Answer Ada"))
                  (drag-card! hl el 3 'to-do 1/50)
                  (expect "before the others" (titles-in el 'to-do) '("Buy bread" "Book the train" "Water the plants" "Answer Ada"))
                  (expect "none left" (titles-in el 'done) '())))
         (check "sent across from the keyboard, the button keeps the focus"
                (lambda (hl el)
                  (define across (part el '(across 0)))
                  (focus-on! hl across)
                  (press! (headless-root hl) #\space) (headless-frame! hl)
                  (expect "done" (titles-in el 'done) '("Buy bread" "Water the plants"))
                  (expect "the focus" (root-focused (headless-root hl)) across)
                  (press! (headless-root hl) #\space) (headless-frame! hl)
                  (expect "back, at the end" (titles-in el 'to-do) '("Answer Ada" "Book the train" "Water the plants")))))))

;; ---- a split view (rally #1017) ------------------------------------------------------------------------

(define (split-view-page)
  (define sizes (signal (hash)))
  (define folders? (signal #t))
  (define status (signal "Drag a divider, double click it, or press Return on the first."))
  (define (pane-of heading . words) (column #:gap 6 #:padding 10 (text heading #:style-class 'heading) (apply column #:gap 4 (for/list ([w (in-list words)]) (text w #:wrap? #t)))))
  (column #:gap 8 #:grow 1
          (row #:gap 12 #:align 'center
               (checkbox "Show the folders" #:key 'show #:checked? folders? #:on-change (lambda (on?) (signal-set! folders? on?)))
               (button "Sizes as they were" #:key 'reset #:action (lambda () (signal-set! sizes (hash))))
               (text status #:key 'status))
          (split-view #:key 'three #:name "Mail" #:grow 1 #:value sizes
                      #:on-change (lambda (now) (signal-set! sizes now))
                      #:on-collapse (lambda (id collapsed?) (signal-set! folders? (not collapsed?)) (signal-set! status (if collapsed? "The folders collapsed" "The folders are back")))
                      (split-item #:key 'folders #:id 'folders #:name "Folders" #:size 180 #:min 120 #:max 300 #:collapsible? #t #:collapsed? (signal-map not folders?)
                                  (pane-of "Folders" "Dragged to less than half its minimum it collapses. Its divider stays, to bring it back."))
                      (split-item #:key 'letters #:id 'letters #:name "Letters" #:min 140
                                  (pane-of "Letters" "This pane and the next share what is left. A double click on the divider between them makes them equal."))
                      (split-item #:key 'letter #:id 'letter #:name "Letter" #:size (fr 2) #:min 160
                                  (pane-of "Letter" "A divider moves the panes beside it, and pushes the next one once those have their minimum.")))))

(define split-views
  (page 'split-view "Split view" #:icon 'more-horizontal
        #:about "Panes with dividers to drag: minimums that push, a side that collapses, and sizes that a program can store."
        #:view split-view-page
        #:exercise (exercise "Move the second divider sixteen points"
                             (lambda (el r)
                               (root-focus! r (cadr (split-view-dividers (part el 'three))))
                               (lambda (i) (press! r (if (< (modulo i 8) 4) 'right 'left)))))
        #:checks
        (let ()
          (define (points el id) (split-view-points (part el 'three) id))
          (define (at el i) (middle (list-ref (split-view-dividers (part el 'three)) i)))
          (define (pull! hl el i by) (define-values (x y) (at el i)) (headless-move! hl x y) (headless-down! hl x y) (headless-move! hl (+ x by) y) (headless-up! hl (+ x by) y) (headless-frame! hl))
          (list
           (check "a divider moves the two panes beside it"
                  (lambda (hl el)
                    (define-values (letters letter) (values (points el 'letters) (points el 'letter)))
                    (pull! hl el 1 30)
                    (expect "folders" (points el 'folders) 180)
                    (expect "letters" (points el 'letters) (+ letters 30))
                    (expect "letter" (points el 'letter) (- letter 30))))
           (check "the side collapses when it is dragged small, and comes back at the size it had"
                  (lambda (hl el)
                    (pull! hl el 0 -140)
                    (expect "gone" (points el 'folders) 0)
                    (expect "said" (said el 'status) "The folders collapsed")
                    (click! hl (part el 'show)) (headless-frame! hl)
                    (expect "back" (points el 'folders) 180)
                    (focus-on! hl (car (split-view-dividers (part el 'three)))) (headless-key! hl 'enter) (headless-frame! hl)
                    (expect "by Return" (points el 'folders) 0)))
           (check "a double click makes two panes equal, or gives a side its size"
                  (lambda (hl el)
                    (define (twice! i) (define-values (x y) (at el i)) (for ([n '(1 2)]) (headless-down! hl x y #:clicks n) (headless-up! hl x y)) (headless-frame! hl))
                    (twice! 1)
                    (expect "equal" (near? (points el 'letters) (points el 'letter)) #t)
                    (pull! hl el 0 40) (expect "wider" (points el 'folders) 220)
                    (twice! 0) (expect "as declared" (points el 'folders) 180)))))))

;; ---- tabs that a person closes and puts in order (rally #1016) -----------------------------------------

(define (tabs-page)
  (define count (signal 4))
  (define (letter n) (tab n (format "Letter ~a" n) (lambda () (column #:padding 10 #:gap 6 (text (format "This is letter ~a." n)) (text-field "" #:key (list 'field n) #:name (format "Letter ~a" n) #:placeholder "Kept while the tab is open")))
                          #:icon 'document #:edited? (= n 2) #:closable? (> n 1) #:tooltip (format "~~/Letters/~a.txt" n)))
  (define open (signal (map letter '(1 2 3 4))))
  (define current (signal 1))
  (define status (signal "Drag a tab, close one, or open more than fit."))
  (define (close! id)
    (define now (signal-peek open))
    (define at (index-where now (lambda (t) (equal? (tab-id t) id))))
    (define left (remove (list-ref now at) now))
    (signal-set! open left)
    (when (equal? id (signal-peek current)) (signal-set! current (tab-id (list-ref left (max 0 (sub1 at))))))
    (signal-set! status (format "Closed letter ~a" id)))
  (define (order! ids)
    (signal-update! open (lambda (ts) (for/list ([id (in-list ids)]) (findf (lambda (t) (equal? (tab-id t) id)) ts))))
    (signal-set! status "Put in another order"))
  (define (add!)
    (signal-update! count add1)
    (define n (signal-peek count))
    (signal-update! open (lambda (ts) (append ts (list (letter n)))))
    (signal-set! current n))
  (column #:gap 8 #:grow 1
          (row #:gap 12 #:align 'center
               (button "Open a letter" #:key 'add #:action add!)
               (button "Open ten" #:key 'ten #:action (lambda () (for ([_ 10]) (add!))))
               (text status #:key 'status))
          (tabs open #:key 'letters #:name "Letters" #:value current #:on-change (lambda (id) (signal-set! current id)) #:grow 1
                #:on-close close! #:on-reorder order!)
          (text "At the side, and scrolled in place of a menu" #:style-class 'heading)
          (row #:gap 12 #:height 130
               (tabs #:key 'side #:name "Settings" #:placement 'start #:grow 1
                     (list (tab 'look "Look" (column #:padding 10 (text "Colours and sizes"))) (tab 'keys "Keys" (column #:padding 10 (text "Shortcuts"))) (tab 'files "Files" (column #:padding 10 (text "Where they are")))))
               (tabs #:key 'scrolled #:name "Months" #:overflow 'scroll #:grow 1 #:value 'September
                     (for/list ([m (in-list '(January February March April May June July August September October November December))])
                       (tab m (symbol->string m) (lambda () (column #:padding 10 (text (symbol->string m))))))))))

(define tabbed
  (page 'tabs "Tabs" #:icon 'document
        #:about "Tabs to close, to drag into another order and to have more of than fit, over pages that keep what is typed."
        #:view tabs-page
        #:exercise (exercise "Go to the next tab"
                             (lambda (el r)
                               (root-focus! r (tabs-strip (part el 'letters)))
                               (lambda (i) (press! r 'right))))
        #:checks
        (let ()
          (define (strip el) (tabs-strip (part el 'letters)))
          (define (now el) (tabs-value (part el 'letters)))
          (list
           (check "a click shows a page, which keeps what was typed"
                  (lambda (hl el)
                    (focus-on! hl (part el '(field 1))) (type! hl "Dear all")
                    (click! hl (tab-strip-tab (strip el) 3))
                    (expect "shown" (now el) 3)
                    (click! hl (tab-strip-tab (strip el) 1))
                    (expect "the text" (text-field-value (part el '(field 1))) "Dear all")))
           (check "Delete closes a tab, and one that can't be closed stays"
                  (lambda (hl el)
                    (click! hl (tab-strip-tab (strip el) 2)) (headless-key! hl 'delete) (headless-frame! hl)
                    (expect "said" (said el 'status) "Closed letter 2")
                    (expect "the one before it" (now el) 1)
                    (headless-key! hl 'delete) (headless-frame! hl)
                    (expect "still there" (and (tab-strip-tab (strip el) 1) #t) #t)))
           (check "a tab is dragged, or moved by Control, Shift and an arrow"
                  (lambda (hl el)
                    (define (at id) (rect-x (element-absolute-bounds (tab-strip-tab (strip el) id))))
                    (define-values (x y) (middle (tab-strip-tab (strip el) 4)))
                    (drag! hl (tab-strip-tab (strip el) 1) (+ x 20) y)
                    (expect "last" (> (at 1) (at 4)) #t)
                    (headless-key! hl 'left #:mods '(control shift)) (headless-frame! hl)
                    (expect "one back" (< (at 1) (at 4)) #t)))
           (check "tabs that have no room are in a menu, never the chosen one"
                  (lambda (hl el)
                    (expect "room for all" (tab-strip-more-button (strip el)) #f)
                    (click! hl (part el 'ten)) (headless-frame! hl)
                    (expect "a menu" (and (tab-strip-more-button (strip el)) #t) #t)
                    (expect "the last shows" (and (tab-strip-tab (strip el) 14) #t) #t)))))))

(define panel-pages (list layout split-views tabbed docking cards))
