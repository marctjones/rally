#lang racket/base
;; The gallery's page of widgets that Rally has no name for, since a few of its parts make them: each with its code, under the
;; names other toolkits give it. To use one, copy the code.
(require racket/contract/base racket/list racket/string (only-in racket/draw make-font)
         "example.rkt" "page.rkt" "../../action.rkt" "../../element.rkt" "../../gfx.rkt" "../../item-source.rkt" "../../layout.rkt" "../../root.rkt" "../../semantics.rkt"
         "../../accessibility.rkt" "../../signal.rkt" "../../text-view-state.rkt" "../../theme.rkt"
         "../../controls/choice.rkt" "../../controls/icon-button.rkt" "../../controls/menu.rkt" "../../controls/simple.rkt" "../../controls/tabs.rkt" "../../controls/toolbar.rkt"
         "../../elements/image.rkt" "../../elements/list-view.rkt" "../../elements/popup.rkt" "../../elements/text-field.rkt" "../../elements/text-view.rkt" "../../host/headless.rkt")
(provide (contract-out [part-pages (listof page?)]))

(define group-box
  (example
   (define (border el g w h)
     (define line (theme-color (element-theme el) 'stroke-strong))
     (stroke-rounded-rect! g line 1 0.5 0.5 (- w 1) (- h 1) 6))
   (column #:role 'group #:name "Delivery" #:padding 12 #:gap 8 #:align 'start #:backdrop border
           (text "Delivery" #:style-class 'heading)
           (radio-group '("By post" "By courier" "Collect it") #:name "How")
           (checkbox "Leave it with a neighbour"))))

(define expander
  (example
   (define open? (signal #f))
   (column #:gap 4 #:align 'start
           (button #:key 'expander #:style-class 'subtle #:expanded? open?
                   #:action (lambda () (signal-update! open? not))
                   (icon (signal-map (lambda (o?) (if o? 'chevron-down 'chevron-right)) open?)
                         #:look-from 'parent)
                   "More options")
           (column #:key 'inside #:visible? open? #:gap 6 #:padding 8 #:align 'start
                   (checkbox "Keep a copy")
                   (checkbox "Tell me when it is done")))))

(define search-field
  (example
   (define towns '("Aberdeen" "Bath" "Belfast" "Bristol" "Cardiff" "Derby" "Dundee" "Exeter"))
   (define query (signal ""))
   (define (found q)
     (list-source (filter (lambda (t) (string-contains? (string-downcase t) (string-downcase q))) towns)))
   (define (clear!) (signal-set! query ""))
   (column #:gap 6
           (row #:gap 6 #:align 'center
                (icon 'search)
                (text-field query #:key 'query #:grow 1 #:name "Search" #:placeholder "Search the towns"
                            #:on-change (lambda (s) (signal-set! query s))
                            #:keys (hash 'escape clear!))
                (icon-button 'dismiss #:key 'clear #:name "Clear" #:action clear!
                             #:enabled? (signal-map (lambda (q) (not (string=? q ""))) query)))
           (list-view #:key 'found #:name "Towns" #:height 120 #:source (signal-map found query) #:empty "No town has that name"))))

(define split-button
  (example
   (define saved (signal "Not saved"))
   (define (save! how) (lambda () (signal-set! saved how)))
   (define open? (signal #f))
   (define (close!) (signal-set! open? #f))
   (row #:gap 0 #:align 'center
        (button "Save" #:key 'save #:action (save! "Saved"))
        (button (icon 'chevron-down #:look-from 'parent) #:key 'more #:name "More ways to save"
                #:has-popup? #t #:expanded? open? #:action (lambda () (signal-set! open? #t)))
        (popup #:open? open? #:on-dismiss close!
               (menu (list (menu-item "Save a copy" (save! "Saved a copy"))
                           (menu-item "Save as a template" (save! "Saved as a template")))
                     #:on-close close!))
        (text saved #:key 'saved))))

(define status-bar
  (example
   (define zoom (signal 1))
   (toolbar #:style-class 'status #:name "Status"
            (text "Saved") (toolbar-separator)
            (text "1,204 words")
            (row #:grow 1)
            (icon-button 'warning #:text "2 problems")
            (choice '("50%" "100%" "200%") #:name "Zoom" #:key 'zoom
                    #:selection zoom #:on-change (lambda (i) (signal-set! zoom i))))))

;; ---- the page ---------------------------------------------------------------------------------------

;; id, name, what other toolkits call it, and the example
(define examples
  (list (list 'group-box "Group box" "QGroupBox, GtkFrame, SwiftUI's GroupBox, racket/gui's group-box-panel%" group-box)
        (list 'expander-box "Expander" "Avalonia's Expander, GtkExpander, SwiftUI's DisclosureGroup" expander)
        (list 'search "Search field" "GtkSearchEntry, SwiftUI's searchable, a QLineEdit with a clear button" search-field)
        (list 'split "Split button" "Avalonia's SplitButton, AdwSplitButton, a QToolButton with a menu" split-button)
        (list 'status "Status bar" "QStatusBar, racket/gui's status line" status-bar)))

(define code-font (make-font #:size 12 #:family 'modern #:size-in-pixels? #t))
(define (example-tab id name others made)
  (tab name
       (lambda ()
         (column #:key id #:gap 10 #:padding 10 #:grow 1
                 (text (string-append "Elsewhere: " others) #:style-class 'secondary)
                 (column #:align 'stretch ((example-make made)))
                 (text "The code" #:style-class 'heading)
                 (text-view (text-document (example-code made)) #:key (list id 'code) #:name (string-append "The code of the " (string-downcase name))
                            #:read-only? #t #:font code-font #:grow 1)))))

(define (parts-view)
  (tabs #:key 'examples #:name "Widgets" #:grow 1 (for/list ([e (in-list examples)]) (apply example-tab e))))
;; Shows the example with this id, and answers its part of the page.
(define (show! hl el id)
  (define strip (tabs-strip (part el 'examples)))
  (focus! hl strip) (headless-key! hl 'home)
  (for ([_ (in-range (index-where examples (lambda (e) (eq? (car e) id))))]) (headless-key! hl 'right))
  (part el id))

(define parts-page
  (page 'parts "Made of parts" #:icon 'copy #:about "Common widgets that a few of Rally's parts make, each with the whole of its code."
        #:view parts-view
        #:exercise (exercise "Go from one example to the next"
                             (lambda (el r) (root-focus! r (tabs-strip (part el 'examples))) (lambda (i) (press! r 'right))))
        #:checks
        (list
         (check "a group box is a group with a name, and holds what is in it"
                (lambda (hl el)
                  (define box (findf (lambda (e) (equal? (property e 'name) "Delivery")) (element-descendants (show! hl el 'group-box))))
                  (define s (element-semantics box))
                  (expect "told" (list (semantics-role s) (semantics-name s)) '(group "Delivery"))
                  (expect "inside" (length (filter radio-group? (element-children box))) 1)))
         (check "an expander shows what is in it and hides it again, and says which"
                (lambda (hl el)
                  (define x (show! hl el 'expander-box))
                  (define b (part x 'expander))
                  (define (state) (list (element-visible? (part x 'inside)) (remq 'focused (semantics-states (element-semantics b)))))
                  (expect "closed" (state) '(#f (collapsed)))
                  (click! hl b) (expect "open" (state) '(#t (expanded)))
                  (headless-key! hl #\space) (expect "closed again" (state) '(#f (collapsed)))))
         (check "a search field narrows the list as you type; Escape and its button empty it"
                (lambda (hl el)
                  (define x (show! hl el 'search))
                  (define (rows) (rows-count (list-view-rows (part x 'found))))
                  (focus! hl (part x 'query)) (type! hl "be") (expect "found" (rows) 2)
                  (headless-key! hl 'escape) (expect "all" (rows) 8)
                  (type! hl "x") (click! hl (part x 'clear)) (expect "emptied" (text-field-value (part x 'query)) "")))
         (check "a split button does the usual thing, and offers the others"
                (lambda (hl el)
                  (define x (show! hl el 'split))
                  (click! hl (part x 'save)) (expect "the usual" (said x 'saved) "Saved")
                  (click! hl (part x 'more)) (expect "a menu" (length (root-overlays (headless-root hl))) 1)
                  (headless-key! hl 'down) (headless-key! hl 'enter)
                  (expect "closed" (length (root-overlays (headless-root hl))) 0)
                  (expect "another" (string-prefix? (said x 'saved) "Saved a") #t)))
         (check "a status bar is one stop for Tab"
                (lambda (hl el)
                  (define x (show! hl el 'status))
                  (define inside (element-descendants (findf toolbar? (element-descendants x))))
                  (expect "stops" (length (filter (lambda (e) (memq e inside)) (focus-order (headless-root hl)))) 1)))
         (check "the code shown is the code that ran"
                (lambda (hl el)
                  (for ([e (in-list examples)])
                    (define code (example-code (last e)))
                    (expect "it reads" (pair? (for/list ([form (in-port read (open-input-string code))]) form)) #t)
                    (expect "it starts at the margin" (regexp-match? #rx"^[(]" code) #t)))))
        #:gaps (list (gap 214 "A list of suggestions under a field that keeps the focus") (gap 215 "A dialog inside the window")
                     (gap 216 "A panel that wraps its children") (gap 217 "A label that wraps") (gap 220 "A link"))))

(define part-pages (list parts-page))
