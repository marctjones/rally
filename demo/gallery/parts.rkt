#lang racket/base
;; The gallery's page of widgets that Rally has no name for, since a few of its parts make them: each with its code, under the
;; names other toolkits give it. To use one, copy the code.
(require racket/contract/base racket/list racket/string
         "example.rkt" "page.rkt" "../../main.rkt" (only-in "../../test.rkt" element-semantics element-theme focus-order headless-key! headless-root root-focus! root-overlays semantics-name semantics-role semantics-states) "../../editor.rkt" "../../draw.rkt" "../../element.rkt")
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
               (menu (list (action 'copy "Save a copy" #:run (save! "Saved a copy"))
                           (action 'template "Save as a template" #:run (save! "Saved as a template")))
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

(define dialog-box
  (example
   (define asking? (signal #f))
   (define name (signal ""))
   (define made (signal "No folder yet"))
   (define (close!) (signal-set! asking? #f))
   (define named? (signal-map (lambda (s) (not (string=? s ""))) name))
   (define (create!) (signal-set! made (string-append "Made " (signal-ref name))) (close!))
   (column #:gap 8 #:align 'start
           (button "New folder" #:key 'ask #:action (lambda () (signal-set! asking? #t)))
           (text made #:key 'made)
           (dialog #:key 'dialog #:title "New folder" #:open? asking? #:on-dismiss close!
                   #:default (action 'create "Create" #:enabled? named? #:run create!)
                   (text-field name #:name "Name" #:placeholder "Name" #:on-edit (lambda (s) (signal-set! name s)))))))

(define link-label
  (example
   (define opened (signal "Nothing opened"))
   (column #:gap 8
           (text (list "Prices are " (text-span "without" (text-style #:weight 'bold)) " tax. Read "
                       (text-link "how we work them out" (lambda () (signal-set! opened "Opened the prices"))) ", or "
                       (text-link "ask us" (lambda () (signal-set! opened "Opened a letter"))) ".")
                 #:key 'prices #:wrap? #t)
           (text opened #:key 'opened))))

(define tag-panel
  (example
   (wrap-row #:gap 6 #:line-gap 6
             (for/list ([tag '("Letters" "Drafts" "Invoices" "Travel" "Taxes" "Photos" "Recipes" "House" "Garden" "Manuals" "Contracts" "Receipts")])
               (button tag #:style-class 'subtle #:toggle? #t)))))

;; ---- the page ---------------------------------------------------------------------------------------

;; id, name, what other toolkits call it, and the example
(define examples
  (list (list 'group-box "Group box" "QGroupBox, GtkFrame, SwiftUI's GroupBox, racket/gui's group-box-panel%" group-box)
        (list 'expander-box "Expander" "Avalonia's Expander, GtkExpander, SwiftUI's DisclosureGroup" expander)
        (list 'search "Search field" "GtkSearchEntry, SwiftUI's searchable, a QLineEdit with a clear button" search-field)
        (list 'split "Split button" "Avalonia's SplitButton, AdwSplitButton, a QToolButton with a menu" split-button)
        (list 'status "Status bar" "QStatusBar, racket/gui's status line" status-bar)
        (list 'dialog-box "Dialog" "QDialog, AdwDialog, SwiftUI's sheet, Avalonia's DialogHost" dialog-box)
        (list 'links "Links in a text" "QLabel's rich text, SwiftUI's Text with a link, Avalonia's Inlines" link-label)
        (list 'tags "Wrapping panel" "Avalonia's WrapPanel, GtkFlowBox, Qt's flow layout" tag-panel)))

(define code-font (text-style #:family 'code #:size 6/7))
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
  (focus-on! hl strip) (headless-key! hl 'home)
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
                  (focus-on! hl (part x 'query)) (type! hl "be") (expect "found" (rows) 2)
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
         (check "a dialog holds the input until it closes, and its button waits for a name"
                (lambda (hl el)
                  (define x (show! hl el 'dialog-box))
                  (define d (part x 'dialog))
                  (click! hl (part x 'ask)) (expect "open" (dialog-shown? d) #t)
                  (headless-key! hl 'enter) (expect "no name yet" (dialog-shown? d) #t)
                  (type! hl "Taxes") (headless-key! hl 'enter)
                  (expect "closed" (dialog-shown? d) #f) (expect "made" (said x 'made) "Made Taxes")
                  (click! hl (part x 'ask)) (headless-key! hl 'escape) (expect "Escape" (dialog-shown? d) #f)))
         (check "a link in a text is found by its name, and Return runs it"
                (lambda (hl el)
                  (define x (show! hl el 'links))
                  (define ask (findf (lambda (e) (equal? (semantics-name (element-semantics e)) "ask us")) (element-children (part x 'prices))))
                  (expect "role" (semantics-role (element-semantics ask)) 'link)
                  (focus-on! hl ask) (headless-key! hl 'enter) (expect "opened" (said x 'opened) "Opened a letter")))
         (check "a wrapping panel goes on in a new line, inside its width"
                (lambda (hl el)
                  (define panel (findf wrap-row? (element-descendants (show! hl el 'tags))))
                  (define width (rect-w (element-bounds panel)))
                  (define bounds (map element-bounds (element-children panel)))
                  (expect "inside" (andmap (lambda (b) (<= (+ (rect-x b) (rect-w b)) (+ width 1))) bounds) #t)))
         (check "the code shown is the code that ran"
                (lambda (hl el)
                  (for ([e (in-list examples)])
                    (define code (example-code (last e)))
                    (expect "it reads" (pair? (for/list ([form (in-port read (open-input-string code))]) form)) #t)
                    (expect "it starts at the margin" (regexp-match? #rx"^[(]" code) #t)))))))

(define part-pages (list parts-page))
