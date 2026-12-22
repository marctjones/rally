#lang racket/base
;; The gallery's pages of controls: buttons and their kin, and a form.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../element.rkt" "../../action.rkt" "../../geom.rkt" "../../signal.rkt" "../../layout.rkt" "../../menu-bar.rkt" "../../root.rkt"
         "../../controls/simple.rkt" "../../controls/icon-button.rkt" "../../controls/choice.rkt" "../../controls/tabs.rkt" "../../controls/toolbar.rkt"
         "../../elements/text-field.rkt" "../../elements/scroll-area.rkt" "../../host/headless.rkt")
(provide (contract-out [form-pages (listof page?)]))

;; ---- controls ---------------------------------------------------------------------------------------

(define fruit '("Apple" "Banana" "Cherry" "Damson" "Elderberry"))

(define (controls-view)
  (define presses (signal 0))
  (define on? (signal #t))
  (define bold? (signal #f))
  (define picked (signal 0))
  (define (press!) (signal-update! presses add1))
  (define add (action 'add "Add one" #:icon 'add #:enabled? on? #:run press!))
  (define bold (action 'bold "Bold" #:icon 'text-bold #:checked? bold? #:run (lambda () (signal-update! bold? not))))
  (define zero (action 'zero "Start again" #:run (lambda () (signal-set! presses 0))))
  (scroll-area #:grow 1
    (column #:gap 16 #:padding 4
      (section "Buttons"
               (row #:gap 4 #:align 'center
                    (button "Press me" #:key 'press #:action press! #:tooltip "Counts how often it is pressed")
                    (button "Main action" #:style-class 'accent #:action press!)
                    (button "Quiet" #:style-class 'subtle #:action press!)
                    (button (icon 'save #:look-from 'parent) "With an icon" #:action press!)
                    (button "Cannot press" #:key 'dead #:enabled? #f #:action press!)
                    (text (signal-map (lambda (n) (format "Pressed ~a times" n)) presses) #:key 'presses)))
      (section "On or off"
               (row #:gap 12 #:align 'center
                    (checkbox "Allow Add one" #:key 'allow #:checked? on? #:on-change (lambda (v) (signal-set! on? v)))
                    (checkbox "Checked and disabled" #:checked? #t #:enabled? #f)))
      (section "A choice"
               (row #:gap 12 #:align 'center
                    (choice fruit #:key 'fruit #:name "Fruit" #:selection picked #:on-change (lambda (i) (signal-set! picked i)))
                    (text (signal-map (lambda (i) (string-append "Chosen: " (list-ref fruit i))) picked) #:key 'picked)))
      (section "A toolbar, made of actions"
               (toolbar #:key 'toolbar #:name "Example" add bold menu-separator zero
                        (bar-submenu "More" (action 'ten "Add ten" #:run (lambda () (signal-update! presses (lambda (n) (+ n 10))))) zero)))
      (section "Tabs"
               (tabs #:key 'tabs #:name "Example" #:min-width 420 #:min-height 90
                     (list (tab "First" (lambda () (column #:padding 8 (text "Each page is made when it is first shown."))) #:icon 'document)
                           (tab "Second" (lambda () (column #:padding 8 (text-field "" #:name "Kept" #:placeholder "Kept while you look at another"))) #:icon 'edit)
                           (tab "Third" (lambda () (column #:padding 8 (text "Left and Right move between tabs."))))))))))

(define controls
  (page 'controls "Controls" #:icon 'settings #:about "Buttons, check boxes, a choice, a toolbar and tabs."
        #:view controls-view
        #:exercise (exercise "Move the pointer from button to button"
                             (lambda (el r)
                               (define buttons (filter button? (element-children (element-parent (part el 'press)))))
                               (lambda (i)
                                 (define-values (x y) (middle (list-ref buttons (modulo i (length buttons)))))
                                 (root-pointer! r 'pointer-move x y))))
        #:checks
        (list
         (check "a click, Space and Return press a button; one that is disabled does nothing"
                (lambda (hl el)
                  (click! hl (part el 'press))
                  (focus! hl (part el 'press)) (headless-key! hl 'enter) (type! hl " ")
                  (click! hl (part el 'dead))
                  (expect "presses" (said el 'presses) "Pressed 3 times")))
         (check "an action that cannot run greys its button"
                (lambda (hl el)
                  (define add (car (element-children (part el 'toolbar))))
                  (click! hl add) (click! hl (part el 'allow)) (click! hl add)
                  (expect "greyed" (element-enabled? add) #f)
                  (expect "ran once" (said el 'presses) "Pressed 1 times")))
         (check "a choice opens, and the keyboard chooses"
                (lambda (hl el)
                  (define c (part el 'fruit))
                  (click! hl c) (expect "open" (choice-open? c) #t)
                  (headless-key! hl 'down) (headless-key! hl 'down) (headless-key! hl 'enter)
                  (expect "closed" (choice-open? c) #f)
                  (expect "chosen" (said el 'picked) "Chosen: Cherry")))
         (check "the arrows change tabs, and a page keeps what was typed in it"
                (lambda (hl el)
                  (define t (part el 'tabs))
                  (focus! hl (tabs-strip t)) (headless-key! hl 'right)
                  (define field (findf text-field? (element-descendants t)))
                  (focus! hl field) (type! hl "here")
                  (focus! hl (tabs-strip t)) (headless-key! hl 'right) (headless-key! hl 'left)
                  (expect "the text" (text-field-value (findf text-field? (element-descendants t))) "here")))
         (check "a button's tooltip shows after a rest"
                (lambda (hl el)
                  (define-values (x y) (middle (part el 'press)))
                  (headless-move! hl x y) (headless-tick! hl (+ tooltip-delay 100))
                  (expect "a tooltip" (length (root-overlays (headless-root hl))) 1))))
        #:gaps (list (gap 21 "Animation and shadows"))))

;; ---- a form -----------------------------------------------------------------------------------------

(define countries '("France" "Germany" "Kenya" "Japan" "United States"))
(define (email? s) (regexp-match? #px"^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$" s))
(define (age? s) (and (regexp-match? #px"^\\d{1,3}$" s) (<= 1 (string->number s) 130)))

(define (form-view)
  (define name (signal "")) (define email (signal "")) (define age (signal "")) (define country (signal 0)) (define news? (signal #f))
  (define saved (signal ""))
  ;; what is wrong with a field: nothing is said of one still empty
  (define (complaint s ok? why) (signal-map (lambda (v) (if (or (string=? v "") (ok? v)) "" why)) s))
  (define ready?
    (signal-map (lambda (n e a) (and (not (string=? (string-trim n) "")) (email? e) (age? a) #t)) name email age))
  (define (save!)
    (signal-set! saved (format "Saved: ~a, ~a, ~a~a" (signal-ref name) (signal-ref age) (list-ref countries (signal-ref country))
                               (if (signal-ref news?) ", wants news" ""))))
  (define save (action 'save "Save" #:enabled? ready? #:run save!))
  (define (field s key label where hint)
    (text-field s #:key key #:name label #:placeholder hint #:grid-row where #:grid-column 1 #:width 280
                #:on-change (lambda (v) (signal-set! s v)) #:on-enter (lambda (v) (save))))
  (define (label s where) (text s #:grid-row where #:grid-column 0 #:align-self 'center))
  (define (wrong s key where) (text s #:key key #:style-class 'error #:live 'polite #:grid-row where #:grid-column 2 #:min-width 220))
  (column #:gap 12 #:align 'start #:padding 4
          (grid #:columns (list auto auto auto) #:rows (list auto auto auto auto) #:column-gap 10 #:row-gap 6
                (label "Name" 0) (field name 'name "Name" 0 "As you would sign it")
                (label "Email" 1) (field email 'email "Email" 1 "name@example.org")
                (wrong (complaint email email? "An address has an @ and a dot") 'email-wrong 1)
                (label "Age" 2) (field age 'age "Age" 2 "In years")
                (wrong (complaint age age? "A whole number, 1 to 130") 'age-wrong 2)
                (label "Country" 3)
                (choice countries #:key 'country #:name "Country" #:grid-row 3 #:grid-column 1 #:selection country #:on-change (lambda (i) (signal-set! country i))))
          (checkbox "Send me news" #:key 'news #:checked? news? #:on-change (lambda (v) (signal-set! news? v)))
          (row #:gap 8 #:align 'center
               (button #:key 'save #:action save #:style-class 'accent)
               (button "Clear" #:key 'clear
                       #:action (lambda ()
                                  (with-transaction
                                    (for ([s (list name email age saved)]) (signal-set! s ""))
                                    (signal-set! country 0) (signal-set! news? #f))))
               (text saved #:key 'saved #:live 'polite))))

(define (fill! hl el . texts)
  (for ([k '(name email age)] [t (in-list texts)]) (focus! hl (part el k)) (type! hl t)))

(define form
  (page 'forms "Forms" #:icon 'edit #:about "Fields that say what is wrong as you type. Save can be pressed when all is well."
        #:view form-view
        #:exercise (exercise "Type a letter"
                             (lambda (el r)
                               (root-focus! r (part el 'name))
                               (lambda (i) (press! r (if (= 29 (modulo i 30)) 'backspace (string-ref "a quiet morning by the sea " (modulo i 27)))))))
        #:checks
        (list
         (check "Save waits until every field is right"
                (lambda (hl el)
                  (define (can?) (element-enabled? (part el 'save)))
                  (fill! hl el "Ada" "ada@example.org") (expect "no age yet" (can?) #f)
                  (fill! hl el "" "" "36") (expect "all there" (can?) #t)
                  (click! hl (part el 'news)) (click! hl (part el 'save))
                  (expect "saved" (said el 'saved) "Saved: Ada, 36, France, wants news")))
         (check "a wrong value says why, and stops saying it when put right"
                (lambda (hl el)
                  (fill! hl el "Ada" "ada" "200")
                  (expect "the email" (said el 'email-wrong) "An address has an @ and a dot")
                  (expect "the age" (said el 'age-wrong) "A whole number, 1 to 130")
                  (headless-key! hl 'backspace)
                  (expect "20 is an age" (said el 'age-wrong) "")))
         (check "Return in a field saves, and Clear empties the form"
                (lambda (hl el)
                  (fill! hl el "Ada" "ada@example.org" "36") (headless-key! hl 'enter)
                  (expect "saved" (string-prefix? (said el 'saved) "Saved") #t)
                  (click! hl (part el 'clear))
                  (expect "empty" (map (lambda (k) (text-field-value (part el k))) '(name email age)) '("" "" ""))))
         (check "a right press in a field opens a menu of the editing commands, which the field runs"
                (lambda (hl el)
                  (fill! hl el "Ada")
                  (define name (part el 'name))
                  (call-with-own-clipboard
                   (lambda ()
                     (define (after label) (choose-at! hl name label) (text-field-value name))
                     (expect "each command" (map after '("Select All" "Cut" "Paste" "Undo")) '("Ada" "" "Ada" ""))))))
         (check "undo takes back typing in a field"
                (lambda (hl el)
                  (fill! hl el "Ada") (headless-key! hl #\z #:mods '(meta))
                  (expect "before" (text-field-value (part el 'name)) ""))))
        #:gaps (list (gap 139 "Fields that parse and check a value themselves, and a form made from a record")
                     (gap 184 "Copy and paste on Windows, still to be tried")
                     (gap 102 "Input methods, as for Chinese, still to be checked on Windows"))))

(define form-pages (list controls form))
