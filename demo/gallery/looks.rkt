#lang racket/base
;; The gallery's pages of looks: themes and right-to-left text.
(require racket/contract/base racket/list
         "page.rkt" "../../element.rkt" "../../geom.rkt" "../../signal.rkt" "../../layout.rkt" "../../item-source.rkt" "../../theme.rkt" "../../color.rkt"
         "../../theme/default.rkt" "../../gfx.rkt" "../../root.rkt"
         "../../controls/simple.rkt" "../../controls/choice.rkt" "../../controls/icon-button.rkt" "../../controls/tree.rkt"
         "../../elements/list-view.rkt" "../../elements/text-field.rkt" "../../elements/text-view.rkt" "../../host/headless.rkt")
(provide (contract-out [look-pages (listof page?)]))

;; ---- themes -----------------------------------------------------------------------------------------

(define schemes '((light . "Light") (dark . "Dark") (high-contrast . "High contrast")))
(define densities '(compact normal touch))
(define accents '((#f . "Rally's own") ("#107C41" . "Green") ("#B4009E" . "Magenta")))

;; made once each: a theme is a value
(define made (make-hash))
(define (theme-of scheme density accent)
  (hash-ref! made (list scheme density accent) (lambda () (fluent-theme #:scheme scheme #:density density #:accent accent))))

;; One of each control in a theme of its own, whatever the window's.
(define (sample scheme title theme)
  (column #:key scheme #:theme theme #:grow 1 #:gap 8 #:padding 12
          #:backdrop (lambda (el g w h) (fill-rect! g (theme-color (property el 'theme) 'window) 0 0 w h))
          (text title #:style-class 'subtitle)
          (text "Quieter text" #:style-class 'secondary)
          (row #:gap 4 (button "Button") (button "Main" #:style-class 'accent))
          (row #:gap 4 (button "Disabled" #:enabled? #f) (icon-button 'save #:name "Save"))
          (checkbox "Checked" #:checked? #t)
          (choice '("Choice" "Another") #:name (string-append "Choice, " title))
          (text-field "Some text" #:name (string-append "Field, " title))
          (list-view #:grow 1 #:name (string-append "List, " title) #:source (list-source '("One" "Two, chosen" "Three")) #:selected "Two, chosen")))

(define (themes-view)
  (define density (signal 0)) (define accent (signal 0))
  (define (theme scheme)
    (signal-map (lambda (d a) (theme-of scheme (list-ref densities d) (car (list-ref accents a)))) density accent #:equal? eq?))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (text "Room") (choice '("Compact" "Normal" "Touch") #:key 'density #:name "Room" #:selection density #:on-change (lambda (i) (signal-set! density i)))
               (text "Accent") (choice (map cdr accents) #:key 'accent #:name "Accent" #:selection accent #:on-change (lambda (i) (signal-set! accent i))))
          (apply row #:gap 0 #:grow 1
                 (for/list ([s (in-list schemes)]) (sample (car s) (cdr s) (theme (car s)))))))

;; text on ground, by WCAG's measure
(define (contrast t) (contrast-ratio (theme-color t 'text) (theme-color t 'window)))

(define themes
  (page 'themes "Themes" #:icon 'eye #:about "Each panel has a theme of its own. The window's theme is chosen above."
        #:view themes-view
        #:exercise (exercise "Change the room given to controls, in three panels"
                             (lambda (el r)
                               (define c (part el 'density))
                               (root-focus! r c)
                               (lambda (i) (press! r (if (< (modulo i 4) 2) 'down 'up)))))
        #:checks
        (list
         (check "each panel draws on its own theme's ground"
                (lambda (hl el)
                  (define grounds (for/list ([s (in-list schemes)]) (theme-color (element-theme (part el (car s))) 'window)))
                  (expect "three grounds" (length (remove-duplicates grounds)) 3)))
         (check "text can be read: 7 to 1 or better"
                (lambda (hl el)
                  (for ([s (in-list schemes)])
                    (expect (cdr s) (>= (contrast (element-theme (part el (car s)))) 7) #t))))
         (check "a disabled button's label can be told from its ground"
                (lambda (hl el)
                  (for ([s (in-list schemes)])
                    (define t (element-theme (part el (car s))))
                    (expect (cdr s) (> (contrast-ratio (theme-color t 'text-disabled) (theme-color t 'control-disabled)) 1.8) #t))))
         (check "touch gives controls more height than compact"
                (lambda (hl el)
                  (define c (part el 'density))
                  (define b (findf text-field? (element-descendants (part el 'light))))
                  (define before (rect-h (element-bounds b)))
                  (focus! hl c) (headless-key! hl 'down) (headless-key! hl 'down)
                  (expect "taller" (> (rect-h (element-bounds b)) before) #t))))
        #:gaps (list (gap 24 "A side by side comparison with Avalonia")
                     (gap 21 "Animation and shadows"))))

;; ---- right to left ----------------------------------------------------------------------------------

;; Hebrew and Arabic by code point, so the source reads the same in any editor.
(define hebrew "\u05E9\u05DC\u05D5\u05DD \u05E2\u05D5\u05DC\u05DD")                 ; hello world
(define arabic "\u0645\u0631\u062D\u0628\u0627 \u0628\u0627\u0644\u0639\u0627\u0644\u0645")   ; hello, world
(define mixed (string-append hebrew ", Rally 2026, " arabic "."))

(define (panel direction title typed)
  (column #:key direction #:direction direction #:gap 8 #:padding 8 #:grow 1
          (text title #:style-class 'heading)
          (row #:gap 8 #:align 'center
               (text "Name" #:key (list direction 'label))
               (text-field typed #:key (list direction 'field) #:name title #:grow 1 #:on-change (lambda (s) (signal-set! typed s))))
          (row #:gap 4 (icon-button 'arrow-left #:name "Back" #:text "Back") (checkbox "Checked" #:checked? #t))
          (tree '("Folder" "Another") (lambda (n) (if (string=? n "Folder") '("Inside 1" "Inside 2") '())) #:name (string-append "Tree, " title)
                #:expanded (hash "Folder" #t) #:label values #:icon (lambda (n) 'folder) #:min-height 110)
          (text-view (text-document (string-append mixed "\n" hebrew "\n" arabic "\nEnglish, too.")) #:key (list direction 'text) #:grow 1
                     #:name (string-append "Text, " title))))

(define (rtl-view)
  (define typed (signal mixed))
  (row #:gap 8 #:grow 1 (panel 'ltr "Left to right" typed) (panel 'rtl "Right to left" typed)))

(define rtl
  (page 'right-to-left "Right to left" #:icon 'arrow-left #:about "The same panel both ways, with Hebrew, Arabic and English in one line."
        #:view rtl-view
        #:exercise (exercise "Type Hebrew into a line of three scripts"
                             (lambda (el r)
                               (root-focus! r (part el '(rtl field)))
                               (lambda (i) (press! r (if (> (modulo i 20) 9) 'backspace (string-ref hebrew (modulo i 4)))))))
        #:checks
        (list
         (check "a row starts at the right"
                (lambda (hl el)
                  (define (x-of k) (rect-x (element-absolute-bounds (part el k))))
                  (expect "left to right" (< (x-of '(ltr label)) (x-of '(ltr field))) #t)
                  (expect "right to left" (> (x-of '(rtl label)) (x-of '(rtl field))) #t)))
         (check "typing goes in at the caret, and both panels show it"
                (lambda (hl el)
                  (define f (part el '(rtl field)))
                  (focus! hl f) (headless-key! hl 'home) (type! hl "\u05D0")
                  (expect "at the start" (string-ref (text-field-value f) 0) #\u05D0)
                  (expect "shared" (text-field-value (part el '(ltr field))) (text-field-value f))))
         (check "Left goes on through a line of Hebrew, English and Arabic, and into the next"
                (lambda (hl el)
                  (define v (part el '(ltr text)))
                  (focus! hl v) (text-view-select! v 0 0)
                  (define seen (for/list ([_ (in-range 60)]) (headless-key! hl 'left) (let-values ([(a c) (text-view-selection v)]) c)))
                  (expect "the next line" (> (apply max seen) (string-length mixed)) #t))))
        #:gaps (list (gap 195 "Submenus open on the wrong side") (gap 182 "Scroll bars stay on the right")
                     (gap 200 "A heading over a right to left panel stays at the left"))))

(define look-pages (list themes rtl))
