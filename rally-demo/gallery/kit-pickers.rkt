#lang racket/base
;; The gallery's page of rally-kit's pickers: a colour (rally #240), a date (rally #239), an accent and a page of settings (rally #362).
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt" (only-in "../../rally/editor.rkt" text-style)
         (only-in "../../rally/test.rkt" element-theme headless-frame! headless-key!))
(provide (contract-out [kit-picker-pages (listof page?)]))

(define color
  (example
   (define ink (signal "#0F6CBD"))
   (column #:gap 10 #:align 'start
           (color-picker #:key 'picker #:value ink #:width 260 #:on-change (lambda (hex) (signal-set! ink hex)))
           (text (signal-map (lambda (hex) (string-append "Ink " hex)) ink) #:key 'ink))))

(define accents
  (example
   (define look (make-system-look))
   (define accent (signal #f))
   (define theme (signal-map (lambda (c) (accented-theme look c)) accent #:equal? eq?))
   (column #:gap 10 #:align 'start
           (accent-picker #:key 'accents #:value accent #:on-change (lambda (hex) (signal-set! accent hex)))
           (theme-preview theme #:key 'preview #:width 260)
           (text (signal-map (lambda (hex) (or hex "The usual one")) accent) #:key 'accent))))

(define kept
  (example
   ;; an application calls (keep-settings! "Its name") once, and these are found again
   (define font-size (setting 'gallery-font-size 14 #:contract (integer-in 6 72)))
   (define wrap? (setting 'gallery-wrap #t #:contract boolean?))
   (column #:gap 10
           (property-list #:key 'settings #:width 300
                          (list (property-row "Font size" font-size #:min 6 #:max 72 #:on-change (lambda (n) (signal-set! font-size n)))
                                (property-row "Wrap lines" wrap? #:on-change (lambda (on?) (signal-set! wrap? on?)))))
           (text "A line in that size" #:font (signal-map (lambda (n) (text-style #:size (/ n 14))) font-size)))))

(define dates
  (example
   (define due (signal (day 2026 12 22)))
   (define (choose! d) (signal-set! due d))
   (column #:gap 10 #:align 'start
           (date-picker #:key 'due #:name "Due" #:value due #:on-change choose!)
           (calendar #:key 'month #:value due #:on-change choose!)
           (text (signal-map (lambda (d) (format "Day ~a" (date-day d))) due) #:key 'day))))

(define entries
  (list (list 'color "Color picker" "Swatches, sliders and the hexadecimal value show one colour." color)
        (list 'dates "Date picker" "The arrows go by day and week, and Page Up and Page Down by month." dates)
        (list 'accents "Accent picker" "The colour of a program's main buttons, with a preview in a theme of its own." accents)
        (list 'kept "Settings" "Signals that are kept on disk, on a page of their own." kept)))

(define pickers-page
  (page 'kit-pickers "Kit: pickers" #:icon 'edit #:about "A colour picker, a date picker, an accent picker and a page of settings, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a swatch is chosen by the pointer, and the field shows it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'color))
                  (define all (element-descendants (part x 'picker)))
                  (click! hl (findf (lambda (e) (and (button? e) (equal? (property e 'name) "Black"))) all)) (headless-frame! hl)
                  (expect "chosen" (said x 'ink) "Ink #000000")
                  (headless-key! hl 'right) (headless-frame! hl) (expect "by a key" (said x 'ink) "Ink #767676")))
         (check "an accent is chosen, and the preview's theme has it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'accents))
                  (define (accent-now) (theme-color (element-theme (part x 'preview)) 'accent))
                  (define before (accent-now))
                  (click! hl (findf (lambda (e) (and (button? e) (equal? (property e 'name) "Green"))) (element-descendants (part x 'accents))))
                  (headless-frame! hl)
                  (expect "chosen" (said x 'accent) "#107C10")
                  (expect "in the preview" (equal? (accent-now) before) #f)))
         (check "a day is chosen by the pointer and by keys"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'dates))
                  (define (numbered n) (findf (lambda (e) (and (button? e) (equal? (button-text e) n))) (element-descendants (part x 'month))))
                  (click! hl (numbered "10")) (headless-frame! hl) (expect "by the pointer" (said x 'day) "Day 10")
                  (focus-on! hl (numbered "10")) (headless-key! hl 'down) (headless-frame! hl) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "a week on" (said x 'day) "Day 17")))
         (example-code-check entries))))

(define kit-picker-pages (list pickers-page))
