#lang racket/base
;; The gallery's page of rally-kit's pickers: a colour (rally #240).
(require racket/contract/base racket/list
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../main.rkt" "../../element.rkt" "../../rally-kit/main.rkt"
         (only-in "../../test.rkt" headless-frame! headless-key!))
(provide (contract-out [kit-picker-pages (listof page?)]))

(define color
  (example
   (define ink (signal "#0F6CBD"))
   (column #:gap 10 #:align 'start
           (color-picker #:key 'picker #:value ink #:width 260 #:on-change (lambda (hex) (signal-set! ink hex)))
           (text (signal-map (lambda (hex) (string-append "Ink " hex)) ink) #:key 'ink))))

(define entries
  (list (list 'color "Color picker" "Swatches, sliders and the hexadecimal value show one colour." color)))

(define pickers-page
  (page 'kit-pickers "Kit: pickers" #:icon 'edit #:about "A colour picker, from rally-kit, with its code."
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
         (example-code-check entries))))

(define kit-picker-pages (list pickers-page))
