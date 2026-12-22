#lang racket/base
;; The gallery's pages of values and pictures: sliders, progress, switches, radio buttons and a password; icons, a canvas, rows
;; that come and go, and slow work.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../element.rkt" "../../geom.rkt" "../../gfx.rkt" "../../icon.rkt" "../../layout.rkt" "../../root.rkt" "../../signal.rkt"
         "../../controls/base.rkt" "../../controls/choice.rkt" "../../controls/number-field.rkt" "../../controls/icon-button.rkt" "../../controls/simple.rkt" "../../controls/task-view.rkt"
         "../../elements/image.rkt" "../../elements/progress.rkt" "../../elements/scroll-area.rkt" "../../elements/signal-view.rkt" "../../elements/slider.rkt" "../../elements/stepper.rkt"
         "../../elements/text-field.rkt" "../../host/headless.rkt")
(provide (contract-out [value-pages (listof page?)]))

;; ---- values -----------------------------------------------------------------------------------------

(define sizes '("Small" "Medium" "Large"))

(define (values-view)
  (define done (signal 40)) (define known? (signal #t)) (define level (signal 1/2)) (define size (signal 1)) (define secret (signal "")) (define guests (signal 2)) (define wrong (signal "")) (define dose (signal 0.5))
  (define (keep! s) (lambda (v) (signal-set! s v)))
  (scroll-area #:grow 1
    (column #:gap 16 #:padding 4 #:align 'start
      (section "A slider, and a progress bar that shows its value"
               (slider #:key 'done #:name "Done" #:width 300 #:value done #:step 5 #:on-change (keep! done) #:format (lambda (v) (format "~a%" v)))
               (progress #:key 'bar #:name "Work done" #:width 300 #:value (signal-map (lambda (v k?) (and k? (/ v 100))) done known?))
               (text (signal-map (lambda (v k?) (if k? (format "~a% done" v) "How much is left is not known")) done known?) #:key 'done-text)
               (switch "The amount is known" #:key 'known #:checked? known? #:on-change (keep! known?)))
      (row #:gap 48
           (section "One of a few choices"
                    (radio-group sizes #:key 'size #:name "Size" #:selection size #:on-change (keep! size))
                    (text (signal-map (lambda (i) (string-append "Chosen: " (list-ref sizes i))) size) #:key 'size-text))
           (section "An upright slider, without steps"
                    (row #:gap 12 #:align 'center
                         (slider #:key 'level #:name "Level" #:orientation 'vertical #:height 120 #:min 0 #:max 1 #:step #f #:value level #:on-change (keep! level))
                         (text (signal-map (lambda (v) (format "~a%" (round (* 100 (inexact->exact v))))) level) #:key 'level-text #:min-width 40)))
           (section "Disabled"
                    (slider #:name "Cannot move" #:value 70 #:enabled? #f)
                    (switch "Cannot turn" #:checked? #t #:enabled? #f)
                    (radio-group '("Cannot choose") #:name "Cannot choose" #:enabled? #f)))
      (section "Numbers, typed or stepped"
               (row #:gap 12 #:align 'center
                    (text "Guests, 1 to 12")
                    (number-field guests #:key 'guests #:name "Guests" #:min 1 #:max 12 #:width 90 #:on-change (keep! guests)
                                  #:on-problem (lambda (p) (signal-set! wrong (or p ""))))
                    (text "Dose, in steps of 0.25")
                    (number-field dose #:key 'dose #:name "Dose" #:min 0 #:max 5 #:step 0.25 #:decimals 2 #:width 90 #:on-change (keep! dose)))
               (text (signal-map (lambda (g d p) (if (string=? p "") (format "~a guests, a dose of ~a" g d) (string-append "Guests: " p))) guests dose wrong)
                     #:key 'numbers-text))
      (section "A password, which is not shown, copied or read aloud"
               (row #:gap 12 #:align 'center
                    (text-field secret #:key 'secret #:name "Password" #:obscured? #t #:width 220 #:on-change (keep! secret))
                    (text (signal-map (lambda (s) (format "~a characters" (string-length s))) secret) #:key 'secret-text))))))

(define values-page
  (page 'values "Values" #:icon 'edit #:about "A slider, a progress bar, switches, radio buttons, number fields and a password's field."
        #:view values-view
        #:exercise (exercise "Drag a slider, with a progress bar that follows"
                             (lambda (el r)
                               (define b (element-absolute-bounds (part el 'done)))
                               (define y (+ (rect-y b) (/ (rect-h b) 2)))
                               (root-pointer! r 'pointer-down (+ (rect-x b) 20) y)
                               (lambda (i)
                                 (root-pointer! r 'pointer-move (+ (rect-x b) 20 (* 13 (modulo i 20))) y)
                                 ;; the last step of a round lets go and takes hold again
                                 (when (= 19 (modulo i 20))
                                   (root-pointer! r 'pointer-up (+ (rect-x b) 20) y) (root-pointer! r 'pointer-down (+ (rect-x b) 20) y)))))
        #:checks
        (list
         (check "a slider moves by keys and by the pointer, and the progress bar follows"
                (lambda (hl el)
                  (define s (part el 'done))
                  (focus! hl s) (headless-key! hl 'right)
                  (expect "a step" (said el 'done-text) "45% done")
                  (expect "the bar" (property (part el 'bar) 'value) 9/20)
                  (headless-key! hl 'end) (expect "the end" (slider-value s) 100)
                  (click! hl s) (expect "the middle" (slider-value s) 50)))
         (check "a progress bar shows that work goes on when the amount is not known"
                (lambda (hl el)
                  (click! hl (part el 'known))
                  (expect "no value" (property (part el 'bar) 'value) #f)
                  (expect "said" (said el 'done-text) "How much is left is not known")))
         (check "the arrows choose among radio buttons, which are one stop for Tab"
                (lambda (hl el)
                  (define buttons (element-children (part el 'size)))
                  (expect "stops" (length (filter (lambda (e) (memq e buttons)) (focus-order (headless-root hl)))) 1)
                  (focus! hl (second buttons)) (headless-key! hl 'down)
                  (expect "chosen" (said el 'size-text) "Chosen: Large")
                  (click! hl (first buttons)) (expect "clicked" (said el 'size-text) "Chosen: Small")))
         (check "an upright slider has its most at the top"
                (lambda (hl el)
                  (focus! hl (part el 'level)) (headless-key! hl 'up)
                  (expect "up" (said el 'level-text) "51%")
                  (headless-key! hl 'home) (expect "least" (said el 'level-text) "0%")))
         (check "a number is stepped by keys and by its buttons, and kept in its range"
                (lambda (hl el)
                  (define field (number-field-text-field (part el 'guests)))
                  (focus! hl field) (headless-key! hl 'up)
                  (expect "a step" (said el 'numbers-text) "3 guests, a dose of 0.5")
                  (headless-key! hl 'page-up) (expect "ten more" (text-field-value field) 12)
                  (define buttons (findf stepper? (element-descendants (part el 'dose))))
                  (define b (element-absolute-bounds buttons))
                  (headless-click! hl (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (* 3/4 (rect-h b))))
                  (expect "a button" (said el 'numbers-text) "12 guests, a dose of 0.25")))
         (check "a number out of its range is said to be wrong when the field is left, and is not taken"
                (lambda (hl el)
                  (define field (number-field-text-field (part el 'guests)))
                  (focus! hl field) (text-field-select-all! field) (type! hl "40") (headless-key! hl 'enter)
                  (expect "said" (said el 'numbers-text) "Guests: From 1 to 12")
                  (expect "the value" (text-field-value field) 4)))
         (check "a password's field keeps what is typed and tells no one"
                (lambda (hl el)
                  (define f (part el 'secret))
                  (focus! hl f) (type! hl "open sesame")
                  (expect "kept" (text-field-value f) "open sesame")
                  (expect "cannot be copied" (hash-ref (root-edits (headless-root hl)) 'copy) #f)
                  (define refused (with-handlers ([exn:fail:contract? (lambda (e) 'not-offered)]) (choose-at! hl f "Copy")))
                  (expect "Copy in its menu" refused 'not-offered))))
        #:gaps (list (gap 21 "Animation and shadows")
                     (gap 222 "Other programs kept from reading the keys while a password is typed, on the Mac"))))

;; ---- pictures and slow work -------------------------------------------------------------------------

;; Bars for ns, the tallest as high as the canvas.
(define ((draw-bars ns) g w h look)
  (define v (signal-ref ns))
  (define each (/ w (length v)))
  (for ([n (in-list v)] [i (in-naturals)])
    (define tall (* (- h 4) (/ n (apply max v))))
    (fill-rounded-rect! g (look-ref look 'focus) (+ 3 (* i each)) (- h tall) (- each 6) tall 3)))

(define (primes-below n)
  (define composite (make-vector n #f))
  (for ([i (in-range 2 n)] #:unless (vector-ref composite i)) (for ([j (in-range (* i i) n i)]) (vector-set! composite j #t)))
  (for/sum ([i (in-range 2 n)]) (if (vector-ref composite i) 0 1)))
(define amounts '(1000 1000000 3000000))
(define (words n) (cond [(>= n 1000000) (format "~a million" (quotient n 1000000))] [else (number->string n)]))

(define (pictures-view)
  (define numbers (signal '(3 7 4 9 6)))
  (define names (signal '("Ada" "Grace" "Alan")))
  (define added (signal 0))
  (define amount (signal 0))
  (define (add!)
    (with-transaction (signal-update! added add1)
                      (signal-update! names (lambda (l) (append l (list (format "Guest ~a" (signal-ref added))))))))
  (scroll-area #:grow 1
    (column #:gap 16 #:padding 4 #:align 'start
      (section (format "Some of the ~a icons, at any size" (length (icon-names)))
               (apply row #:gap 6 #:key 'icons (for/list ([n (in-list (take (icon-names) 24))]) (image n #:size 20 #:tooltip (symbol->string n))))
               (apply row #:gap 12 #:align 'center (for/list ([s (in-list '(12 16 24 32 48))]) (image 'folder #:size s))))
      (section "A picture the application draws"
               (row #:gap 16 #:align 'end
                    ;; a new procedure for new numbers, so it is drawn again
                    (canvas (signal-map (lambda (_) (draw-bars numbers)) numbers) #:key 'bars #:name "Five bars" #:width 240 #:height 90)
                    (button "Other numbers" #:key 'other #:action (lambda () (signal-update! numbers (lambda (l) (append (cdr l) (list (add1 (modulo (* 7 (car l)) 11))))))))))
      (section "Rows that come and go, each with what was typed in it"
               (keyed-view names #:key values #:gap 4
                           (lambda (n) (row #:gap 8 #:align 'center #:key n
                                            (text n #:width 70) (text-field "" #:name (string-append "Note for " n) #:placeholder "A note")
                                            (icon-button 'dismiss #:name (string-append "Remove " n) #:action (lambda () (signal-update! names (lambda (l) (remove n l))))))))
               (button "Add a row" #:key 'add #:action add!))
      (section "Slow work, which the window does not wait for"
               (row #:gap 12 #:align 'center
                    (text "How many primes are below")
                    (choice (map words amounts) #:key 'amount #:name "Below" #:selection amount #:on-change (lambda (i) (signal-set! amount i)))
                    (task-view (signal-map (lambda (i) (list-ref amounts i)) amount) primes-below #:key 'primes
                               #:pending (lambda () (progress #:name "Counting" #:value #f #:width 100))
                               #:done (lambda (n) (text (format "~a" n)))
                               #:failed (lambda (e) (text (exn-message e) #:style-class 'error))))))))

(define (primes el) (map (lambda (t) (property t 'text)) (filter text? (element-descendants (part el 'primes)))))
(define pictures
  (page 'pictures "Pictures and tasks" #:icon 'eye #:about "Icons, a drawing of the application's own, rows made from a list, and work on a thread of its own."
        #:view pictures-view
        #:exercise (exercise "Draw the bars for other numbers" (lambda (el r) (root-focus! r (part el 'other)) (lambda (i) (press! r 'enter))))
        #:checks
        (list
         (check "a drawing is made again when what it shows changes"
                (lambda (hl el)
                  (define before (pixels hl))
                  (click! hl (part el 'other))
                  (expect "another picture" (equal? before (pixels hl)) #f)))
         (check "a row that stays keeps what was typed in it when others come and go"
                (lambda (hl el)
                  (define grace (part el "Grace"))
                  (define field (findf text-field? (element-children grace)))
                  (focus! hl field) (type! hl "call")
                  (click! hl (findf icon-button? (element-children (part el "Ada")))) (click! hl (part el 'add))
                  (expect "the same row" (part el "Grace") grace)
                  (expect "the note" (text-field-value field) "call")
                  (expect "the new one" (element-key (part el "Guest 1")) "Guest 1")))
         (check "slow work is done elsewhere, and its answer arrives"
                (lambda (hl el)
                  (wait-for hl "the primes below 1000" (lambda () (equal? (primes el) '("168"))))
                  (focus! hl (part el 'amount)) (headless-key! hl 'down)
                  (wait-for hl "the primes below a million" (lambda () (equal? (primes el) '("78498")))))))))

(define value-pages (list values-page pictures))
