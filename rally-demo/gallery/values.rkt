#lang racket/base
;; The gallery's pages of values and pictures: sliders, progress, switches, radio buttons and a password; icons, a canvas, rows
;; that come and go, and slow work.
(require file/sha1 racket/contract/base racket/list racket/promise racket/string
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" (only-in "../../rally/test.rkt" focus-order headless-click! headless-key! headless-root root-edits root-focus! root-pointer!) "../../rally/draw.rkt")
(provide (contract-out [value-pages (listof page?)]))

;; ---- values -----------------------------------------------------------------------------------------

(define sizes '("Small" "Medium" "Large"))

(define (values-view)
  (define done (signal 40)) (define known? (signal #t)) (define level (signal 1/2)) (define size (signal "Medium")) (define secret (signal "")) (define guests (signal 2)) (define wrong (signal "")) (define dose (signal 0.5))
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
                    (radio-group sizes #:key 'size #:name "Size" #:selected size #:on-change (keep! size))
                    (text (signal-map (lambda (s) (string-append "Chosen: " s)) size) #:key 'size-text))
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
                  (focus-on! hl s) (headless-key! hl 'right)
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
                  (focus-on! hl (second buttons)) (headless-key! hl 'down)
                  (expect "chosen" (said el 'size-text) "Chosen: Large")
                  (click! hl (first buttons)) (expect "clicked" (said el 'size-text) "Chosen: Small")))
         (check "an upright slider has its most at the top"
                (lambda (hl el)
                  (focus-on! hl (part el 'level)) (headless-key! hl 'up)
                  (expect "up" (said el 'level-text) "51%")
                  (headless-key! hl 'home) (expect "least" (said el 'level-text) "0%")))
         (check "a number is stepped by keys and by its buttons, and kept in its range"
                (lambda (hl el)
                  (define field (number-field-text-field (part el 'guests)))
                  (focus-on! hl field) (headless-key! hl 'up)
                  (expect "a step" (said el 'numbers-text) "3 guests, a dose of 0.5")
                  (headless-key! hl 'page-up) (expect "ten more" (text-field-value field) 12)
                  (define buttons (findf stepper? (element-descendants (part el 'dose))))
                  (define b (element-absolute-bounds buttons))
                  (headless-click! hl (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (* 3/4 (rect-h b))))
                  (expect "a button" (said el 'numbers-text) "12 guests, a dose of 0.25")))
         (check "a number out of its range is said to be wrong when the field is left, and is not taken"
                (lambda (hl el)
                  (define field (number-field-text-field (part el 'guests)))
                  (focus-on! hl field) (text-field-select-all! field) (type! hl "40") (headless-key! hl 'enter)
                  (expect "said" (said el 'numbers-text) "Guests: From 1 to 12")
                  (expect "the value" (text-field-value field) 4)))
         (check "a password's field keeps what is typed and tells no one"
                (lambda (hl el)
                  (define f (part el 'secret))
                  (focus-on! hl f) (type! hl "open sesame")
                  (expect "kept" (text-field-value f) "open sesame")
                  (expect "cannot be copied" (hash-ref (root-edits (headless-root hl)) 'copy) #f)
                  (define refused (with-handlers ([exn:fail:contract? (lambda (e) 'not-offered)]) (choose-at! hl f "Copy")))
                  (expect "Copy in its menu" refused 'not-offered))))))

;; ---- pictures and slow work -------------------------------------------------------------------------

;; Bars for ns, the tallest as high as the canvas.
(define ((draw-bars ns) g w h look)
  (define v (signal-ref ns))
  (define each (/ w (length v)))
  (for ([n (in-list v)] [i (in-naturals)])
    (define tall (* (- h 4) (/ n (apply max v))))
    (fill-rounded-rect! g (look-ref look 'foreground) (+ 3 (* i each)) (- h tall) (- each 6) tall 3)))

(define (primes-below n)
  (define composite (make-vector n #f))
  (for ([i (in-range 2 n)] #:unless (vector-ref composite i)) (for ([j (in-range (* i i) n i)]) (vector-set! composite j #t)))
  (for/sum ([i (in-range 2 n)]) (if (vector-ref composite i) 0 1)))
(define amounts '(1000 1000000 3000000))
(define (words n) (cond [(>= n 1000000) (format "~a million" (quotient n 1000000))] [else (number->string n)]))

;; A picture file that is read under a limit the person sets (rally #410).
(define limits '((10000 . "10,000 pixels") (100000 . "100,000 pixels") (100000000 . "100 million pixels")))
(define (sample-file)
  (write-picture (render-picture 320 200 (lambda (g)
                                           (fill-rect! g (linear-gradient '((0 . "lightskyblue") (1 . "white"))) 0 0 320 200)
                                           (fill-rounded-rect! g "gold" 230 30 50 50 25)
                                           (fill-rect! g "seagreen" 0 150 320 50)))))
(define ((draw-fitted p) g w h look)
  (define-values (wide high) (picture-size p))
  (define by (min 1 (/ w wide) (/ h high)))
  (draw-image-scaled! g p 0 0 (* by wide) (* by high)))
(define (open-picture-section)
  (define limit (signal 10000))
  (define opened (signal #f))     ; a picture, the size of one too large, 'none or, before the first, #f
  (define (open! from)
    (signal-set! opened (parameterize ([current-picture-limit (signal-ref limit)])
                          (or (read-picture from #:too-large cons) 'none))))
  (section "A picture file, read under a limit that you set"
           (row #:gap 12 #:align 'center
                (text "At most")
                (choice (map car limits) #:label (lambda (n) (cdr (assv n limits))) #:key 'limit #:name "Limit" #:selected limit
                        #:on-change (lambda (n) (signal-set! limit n)))
                (button "Open the sample" #:key 'open-sample #:action (lambda () (open! (sample-file))))
                (button "Open a file..." #:key 'open-file
                        #:action (lambda () (choose-file #f 'open (lambda (paths) (when paths (open! (car paths))))
                                                         #:filters '(("Pictures" ("*.png" "*.jpg" "*.jpeg" "*.gif" "*.bmp")))))))
           (text (signal-map (lambda (p)
                               (cond [(picture? p) (define-values (wide high) (picture-size p)) (format "Opened: ~a x ~a pixels" wide high)]
                                     [(pair? p) (format "Too large: it has ~a x ~a pixels" (car p) (cdr p))]
                                     [p "This file holds no picture"]
                                     [else "The sample has 320 x 200 pixels, which is 64,000"]))
                             opened)
                 #:key 'opened-text)
           (signal-view opened #:key 'opened (lambda (p) (if (picture? p) (canvas (draw-fitted p) #:name "The picture opened" #:width 160 #:height 100) (column))))))

;; Two files with the same numbers in them (rally #761). The second says that they are Display P3's, as a phone's photographs do: in parts named gAMA
;; and cHRM, which come after the 33 bytes a PNG file starts with.
(define plain-file (write-picture (render-picture 120 60 (lambda (g) (for ([colour '("#d2503c" "#3ca050" "#3c64d2")] [i (in-naturals)]) (fill-rect! g colour (* 40 i) 0 40 60))))))
(define p3-parts (hex-string->bytes "0000000467414d410000b18f0bfc6105000000206348524d00007a2600008084000109a000007d000000678400010d8800003a9800001770f1f8ca57"))
(define p3-file (bytes-append (subbytes plain-file 0 33) p3-parts (subbytes plain-file 33)))

;; A page as a scanner gives it, a picture far larger than it is shown (rally #759). It is made when it is first drawn.
(define scanned
  (delay
    (render-picture 640 830 #:scale 2
      (lambda (g)
        (fill-rect! g "white" 0 0 640 830)
        (fill-rect! g "steelblue" 60 50 300 26)
        (for ([y (in-range 110 780 15)] [i (in-naturals)] #:unless (= 9 (modulo i 10)))
          (call-with-translation g 60 y
            (lambda () (draw-text! g 520 15 "The tenant keeps the premises in good repair and gives notice of any defect at once" (hash 'font (font #:size 11) 'foreground "black")))))))))
(define ((draw-scanned wide) g w h look)
  (fill-rect! g "white" 0 0 w h)
  (draw-image-scaled! g (force scanned) 0 0 w h)
  (stroke-rect! g "gray" 1 0 0 w h))

;; A row for each guest. One more visit makes another item under the same key, whose row is made again and keeps what was typed
(struct guest (name visits) #:transparent)
(define (pictures-view)
  (define numbers (signal '(3 7 4 9 6)))
  (define guests (signal (list (guest "Ada" 1) (guest "Grace" 1) (guest "Alan" 1))))
  (define added (signal 0))
  (define amount (signal (car amounts)))
  (define (add!)
    (with-transaction (signal-update! added add1)
                      (signal-update! guests (lambda (l) (append l (list (guest (format "Guest ~a" (signal-ref added)) 1)))))))
  (scroll-area #:grow 1
    (column #:gap 16 #:padding 4 #:align 'start
      (section (format "Some of the ~a icons, at any size" (length (icon-names)))
               (apply row #:gap 6 #:key 'icons            ; some, and those for the toolbar of a text editor
                      (for/list ([n (in-list (append (take (icon-names) 10)
                                                     '(text-font text-font-size text-bold text-italic text-underline text-strikethrough text-color highlight
                                                       text-bullet-list text-number-list text-align-left text-align-center text-align-right text-line-spacing)))])
                        (image n #:size 20 #:tooltip (symbol->string n))))
               (apply row #:gap 12 #:align 'center (for/list ([s (in-list '(12 16 24 32 48))]) (image 'folder #:size s))))
      (section "A picture the application draws"
               (row #:gap 16 #:align 'end
                    ;; a new procedure for new numbers, so it is drawn again
                    (canvas (signal-map (lambda (_) (draw-bars numbers)) numbers) #:key 'bars #:foreground 'accent #:name "Five bars" #:width 240 #:height 90)
                    (button "Other numbers" #:key 'other #:action (lambda () (signal-update! numbers (lambda (l) (append (cdr l) (list (add1 (modulo (* 7 (car l)) 11))))))))))
      (open-picture-section)
      (section "Rows that come and go, each with what was typed in it"
               (keyed-view guests #:key guest-name #:gap 4
                           (lambda (g)
                             (define n (guest-name g))
                             (define (visit!) (signal-update! guests (lambda (l) (for/list ([x (in-list l)]) (if (equal? x g) (guest n (add1 (guest-visits g))) x)))))
                             (row #:gap 8 #:align 'center
                                  (text n #:width 70) (text (format "Visits: ~a" (guest-visits g)) #:width 70)
                                  (text-field "" #:name (string-append "Note for " n) #:placeholder "A note")
                                  (icon-button 'add #:name (string-append "One more visit of " n) #:action visit!)
                                  (icon-button 'dismiss #:name (string-append "Remove " n) #:action (lambda () (signal-update! guests (lambda (l) (remove g l))))))))
               (button "Add a row" #:key 'add #:action add!))
      (row #:gap 32 #:align 'start
           (section "One scanned page, at a quarter and an eighth of its size"
                    (row #:gap 16 #:align 'end
                         (for/list ([wide '(320 160)])
                           (canvas (draw-scanned wide) #:name (format "The page, ~a wide" wide) #:width wide #:height (* 83/64 wide)))))
           (section "The same numbers in two files"
                    (column #:gap 12
                            (for/list ([file (list plain-file p3-file)] [name '("Without a colour profile" "In Display P3")])
                              (column #:gap 4 (canvas (draw-fitted (read-picture file)) #:name name #:width 120 #:height 60) (text name))))))
      (section "Slow work, which the window does not wait for"
               (row #:gap 12 #:align 'center
                    (text "How many primes are below")
                    (choice amounts #:label words #:key 'amount #:name "Below" #:selected amount #:on-change (lambda (n) (signal-set! amount n)))
                    (task-view amount primes-below #:key 'primes
                               #:pending (lambda () (progress #:name "Counting" #:value #f #:width 100))
                               #:done (lambda (n) (text (format "~a" n)))
                               #:failed (lambda (e) (text (exn-message e) #:style-class 'error))))))))

(define (primes el) (map (lambda (t) (property t 'text)) (filter text? (element-descendants (part el 'primes)))))
(define pictures
  (page 'pictures "Pictures and tasks" #:icon 'eye #:about "Icons, a drawing of the application's own, a picture file under a limit, rows made from a list, and work on a thread of its own."
        #:view pictures-view
        #:exercise (exercise "Draw the bars for other numbers" (lambda (el r) (root-focus! r (part el 'other)) (lambda (i) (press! r 'enter))))
        #:checks
        (list
         (check "a drawing is made again when what it shows changes"
                (lambda (hl el)
                  (define before (pixels hl))
                  (click! hl (part el 'other))
                  (expect "another picture" (equal? before (pixels hl)) #f)))
         (check "a file's colour profile makes its colours others"
                (lambda (hl el)
                  (expect "the same picture" (equal? (read-picture plain-file) (read-picture p3-file)) #f)))
         (check "a picture over the limit is not opened, and one under it is"
                (lambda (hl el)
                  (click! hl (part el 'open-sample))
                  (expect "too large" (said el 'opened-text) "Too large: it has 320 x 200 pixels")
                  (expect "nothing shown" (canvas? (signal-view-child (part el 'opened))) #f)
                  (focus-on! hl (part el 'limit)) (headless-key! hl 'down)
                  (click! hl (part el 'open-sample))
                  (expect "opened" (said el 'opened-text) "Opened: 320 x 200 pixels")
                  (expect "shown" (canvas? (signal-view-child (part el 'opened))) #t)))
         (check "a row that stays keeps what was typed in it when others come and go"
                (lambda (hl el)
                  (define grace (part el "Grace"))
                  (define field (findf text-field? (element-children grace)))
                  (focus-on! hl field) (type! hl "call")
                  (click! hl (last (element-children (part el "Ada")))) (click! hl (part el 'add))
                  (expect "the same row" (part el "Grace") grace)
                  (expect "the note" (text-field-value field) "call")
                  (expect "the new one" (element-key (part el "Guest 1")) "Guest 1")))
         (check "a row whose guest came again shows it, and keeps what was typed"
                (lambda (hl el)
                  (define (field) (findf text-field? (element-children (part el "Alan"))))
                  (focus-on! hl (field)) (type! hl "seat 4")
                  (click! hl (findf icon-button? (element-children (part el "Alan"))))
                  (expect "the visits" (property (second (element-children (part el "Alan"))) 'text) "Visits: 2")
                  (expect "the note" (text-field-value (field)) "seat 4")))
         (check "slow work is done elsewhere, and its answer arrives"
                (lambda (hl el)
                  (wait-for hl "the primes below 1000" (lambda () (equal? (primes el) '("168"))))
                  (focus-on! hl (part el 'amount)) (headless-key! hl 'down)
                  (wait-for hl "the primes below a million" (lambda () (equal? (primes el) '("78498")))))))))

(define value-pages (list values-page pictures))
