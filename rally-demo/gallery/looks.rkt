#lang racket/base
;; The gallery's pages of looks: themes, effects, fills and masks (rally #658), shapes and colours (rally #774), and right-to-left text.
(require racket/contract/base racket/list racket/flonum (only-in racket/math exact-floor exact-round pi)
         "page.rkt" "../../rally/element.rkt" "../../rally/main.rkt" "../../rally/draw.rkt" (only-in "../../rally/test.rkt" element-theme rally-theme window-picture headless-frame! headless-key! headless-root high-contrast-theme root-focus! root-set-theme!) "../../rally/editor.rkt")
(provide (contract-out [look-pages (listof page?)]))

;; ---- themes -----------------------------------------------------------------------------------------

(define schemes '((light . "Light") (dark . "Dark") (high-contrast . "High contrast")))
(define densities '(compact normal touch))
(define accents '((#f . "Rally's own") ("#107C41" . "Green") ("#B4009E" . "Magenta")))

;; made once each: a theme is a value
(define made (make-hash))
(define (theme-of scheme density accent family #:os [os #f])
  (hash-ref! made (list scheme density accent family os)
             (lambda () (if os (rally-theme #:scheme scheme #:density density #:accent accent #:family family #:os os)
                            (rally-theme #:scheme scheme #:density density #:accent accent #:family family)))))

;; One of each control in a theme of its own, whatever the window's.
(define (sample scheme title theme)
  (column #:key scheme #:theme theme #:grow 1 #:gap 8 #:padding 12
          #:backdrop (lambda (el g w h) (fill-rect! g (theme-color (property el 'theme) 'window) 0 0 w h))
          (text title #:style-class 'subtitle)
          (text "Quieter text" #:style-class 'secondary)
          (row #:gap 4 (button "Button") (button "Main" #:style-class 'accent))
          (row #:gap 4 (button "Disabled" #:enabled? #f) (button "Disabled main" #:style-class 'accent #:enabled? #f)
               (icon-button 'save #:name "Save"))
          (checkbox "Checked" #:checked? #t)
          (choice '("Choice" "Another") #:name (string-append "Choice, " title))
          (text-field "Some text" #:name (string-append "Field, " title))
          (list-view #:grow 1 #:name (string-append "List, " title) #:columns '(("Name" #f))
                     #:source (list-source '("One" "Two, chosen" "Three")) #:selected "Two, chosen")))

(define (themes-view)
  (define density (signal 'compact)) (define accent (signal (car accents))) (define family (signal (car theme-families)))
  (define (theme scheme #:os [os #f])
    (signal-map (lambda (d a f) (theme-of scheme d (car a) f #:os os))
                density accent family #:equal? eq?))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (text "Theme") (choice theme-families #:label theme-family-name #:key 'family #:name "Theme" #:selected family #:on-change (lambda (f) (signal-set! family f)))
               (text "Room") (choice densities #:label (lambda (d) (string-titlecase (symbol->string d))) #:key 'density #:name "Room" #:selected density #:on-change (lambda (d) (signal-set! density d)))
               (text "Accent") (choice accents #:label cdr #:key 'accent #:name "Accent" #:selected accent #:on-change (lambda (a) (signal-set! accent a))))
          (apply row #:gap 0 #:grow 1
                 (for/list ([s (in-list schemes)]) (sample (car s) (cdr s) (theme (car s)))))
          (sample 'macos "macOS" (theme 'light #:os 'macos))))

;; text on ground, by WCAG's measure
(define (contrast t) (contrast-ratio (theme-color t 'text) (theme-color t 'window)))

(define themes
  (page 'themes "Themes" #:icon 'eye #:about "Each panel has a theme of its own, light, dark or of high contrast, which is the same in all of them. The window's theme is chosen above. The macOS panel is compact at 28, with a wide focus ring that touches the control."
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
         (check "another theme changes light and dark, and leaves high contrast as it is"
                (lambda (hl el)
                  (define (grounds) (for/list ([s (in-list schemes)]) (theme-color (element-theme (part el (car s))) 'window)))
                  (define before (grounds))
                  (focus-on! hl (part el 'family)) (headless-key! hl 'down)
                  (expect "the same" (map equal? (grounds) before) '(#f #f #t))))
         (check "a disabled button's label can be told from its ground"
                (lambda (hl el)
                  (for ([s (in-list schemes)])
                    (define t (element-theme (part el (car s))))
                    (expect (cdr s) (> (contrast-ratio (theme-color t 'text-disabled) (theme-color t 'control-disabled)) 1.8) #t))))
         (check "the macOS panel has the Mac's focus ring"
                (lambda (hl el)
                  (define t (element-theme (part el 'macos)))
                  (expect "width and gap" (map (lambda (m) (theme-metric t m)) '(focus-width focus-gap)) '(3 0))))
         (check "touch gives controls more height than compact"
                (lambda (hl el)
                  (define c (part el 'density))
                  (define b (findf text-field? (element-descendants (part el 'light))))
                  (define before (rect-h (element-bounds b)))
                  (focus-on! hl c) (headless-key! hl 'down) (headless-key! hl 'down)
                  (expect "taller" (> (rect-h (element-bounds b)) before) #t))))
        #:gaps (list (gap 24 "A side by side comparison with Avalonia"))))

;; ---- effects ----------------------------------------------------------------------------------------

(define deep (list (shadow #:y 16 #:blur 32) (shadow #:blur 4)))
(define glow (shadow #:blur 14 #:spread 2 #:color 'accent))
;; What fills a sample: a function of the theme, as an element's painter is.
(define ((filled paint) el g w h)
  (gfx-set-smoothing! g 'smoothed)
  (fill-rounded-rect! g (theme-value (element-theme el) paint) 0 0 w h 8)
  (gfx-set-smoothing! g 'aligned))
(define (card title sh)
  (column #:key title #:width 120 #:height 56 #:padding 8 #:shadow sh #:shadow-radius 8 #:backdrop (filled 'surface) (text title)))
(define (swatch title paint)
  (column #:key title #:gap 4 #:align 'start
          (column #:width 120 #:height 40 #:backdrop (filled paint))
          (text title #:style-class 'caption)))
(define (two-tone . more) (cons (cons 0 'accent) (append more (list (cons 1 'surface)))))

(define (effects-view)
  (define strength (signal 50))
  (define part (signal-map (lambda (v) (/ v 100)) strength))
  (column #:gap 20 #:padding 16 #:grow 1
          (section "Shadows"
                   (row #:gap 28 #:padding 8 (card "shadow-card" 'shadow-card) (card "shadow-flyout" 'shadow-flyout)
                        (card "Two of its own" deep) (card "The accent" glow)))
          (section "Gradients"
                   (row #:gap 28 #:padding 8
                        (swatch "From the left" (linear-gradient (two-tone) #:from 'left))
                        (swatch "From a corner" (linear-gradient (two-tone (cons 1/3 'success)) #:from 'top-left))
                        (swatch "Over 12 pixels" (linear-gradient (two-tone) #:from 'bottom #:length 12))
                        (swatch "From the middle" (radial-gradient (two-tone)))))
          (section "Opacity: a group is one picture, so what overlaps in it does not show through"
                   (row #:gap 28 #:padding 8 #:align 'center
                        (slider #:key 'strength #:width 200 #:name "Opacity" #:value strength #:on-change (lambda (v) (signal-set! strength v)))
                        (canvas (lambda (g w h look)
                                  (fill-rounded-rect! g (hash-ref look 'foreground) 0 0 60 40 6)
                                  (fill-rounded-rect! g (hash-ref look 'foreground) 30 15 60 40 6))
                                #:key 'group #:width 90 #:height 55 #:opacity part)
                        (button "A button" #:key 'faint #:opacity part)))
          (section "A path stroked, a clip of that path, and a turn"
                   (canvas (lambda (g w h look)
                             (define ink (hash-ref look 'foreground))
                             (define diamond (path '((move 22 4) (line 40 22) (line 22 40) (line 4 22) (close))))
                             (gfx-set-smoothing! g 'smoothed)
                             (call-with-transform g 22 22
                               (lambda ()
                                 (fill-rect! g ink 10 10 24 24)
                                 (stroke-path! g ink 2 diamond 0 0)
                                 (call-with-clip-path g diamond 0 0
                                   (lambda () (fill-rect! g ink 0 18 44 8))))
                               #:rotate 20))
                           #:key 'turned #:width 50 #:height 50))))

;; The colour at a place of an element, as the window shows it.
(define (colour-at hl el x y)
  (define b (element-absolute-bounds el))
  (define p (window-picture hl))
  (define-values (wide high pixels) (picture-pixels p))
  (define (pixel v) (exact-floor (* (picture-scale p) v)))
  (define at (* 4 (+ (pixel (+ (rect-x b) x)) (* wide (pixel (+ (rect-y b) y))))))
  (bytes->list (subbytes pixels at (+ at 3))))

(define effects
  (page 'effects "Effects" #:icon 'copy #:about "Shadows, gradients, opacity, a stroked path, a clip of a path, and a turn, by name from the theme or written where they are used."
        #:view effects-view
        #:exercise (exercise "Change the opacity of a group and a button"
                             (lambda (el r)
                               (root-focus! r (part el 'strength))
                               (lambda (i) (press! r (if (< (modulo i 40) 20) 'left 'right)))))
        #:checks
        (list
         (check "a shadow shows below its card, and in high contrast none does"
                (lambda (hl el)
                  (define c (part el "shadow-flyout"))
                  (define (below) (colour-at hl c 60 58))
                  (define (ground) (let ([w (parse-color (theme-color (element-theme el) 'window))]) (list (rgba-red w) (rgba-green w) (rgba-blue w))))
                  (expect "darker" (< (apply + (below)) (apply + (ground))) #t)
                  (root-set-theme! (headless-root hl) high-contrast-theme)
                  (headless-frame! hl)
                  (expect "the ground" (below) (ground))))
         (check "two boxes of one group are as strong where they overlap as where they do not"
                (lambda (hl el)
                  (define g (part el 'group))
                  (expect "one strength" (colour-at hl g 45 25) (colour-at hl g 15 20))))
         (check "at no opacity a control is not drawn, and it is there again above it"
                (lambda (hl el)
                  (define b (part el 'faint))
                  (define (row-of) (for/list ([x (in-range 2 60)]) (colour-at hl b x 14)))
                  (focus-on! hl (part el 'strength)) (headless-key! hl 'home)
                  (expect "one colour, the ground's" (length (remove-duplicates (row-of))) 1)
                  (headless-key! hl 'end)
                  (expect "the label" (> (length (remove-duplicates (row-of))) 1) #t)))
         (check "a turned path is drawn, and the canvas corner stays the ground"
                (lambda (hl el)
                  (define c (part el 'turned))
                  (expect "drawn" (not (equal? (colour-at hl c 22 22) (colour-at hl c 2 2))) #t))))))

;; ---- fills and masks --------------------------------------------------------------------------------

(define (fills-view)
  (column #:gap 20 #:padding 16 #:grow 1
          (section "Gradients between any two points, and ovals"
                   (row #:gap 28 #:padding 8
                        (swatch "Point to point" (linear-gradient (two-tone) #:from '(1/4 . 0) #:to '(1/2 . 1)))
                        (swatch "There and back" (linear-gradient (two-tone) #:from '(0 . 0) #:to '(1/8 . 1/4) #:spread 'reflect))
                        (swatch "An oval, turned" (radial-gradient (two-tone) #:radius '(1/2 . 1/4) #:rotate 20))
                        (swatch "From a focus" (radial-gradient (two-tone) #:focus '(1/4 . 1/3)))))
          (section "One star by either rule: what the lines go round, and what they go round an odd number of times"
                   (row #:gap 28 #:padding 8 (star 'nonzero) (star 'evenodd)))
          (section "What shows through a mask"
                   (row #:gap 28 #:padding 8 (canvas faded-lines #:key 'masked #:width 220 #:height 60)))))

;; Five lines from corner to corner, that go round the middle twice.
(define star-steps
  (append (for/list ([i (in-range 5)])
            (define a (* i 4/5 pi))
            (list (if (zero? i) 'move 'line) (+ 30 (* 28 (sin a))) (- 32 (* 28 (cos a)))))
          '((close))))
(define (star rule)
  (define its (path star-steps #:rule rule))
  (canvas (lambda (g w h look) (gfx-set-smoothing! g 'smoothed) (fill-path! g (hash-ref look 'foreground) its 0 0)) #:key rule #:width 60 #:height 60))
;; Lines that fade out to the right: a mask from white, which lets all show, to black, which lets nothing.
(define (faded-lines g w h look)
  (call-with-mask g (lambda () (fill-rect! g (linear-gradient '((0.4 . "white") (1 . "black")) #:from 'left) 0 0 w h)) 0 0 w h
    (lambda () (for ([y (in-list '(6 24 42))]) (fill-rounded-rect! g (hash-ref look 'foreground) 0 y w 10 5)))
    #:by 'lightness))

(define fills
  (page 'fills "Fills and masks" #:icon 'copy #:about "A gradient between any two points, a turned oval with a focus, a path filled by either rule, and a mask by lightness. A PDF and a printed page have the same."
        #:view fills-view
        #:checks
        (list
         (check "the evenodd rule leaves the middle of a star empty, and a mask lets less and less show"
                (lambda (hl el)
                  (define (at key x y) (colour-at hl (part el key) x y))
                  (expect "the middle" (list (equal? (at 'nonzero 30 32) (at 'nonzero 30 10)) (equal? (at 'evenodd 30 32) (at 'evenodd 1 1))) '(#t #t))
                  (define ground (at 'masked 1 1))
                  (define (apart x) (for/sum ([a (in-list (at 'masked x 11))] [b (in-list ground)]) (abs (- a b))))
                  (expect "weaker to the right" (> (apart 40) (apart 150) (apart 200) 0) #t))))))

;; ---- shapes and colours ------------------------------------------------------------------------------

(define (disc x y r)
  (define k (* r 0.5523))
  (path `((move ,(- x r) ,y) (curve ,(- x r) ,(- y k) ,(- x k) ,(- y r) ,x ,(- y r)) (curve ,(+ x k) ,(- y r) ,(+ x r) ,(- y k) ,(+ x r) ,y)
          (curve ,(+ x r) ,(+ y k) ,(+ x k) ,(+ y r) ,x ,(+ y r)) (curve ,(- x k) ,(+ y r) ,(- x r) ,(+ y k) ,(- x r) ,y) (close))))
(define strong "#3B82F6")     ; shows on a light ground and on a dark one
(define-values (left-disc right-disc) (values (disc 24 30 22) (disc 46 30 22)))
(define joined (list (cons 'union (path-union left-disc right-disc)) (cons 'intersect (path-intersect left-disc right-disc)) (cons 'subtract (path-subtract left-disc right-disc))))
(define (smooth draw) (lambda (g w h look) (gfx-set-smoothing! g 'smoothed) (draw g w h look)))
(define (joined-shape key)
  (canvas (smooth (lambda (g w h look)
                    (fill-path! g strong (cdr (assq key joined)) 0 0)
                    (for ([d (list left-disc right-disc)]) (stroke-path! g (hash-ref look 'foreground) 1 d 0 0 #:dash '(3 3)))))
          #:key key #:width 70 #:height 60))
(define wave (path '((move 6 50) (curve 40 -30 80 100 124 10))))
(define (arrows g w h look)
  (stroke-path! g (hash-ref look 'foreground) 1.5 wave 0 0)
  (for ([part (in-list '(1/5 1/2 4/5))])
    (define-values (x y degrees) (path-point wave (* part (path-length wave))))
    (call-with-transform g x y #:rotate degrees (lambda () (fill-path! g strong (path '((move -6 -5) (line 7 0) (line -6 5) (close))) x y)))))
;; twenty thousand places in a spiral of two arms
(define cloud
  (let ([made (make-pseudo-random-generator)])
    (parameterize ([current-pseudo-random-generator made])
      (random-seed 82)
      (for*/flvector ([i (in-range 20000)] [p (in-value (let ([far (* 62 (sqrt (random)))] [off (* 0.9 (- (random) (random)))])
                                                         (define a (+ (/ far 14) off (if (even? i) 0 pi)))
                                                         (list (+ 90 (* 1.35 far (cos a))) (+ 65 (* far (sin a))))))]
                                               [v (in-list p)])
        (exact->inexact v)))))
(define (dots g w h look) (draw-points! g (color-with-alpha strong 0.35) 1.6 cloud))
;; a hill as a net of triangles, coloured by its height
(define-values (net-places net-colours net-order)
  (let ()
    (define n 24)
    (define (height i j) (define-values (x y) (values (- (/ i n) 0.4) (- (/ j n) 0.5))) (exp (* -9.0 (+ (* x x) (* y y)))))
    (define low (parse-color "#2B3A8C")) (define high (parse-color "#FFD35C"))
    (define (between t) (define (mix f) (exact-round (+ (* (- 1 t) (f low)) (* t (f high))))) (rgba (mix rgba-red) (mix rgba-green) (mix rgba-blue)))
    (values
     (for*/flvector ([j (in-range (add1 n))] [i (in-range (add1 n))] [v (in-list (list (+ 8 (* 5.2 i) (* 2.0 j)) (- (+ 44 (* 3.2 j)) (* 38 (height i j)))))]) (exact->inexact v))
     (for*/vector ([j (in-range (add1 n))] [i (in-range (add1 n))]) (between (height i j)))
     (for*/vector ([j (in-range n)] [i (in-range n)] [k (in-list '(0 1 26 0 26 25))]) (+ (* j 25) i k)))))
(define (hill g w h look) (draw-triangles! g net-places net-colours net-order))
(define (marked g w h look)
  (fill-rounded-rect! g "white" 0 0 w h 6)
  (draw-text-layout! g (lay-out-text (list (styled-run "Marked text" (font #:size 20 #:weight 'bold) "black"))) 12 14)
  (call-with-blend g 'multiply 8 13 128 28 (lambda () (fill-rounded-rect! g "#FFE94A" 8 13 128 28 4))))
(define inks (for/list ([c (in-list '("#FFFF00" "#FF00FF" "#00FFFF"))] [d (in-list (list (disc 28 40 22) (disc 52 40 22) (disc 40 22 20)))]) (cons c d)))
(define (three-inks g w h look)
  (fill-rounded-rect! g "white" 0 0 w h 6)
  (for ([i (in-list inks)]) (call-with-blend g 'multiply 0 0 w h (lambda () (fill-path! g (car i) (cdr i) 0 0)))))
(define (card-turned g w h look)
  (call-with-corners g 0 0 120 80 '(8 . 4) '(112 . 16) '(112 . 56) '(8 . 68)
    (lambda ()
      (fill-rounded-rect! g strong 0 0 120 80 8)
      (for ([line (in-list '("Seen from" "the side"))] [y (in-list '(14 40))])
        (draw-text-layout! g (lay-out-text (list (styled-run line (font #:size 20 #:weight 'bold) "white"))) 12 y)))))
(define wheel (for/list ([c (in-list '("#FF3B30" "#FFCC00" "#34C759" "#00B8D4" "#5856D6" "#FF2D95" "#FF3B30"))] [i (in-naturals)]) (cons (/ i 6) c)))
(define (round-gradient g w h look) (stroke-path! g (sweep-gradient wheel #:mix 'oklab) 14 (disc 36 36 26) 0 0))
(define blue-yellow '((0 . "#0033FF") (1 . "#FFE600")))
(define (two-mixes g w h look)
  (fill-rect! g (linear-gradient blue-yellow #:from 'left) 0 2 w 30)
  (fill-rect! g (linear-gradient blue-yellow #:from 'left #:mix 'oklab) 0 38 w 30))

(define (labelled label key draw w h) (column #:gap 6 (canvas (smooth draw) #:key key #:width w #:height h) (text label)))
(define (shapes-view)
  (column #:gap 14 #:padding 12 #:grow 1
          (section "One shape of two: joined, what both have, cut out; and arrows placed along a curve"
                   (row #:gap 24 #:padding 4 (joined-shape 'union) (joined-shape 'intersect) (joined-shape 'subtract) (canvas (smooth arrows) #:key 'along #:width 130 #:height 60)))
          (section "Much at once"
                   (row #:gap 24 #:padding 4 (labelled "20,000 points" 'points dots 180 130) (labelled "1,152 triangles" 'triangles hill 190 130)))
          (section "Colours that meet, a picture seen from the side, and gradients"
                   (row #:gap 20 #:padding 4
                        (labelled "A marker" 'marked marked 150 72) (labelled "Three inks" 'inks three-inks 80 72) (labelled "Corners elsewhere" 'corners card-turned 120 72)
                        (labelled "Round a point" 'round round-gradient 72 72) (labelled "Mixed plainly, and by eye" 'mixes two-mixes 160 72)))))

(define shapes
  (page 'shapes "Shapes and colours" #:icon 'grid #:about "Paths joined, cut and followed, thousands of points and triangles in one call, blend modes, a picture seen from the side, and gradients round a point or mixed as colours look."
        #:view shapes-view
        #:checks
        (list
         (check "a marker leaves black letters black, and two inks make a third"
                (lambda (hl el)
                  (define (at key x y) (colour-at hl (part el key) x y))
                  (expect "yellow on white" (at 'marked 10 20) '(255 233 74))
                  (expect "yellow and magenta" (at 'inks 40 46) '(255 0 0))))
         (check "what is cut out shows the ground"
                (lambda (hl el)
                  (define (at key x y) (colour-at hl (part el key) x y))
                  (expect "in the right disc" (list (equal? (at 'union 55 30) (at 'union 1 1)) (equal? (at 'subtract 55 30) (at 'subtract 1 1))) '(#f #t)))))))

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
                  (focus-on! hl f) (headless-key! hl 'home) (type! hl "\u05D0")
                  (expect "at the start" (string-ref (text-field-value f) 0) #\u05D0)
                  (expect "shared" (text-field-value (part el '(ltr field))) (text-field-value f))))
         (check "Left goes on through a line of Hebrew, English and Arabic, and into the next"
                (lambda (hl el)
                  (define v (part el '(ltr text)))
                  (focus-on! hl v) (text-view-select! v 0 0)
                  (define seen (for/list ([_ (in-range 60)]) (headless-key! hl 'left) (let-values ([(a c) (text-view-selection v)]) c)))
                  (expect "the next line" (> (apply max seen) (string-length mixed)) #t))))))

(define look-pages (list themes effects fills shapes rtl))
