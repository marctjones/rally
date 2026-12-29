#lang racket/base
;; The gallery's page of lines and of lettering in a drawing: how a line ends and turns and what it is broken into (rally #491), raised,
;; lowered and struck text (#492), and a line under text in a colour of its own (#519).
(require racket/contract/base racket/list (only-in racket/math exact-floor)
         "page.rkt" "../../rally/main.rkt" "../../rally/editor.rkt" "../../rally/element.rkt" "../../rally/draw.rkt"
         (only-in "../../rally/test.rkt" element-theme headless-picture))
(provide (contract-out [stroke-pages (listof page?)]))

;; A row of samples of one kind, each drawn with its name under it. A sample is (cons title draw), draw being called as (draw g ink).
(define (samples key wide high all)
  (row #:gap 20
       (for/list ([s (in-list all)])
         (column #:key (car s) #:gap 4 #:align 'start
                 (canvas (lambda (g w h look) (gfx-set-smoothing! g 'smoothed) ((cdr s) g (hash-ref look 'foreground)))
                         #:key (list key (car s)) #:width wide #:height high)
                 (text (car s) #:style-class 'caption)))))

(define corner (path '((move 12 40) (line 32 12) (line 52 40))))
(define curve (path '((move 8 40) (curve 60 -30 90 90 150 12))))
(define ((line-with . more) g ink) (apply-line g ink more))
(define (apply-line g ink more)
  (define-values (cap dash) (values (car more) (cadr more)))
  (stroke-line! g ink 8 12 12 88 12 #:cap cap #:dash dash))

(define body (font #:size 16))
(define (written . parts) (lambda (g ink) (draw-text-layout! g (lay-out-text (for/list ([p (in-list parts)]) (if (procedure? p) (p ink) (styled-run p body ink)))) 0 4)))
(define ((raised s) ink) (styled-run s body ink #:baseline 'raised))
(define ((lowered s) ink) (styled-run s body ink #:baseline 'lowered))

(define document (text-document "A mispelled word has a wave under it and keeps its color, in a liink too."))
(define (range-of s) (car (text-find-all (editor-state-text document) s)))
(define misspelled (range-of "mispelled"))
(define link (range-of "liink"))
(define marks (decoration-set (list (style-range (car misspelled) (cdr misspelled) 'error)
                                    (style-range (car link) (cdr link) 'link)
                                    (style-range (car link) (cdr link) 'error #:priority 1))))

(define (strokes-view)
  (column #:gap 20 #:padding 16 #:grow 1
          (section "The style error: in a label, and in a text"
                   (text #:key 'label (list "One " (text-span "mispelled" 'error) " word, and " (text-span "struck" (text-style #:strike 'line)) " text."))
                   (text-view document #:key 'view #:name "A text with mistakes" #:width 560 #:height 40 #:read-only? #t #:decorations marks))
          (row #:gap 36
               (section "How a line ends; dots"
                        (samples 'ends 100 24 (list (cons "Butt" (line-with 'butt #f)) (cons "Round" (line-with 'round #f)) (cons "Square" (line-with 'square #f))
                                                    (cons "Dots" (line-with 'round '(0 15))))))
               (section "How it turns"
                        (samples 'corners 64 52
                                 (for/list ([title+join (in-list '(("Miter" . miter) ("Round" . round) ("Bevel" . bevel)))])
                                   (cons (car title+join) (lambda (g ink) (stroke-path! g ink 10 corner 0 0 #:join (cdr title+join))))))))
          (section "Dashes along a curve"
                   (samples 'dashes 160 52
                            (list (cons "8 on, 5 off" (lambda (g ink) (stroke-path! g ink 2 curve 0 0 #:dash '(8 5))))
                                  (cons "A dash and a dot" (lambda (g ink) (stroke-path! g ink 3 curve 0 0 #:dash '(12 6 0 6) #:cap 'round)))
                                  (cons "Fine" (lambda (g ink) (stroke-path! g ink 1 curve 0 0 #:dash '(2 2)))))))
          (section "Text in a drawing"
                   (samples 'text 130 30
                            (list (cons "Raised" (written "x" (raised "2") " + y" (raised "2") ", a note" (raised "12")))
                                  (cons "Lowered" (written "H" (lowered "2") "O, CO" (lowered "2")))
                                  (cons "Struck" (written "was " (lambda (ink) (styled-run "40" body ink #:strike? #t)) " now 30"))
                                  (cons "A wave" (written (lambda (ink) (styled-run "In its own ink" body ink #:underline 'wavy))))
                                  (cons "Raised by 6" (written "up" (lambda (ink) (styled-run "wards" body ink #:baseline 6)))))))))

;; the colours of an element's pixels, as the window shows them
(define (colours hl el)
  (define b (element-absolute-bounds el))
  (define p (headless-picture hl))
  (define k (picture-scale p))
  (define-values (wide high pixels) (picture-pixels p))
  (for*/list ([y (in-range (exact-floor (* k (rect-y b))) (min high (exact-floor (* k (rect-bottom b)))))]
              [x (in-range (exact-floor (* k (rect-x b))) (min wide (exact-floor (* k (rect-right b)))))])
    (define at (* 4 (+ x (* wide y))))
    (list (bytes-ref pixels at) (bytes-ref pixels (+ at 1)) (bytes-ref pixels (+ at 2)))))
(define (red? c) (and (> (car c) (+ 40 (cadr c))) (> (car c) (+ 40 (caddr c)))))
(define (has? hl el role)
  (define c (parse-color (theme-color (element-theme el) role)))
  (and (member (list (rgba-red c) (rgba-green c) (rgba-blue c)) (colours hl el)) #t))

(define strokes
  (page 'strokes "Lines and lettering" #:icon 'edit
        #:about "How drawn lines end, turn and are broken into dashes, raised, lowered and struck text in a drawing, and a red wave under a word that keeps its color."
        #:view strokes-view
        #:checks
        (list
         (check "each sample is drawn, and no two of a kind alike"
                (lambda (hl el)
                  (for ([kind (in-list '((ends "Butt" "Round" "Square" "Dots") (corners "Miter" "Round" "Bevel") (dashes "8 on, 5 off" "A dash and a dot" "Fine")
                                         (text "Raised" "Lowered" "Struck" "A wave" "Raised by 6")))])
                    (define shots (for/list ([title (in-list (cdr kind))]) (colours hl (part el (list (car kind) title)))))
                    (expect "different pictures" (check-duplicates shots) #f)
                    (for ([s (in-list shots)]) (expect "something drawn" (> (length (remove-duplicates s)) 1) #t)))))
         (check "a word with a mistake has a red wave, and letters in the text's color"
                (lambda (hl el)
                  (for ([key (in-list '(label view))])
                    (expect "the wave" (and (ormap red? (colours hl (part el key))) #t) #t)
                    (expect "the letters" (has? hl (part el key) 'text) #t)))))))

(define stroke-pages (list strokes))
