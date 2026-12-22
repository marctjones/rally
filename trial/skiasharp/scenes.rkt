#lang racket/base
;; TRIAL: the same scenes for both libraries, 1200 x 800 units at scale 2, as Rally's display lists. The boxes are one list; text is
;; laid out by the library that will draw it, since each can only draw its own.
;;   (use! 'ours) or (use! 'sharp)          first, before anything of Rally's theme is loaded
;;   (scene 'plain) -> list                 plain mixed cards glass controls effects right-to-left
;;   (lay string font [width])              a shaped paragraph; (row-list i) (scroll-ops offset)
(require racket/list racket/runtime-path "../../font.rkt" "../../paint.rkt" "../../color.rkt" "../../private/shaped-text.rkt" "../../private/drawing-backend.rkt" "../../private/current-backend.rkt")
(provide use! scene scene-names lay lay-runs W H SCALE backend scroll-ops scroll-row-high paragraph inter paras mixed-runs)
(define-runtime-path here ".")
(define W 1200) (define H 800) (define SCALE 2)
(define inner #f) (define seen '())
(define (backend) inner)
(define (use! name)
  (set! inner (if (eq? name 'ours) (begin (use-drawing-backend! 'skia) (current-drawing-backend)) (dynamic-require (build-path here "backend.rkt") 'sharp-backend)))
  ;; what Rally paints is kept as it goes by, for the scenes made of real controls
  (define kept
    (struct-copy drawing-backend inner
                 [make-frame (lambda (w h s t? kinds [before #f])
                               (define f ((drawing-backend-make-frame inner) w h s t? '()))
                               (set! held (cons f held))
                               (struct-copy frame f [backend kept]))]
                 [paint (lambda (f ops clear) (set! seen ops) ((drawing-backend-paint inner) f ops clear))]))
  (current-drawing-backend kept)
  (add-font-file! (build-path here 'up 'up "fonts" "Inter-Regular.ttf") "Inter")
  (add-font-file! (build-path here 'up 'up "fonts" "Inter-SemiBold.ttf") "Inter"))

(define (inter size [weight 400]) (font #:family '("Inter") #:size size #:weight weight))
(define (lay-runs runs [width #f] [dir 'auto])
  (define-values (rtl? lines handle) ((drawing-backend-shape inner) runs width dir 0))
  (values (shaped-text runs width dir 0 (drawing-backend-name inner) handle) lines))
(define (lay s f [width #f]) (lay-runs (list (run-in-ink (styled-run s f "black") #f)) width))
(define (high lines) (let ([l (last lines)]) (+ (layout-line-top l) (layout-line-height l))))

;; ---- text ----------------------------------------------------------------------------------------------
(define words #("the" "agreement" "of" "each" "party" "shall" "remain" "in" "force" "until" "notice" "is" "given" "under" "section" "and" "any" "licence" "granted" "here" "may" "not" "be" "assigned" "without" "written" "consent" "which" "office" "affix" "first" "waiver" "terms" "AVAILABLE" "To" "Yet"))
(define (paragraph seed n)
  (define-values (out _) (for/fold ([out '()] [r seed]) ([i n]) (define r2 (modulo (+ (* r 1103515245) 12345) 2147483648)) (values (cons (vector-ref words (modulo (quotient r2 65536) (vector-length words))) out) r2)))
  (apply string-append (add-between (reverse out) " ")))
(define (paras n [seed 1] [size 14]) (for/list ([i n]) (list (styled-run (paragraph (+ seed (* 7919 i)) 90) (inter size) "black"))))
(define (r text [f (inter 14)] [c "black"] #:under [u #f]) (styled-run text f c #:underline? u))
(define (mixed-runs i)
  (case (modulo i 5)
    [(0) (list (r "Heading of a contract " (inter 22 600) "navy") (r "with a tail in a smaller size, " (inter 13)) (r "underlined words" (inter 14) "darkred" #:under #t) (r " and more of the sentence after them, long enough that it has to wrap at the edge of the page.") (r (format " ~a" i)))]
    [(1) (list (r (format "~a English beside العربية في منتصف السطر ثم English again, and numbers 1234 inside نص عربي طويل بما يكفي ليلتف على السطر التالي من الصفحة." i)))]
    [(2) (list (r (format "~a 日本語の文章はスペースなしで続くので、行はどこでも折り返すことができます。漢字とかなが混ざった長い段落で、Latin words も入っています。契約の条件は書面で通知するものとする。" i)))]
    [(3) (list (r (format "~a Emoji 🎉🚀👩‍💻 beside text ❤️ and flags 🇫🇷🇯🇵, with " i)) (r "monospaced code() " (font #:family 'monospace #:size 13) "darkgreen") (r "and serif words " (font #:family 'serif #:size 16 #:slant 'italic)) (r "in one line that goes on until it wraps to the next."))]
    [else (list (r (format "~a עברית עם מספרים 42 ועם English בתוך המשפט, וגם Ελληνικά, Русский текст and हिन्दी पाठ in the same paragraph." i)))]))
(define (page-of paragraphs)
  (cons (vector 'fill-rect "white" 0 0 W H)
        (let loop ([ps paragraphs] [x 20] [y 16])
          (if (null? ps) '()
              (let-values ([(t lines) (lay-runs (car ps) 560)])
                (define h (high lines))
                (cond [(and (> (+ y h) H) (= x 20)) (loop ps 610 16)]
                      [(> (+ y h) H) '()]
                      [else (cons (vector 'text t #f x y "black") (loop (cdr ps) x (+ y h 8)))]))))))

;; ---- boxes ---------------------------------------------------------------------------------------------
(define soft (list (shadow #:y 1 #:blur 3 #:color (rgba 0 0 0 0.2)) (shadow #:y 8 #:blur 24 #:color (rgba 0 0 0 0.15))))
(define (label s size weight) (let-values ([(t _) (lay s (inter size weight))]) t))
(define (cards)
  (append
   (list (vector 'fill-rect (linear-gradient '((0 . "whitesmoke") (1 . "lavender")) #:from 'top) 0 0 W H))
   (append*
    (for*/list ([row 6] [col 6])
      (define x (+ 16 (* col 196))) (define y (+ 16 (* row 130))) (define n (+ (* row 6) col))
      (append
       (list (vector 'shadow soft x y 180 112 10)
             (vector 'fill-rounded-rect "white" x y 180 112 10)
             (vector 'stroke-rounded-rect "lightgray" 1 x y 180 112 10)
             (vector 'text (label (format "Document ~a" n) 15 600) #f (+ x 12) (+ y 8) "black")
             (vector 'text (label (format "Changed ~a days ago" (+ 2 n)) 12 400) #f (+ x 12) (+ y 30) "dimgray")
             (vector 'stroke-line "gainsboro" 1 (+ x 12) (+ y 52) (+ x 168) (+ y 52)))
       (append* (for/list ([b 2])
                  (define bx (+ x 12 (* b 80)))
                  (list (vector 'fill-rounded-rect (if (= b 0) (linear-gradient '((0 . "royalblue") (1 . "mediumblue")) #:from 'top) "whitesmoke") bx (+ y 74) 72 26 6)
                        (vector 'stroke-rounded-rect "silver" 1 bx (+ y 74) 72 26 6)
                        (vector 'text (label (if (= b 0) "Open" "Share") 13 400) #f (+ bx 18) (+ y 78) (if (= b 0) "white" "black"))))))))))
(define (glassy) (append (cards) (list (vector 'glass 0 0 W 56 0 20 1.4 (rgba 255 255 255 0.6)) (vector 'glass 380 230 440 320 14 20 1.4 (rgba 255 255 255 0.6)))))

;; ---- scrolling: rows of a list, each with its own text. Rows that come into view are laid out then --------
(define scroll-row-high 24)
(define rows (make-hasheqv))
(define (row-text i) (hash-ref! rows i (lambda () (define-values (t _) (lay (format "Row ~a: ~a" i (paragraph i 14)) (inter 14))) t)))
(define (scroll-ops offset)
  (define first-row (quotient offset scroll-row-high))
  (list (vector 'fill-rect "white" 0 0 W H)
        (vector 'clip 0 0 W H
                (list (vector 'translate 0 (- offset)
                              (append* (for/list ([i (in-range first-row (+ first-row 2 (quotient H scroll-row-high)))])
                                         (define y (* i scroll-row-high))
                                         (list* (vector 'text (row-text i) #f 34 (+ y 3) "black") (vector 'fill-rounded-rect "lightsteelblue" 8 (+ y 4) 16 16 4)
                                                (if (even? i) (list (vector 'stroke-line "gainsboro" 1 0 y W y)) '())))))))))

;; ---- real controls: pages of Rally's gallery, painted by Rally --------------------------------------------
(define gallery (build-path here 'up 'up "demo" "gallery.rkt"))
(define page-module (build-path here 'up 'up "demo" "gallery" "page.rkt"))
(define headless (build-path here 'up 'up "host" "headless.rkt"))
(define theme (build-path here 'up 'up "theme" "default.rkt"))
(define (gallery-page id)
  (define p (for/first ([p (in-list (dynamic-require gallery 'gallery-pages))] #:when (eq? ((dynamic-require page-module 'page-id) p) id)) p))
  (define hl ((dynamic-require headless 'make-headless) (((dynamic-require page-module 'page-view) p)) #:width W #:height H #:scale SCALE #:theme (dynamic-require theme 'light-theme)))
  (set! seen '())
  ((dynamic-require headless 'headless-paint-all!) hl)
  (set! held (cons hl held))
  seen)
(define held '())

(define scene-names '(plain mixed cards glass kit controls effects right-to-left))
(define (scene name)
  (case name
    [(plain) (page-of (paras 40))]
    [(mixed) (page-of (for/list ([i 60]) (mixed-runs i)))]
    [(cards) (cards)] [(glass) (glassy)]
    [else (gallery-page name)]))
