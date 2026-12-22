#lang racket/base
;; An accent picker (#362): the colour that a program's main buttons, marks and selections have. And a preview of a theme.
;;
;;   (define accent (setting 'accent #f))                          #f: the usual one
;;   (define theme (signal-map (lambda (c) (accented-theme look c)) accent #:equal? eq?))
;;   (accent-picker #:value accent #:on-change (lambda (hex) (signal-set! accent hex)))
;;   (theme-preview theme)
;;
;; A theme is a value, and every element takes one for itself and all in it: the preview is a column of ordinary controls
;; with a #:theme, and so can the program's window be.
(require racket/contract/base "../main.rkt" "../draw.rkt" "../element.rkt" "words.rkt" "private/parts.rkt" "private/swatches.rkt")
(provide accent-picker theme-preview
         (contract-out
          [accented-theme (->* (system-look? (or/c #f color/c)) (#:density (or/c 'compact 'normal 'touch)) theme?)]))

(define (default-accents)
  (for/list ([name (in-list '(red orange green teal blue purple pink brown))]
             [hex (in-list '("#C50F1F" "#D83B01" "#107C10" "#038387" "#0F6CBD" "#5C2E91" "#C239B3" "#8E562E"))])
    (cons (kit-word name) hex)))

(define accent-picker
  (control-procedure 'accent-picker stack-type #:without '(orientation)
    (properties [value #f #:contract (or/c #f color/c)]
                [on-change #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
                [colors #f #:contract (or/c #f (listof (cons/c string? color/c)))]
                [usual #f #:contract (or/c #f color/c)])
    (lambda (opts pass)
      (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
      (define chosen (signal-map (lambda (c) (and c (hex-of c))) current))
      (pass column #:role 'group
            (swatches (cons (list (kit-word 'usual) #f (or (hash-ref opts '#:usual) (theme-color light-theme 'accent)))
                            (for/list ([c (in-list (or (hash-ref opts '#:colors) (default-accents)))])
                              (define hex (hex-of (cdr c)))
                              (list (car c) hex hex)))
                      chosen choose!)))))

;; The theme the desktop asks for, with this accent in place of its own. system-theme sees to it that text on it can be
;; read, and leaves high contrast as it is.
(define (accented-theme look accent #:density [density 'compact])
  (system-theme
   (cond
     [accent
      (define c (parse-color accent))
      (make-system-look #:scheme (system-look-scheme look) #:high-contrast? (system-look-high-contrast? look)
                        #:accent (string-upcase (color->hex (rgba (rgba-red c) (rgba-green c) (rgba-blue c) 1.0)))
                        #:font-face (system-look-font-face look) #:text-scale (system-look-text-scale look)
                        #:reduced-motion? (system-look-reduced-motion? look))]
     [else look])
   #:density density))

(define theme-preview
  (control-procedure 'theme-preview stack-type #:without '(orientation theme backdrop)
    (properties [gap 8 #:contract (>=/c 0)] [padding 12 #:contract (>=/c 0)])
    (lambda (opts pass theme . children)
      (pass column #:theme theme #:role 'group #:name (kit-word 'preview) #:backdrop (ground #:fill 'window #:line 'stroke #:radius 8)
            #:gap (hash-ref opts '#:gap) #:padding (hash-ref opts '#:padding)
            (if (null? children) (sample) children)))))
(define (sample)
  (list (text (kit-word 'preview) #:style-class 'subtitle)
        (checkbox (kit-word 'an-option) #:checked? #t)
        (switch (kit-word 'an-option) #:checked? #t)
        (progress #:name (kit-word 'progress) #:value 0.6)
        (row #:gap 6 (button (kit-word 'back)) (button (kit-word 'next) #:style-class 'accent))))
