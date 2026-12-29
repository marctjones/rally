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
;;
;; Made of Rally's public names alone (rally #635): a program that wants it copies this file.
(require racket/contract/base "../../rally/main.rkt" "../../rally/system.rkt" "../../rally/draw.rkt" "../../rally/element.rkt")
(provide accent-picker theme-preview
         (contract-out
          [accented-theme (->* (system-look? (or/c #f color/c)) (#:density (or/c 'compact 'normal 'touch)) theme?)]))

(define (default-accents)
  (for/list ([name (in-list '("Red" "Orange" "Green" "Teal" "Blue" "Purple" "Pink" "Brown"))]
             [hex (in-list '("#C50F1F" "#D83B01" "#107C10" "#038387" "#0F6CBD" "#5C2E91" "#C239B3" "#8E562E"))])
    (cons name hex)))

;; The value as a signal, and what a person's choice calls: a signal that was given is the application's to set, one of its own it sets.
(define (choosing given on-change)
  (define current (if (signal? given) given (signal given)))
  (values current
          (lambda (v)
            (unless (equal? v (signal-peek current))
              (unless (signal? given) (signal-set! current v))
              (when on-change (on-change v))))))

(define (hex-of c) (color->hex (parse-color c)))
(define ((draw-swatch color) g w h look)
  (fill-rounded-rect! g color 0 0 w h 4)
  (stroke-rounded-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1) 4))
;; A radio group of colours: a name, the value it stands for and the colour to show, for each.
(define (swatches entries chosen choose!)
  (wrap-row #:role 'radio-group #:roving 'horizontal #:name "Colors" #:gap 2 #:line-gap 2 #:width 180
            (for/list ([e (in-list entries)])
              (define-values (name value color) (apply values e))
              (button (canvas (draw-swatch color) #:width 20 #:height 20 #:border 'text-2)
                      #:name name #:tooltip name #:style-class 'subtle #:role 'radio-button #:toggle? #t #:min-width 0 #:padding-x 3
                      #:checked? (signal-map (lambda (now) (equal? now value)) chosen)
                      #:on-change (lambda (_) (choose! value))))))

(define-control accent-picker stack-type #:without '(orientation)
  (properties [value #f #:contract (or/c #f color/c)]
              [on-change #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
              [colors #f #:contract (or/c #f (listof (cons/c string? color/c)))]
              [usual #f #:contract (or/c #f color/c)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define chosen (signal-map (lambda (c) (and c (hex-of c))) current))
    (pass column #:role 'group
          (swatches (cons (list "Usual" #f (or (hash-ref opts '#:usual) (theme-color light-theme 'accent)))
                          (for/list ([c (in-list (or (hash-ref opts '#:colors) (default-accents)))])
                            (define hex (hex-of (cdr c)))
                            (list (car c) hex hex)))
                    chosen choose!))))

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

;; The theme's own ground and edge, behind the preview
(define (paint-ground el g w h)
  (define (color name) (theme-color (element-theme el) name))
  (fill-rounded-rect! g (color 'window) 0 0 w h 8)
  (stroke-rounded-rect! g (color 'stroke) 1 0.5 0.5 (- w 1) (- h 1) 8))

(define-control theme-preview stack-type #:without '(orientation theme backdrop)
  (properties [gap 8 #:contract (>=/c 0)] [padding 12 #:contract (>=/c 0)])
  (lambda (opts pass theme . children)
    (pass column #:theme theme #:role 'group #:name "Preview" #:backdrop paint-ground
          #:gap (hash-ref opts '#:gap) #:padding (hash-ref opts '#:padding)
          (if (null? children) (sample) children))))
(define (sample)
  (list (text "Preview" #:style-class 'subtitle)
        (checkbox "An option" #:checked? #t)
        (switch "An option" #:checked? #t)
        (progress #:name "Progress" #:value 0.6)
        (row #:gap 6 (button "Back") (button "Next" #:style-class 'accent))))
