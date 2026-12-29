#lang racket/base
;; A theme picker: a small picture of each theme, light on one half and dark on the other, with its name.
;;
;;   (define chosen (setting 'theme 'rally))
;;   (theme-picker #:value chosen #:on-change (lambda (id) (signal-set! chosen id)))
;;   (open-window view #:follow-appearance (lambda (look) (system-theme look #:family (or (find-theme-family (signal-ref chosen)) rally-family))))
;;
;; What it takes and gives is a theme family's id, which can be kept among a program's settings. It is a radio group: one
;; stop for Tab, at the chosen one, where the arrows choose.
(require racket/contract/base racket/promise "../rally/main.rkt" "../rally/draw.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide theme-picker)

(define wide 96) (define high 60)

;; Of each half its window, a page on it, two lines of text and a button. The themes are made when it is first drawn.
(define (preview family)
  (define (half scheme left)
    (define made (delay (fluent-theme #:family family #:scheme scheme)))
    (lambda (g)
      (define t (force made))
      (define (color role) (theme-color t role))
      (define r (theme-metric t 'radius-md))
      (call-with-clip g left 0 (/ wide 2) high (lambda () (fill-rounded-rect! g (color 'window) 0 0 wide high 6)))
      (fill-rounded-rect! g (color 'surface) (+ left 6) 8 (- (/ wide 2) 12) (- high 16) r)
      (stroke-rounded-rect! g (color 'stroke) 1 (+ left 6.5) 8.5 (- (/ wide 2) 13) (- high 17) r)
      (fill-rounded-rect! g (color 'text) (+ left 12) 15 20 3 1.5)
      (fill-rounded-rect! g (color 'text-2) (+ left 12) 22 14 3 1.5)
      (fill-rounded-rect! g (color 'accent) (+ left 12) 34 24 11 (min r 5.5))))
  (define light! (half 'light 0))
  (define dark! (half 'dark (/ wide 2)))
  (canvas (lambda (g w h look)
            (gfx-set-smoothing! g 'smoothed)   ; aligned, the outline would end a pixel short of the ground
            (light! g)
            (dark! g)
            (stroke-rounded-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1) 6)
            (gfx-set-smoothing! g 'aligned))
          #:width wide #:height high #:border 'stroke-strong))

(define-control theme-picker stack-type #:without '(orientation roving role)
  (properties [value 'rally #:contract (or/c symbol? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> symbol? any)))]
              [families theme-families #:contract (listof theme-family?)]
              [gap 4 #:contract (>=/c 0)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define gap (hash-ref opts '#:gap))
    (pass wrap-row #:role 'radio-group #:roving 'horizontal #:name (kit-word 'themes) #:gap gap #:line-gap gap
          (for/list ([f (in-list (hash-ref opts '#:families))])
            (define id (theme-family-id f))
            (button (column #:gap 4 #:padding 6 #:align 'center (preview f) (text (theme-family-name f)))
                    #:key id #:name (theme-family-name f) #:style-class 'subtle #:role 'radio-button #:toggle? #t #:padding-x 0
                    #:checked? (signal-map (lambda (now) (eq? now id)) current)
                    #:on-change (lambda (_) (choose! id)))))))
