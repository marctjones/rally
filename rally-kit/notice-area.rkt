#lang racket/base
;; Notices (#362): a short message about what was just done, with a button that takes it back, which leaves by itself.
;;
;;   (define said (signal #f))
;;   (notice-area said page #:on-dismiss (lambda () (signal-set! said #f)))
;;   (signal-set! said (notice "3 letters deleted" #:undo put-them-back))
;;   (notice "The letter could not be sent" #:kind 'error)      a screen reader says it at once; the others when it has said what it is saying
;;
;; It lies over the lower edge of the page, which keeps its room and stays in use. There is one at a time: the next takes
;; the place of the one shown. It never takes the focus, and a screen reader says it. It stays longer while the
;; pointer or the focus is on it. What it offers must be found elsewhere too, as Undo is in the Edit menu, since it goes.
;;
;; An element of its own because no panel lays one child over another and leaves what is beside it to the pointer.
(require racket/contract/base racket/match "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide notice-area
         (contract-out
          [notice (->* (string?) (#:undo (or/c #f (-> any)) #:time (or/c #f (>/c 0)) #:kind notice-kind/c) notice?)]
          [notice? (-> any/c boolean?)]))

(struct said (text undo time kind))
(define (notice text #:undo [undo #f] #:time [ms 8000] #:kind [kind 'info]) (said text undo ms kind))
(define (notice? v) (said? v))

(define widest 520)
(define margin 16)            ; around it, which its shadow needs
(define longer 2000)          ; while it is in use, how long until it is asked again

;; The page, and over the middle of its lower edge the bar.
(define (lay-out el c)
  (match-define (list page bar) (element-children el))
  (define s (layout-child! page c))
  (place-child! page 0 0)
  (define b (layout-child! bar (loose (min (size-w s) widest) (size-h s))))
  (place-child! bar (/ (- (size-w s) (size-w b)) 2) (- (size-h s) (size-h b)))
  s)
(define-element notice-layer
  #:intrinsic (lambda (el) (intrinsic-size (car (element-children el))))
  #:min-content (lambda (el) (min-content-width (car (element-children el))))
  #:layout lay-out
  #:hit (lambda (el x y) #f))

(define-control notice-area notice-layer-type
  (properties [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))])
  (lambda (opts pass current page)
    (define on-dismiss (hash-ref opts '#:on-dismiss))
    (define now (->signal current))
    (define last (signal (signal-peek now)))   ; what is still read while it leaves
    (define focus-before #f)
    (define (in-bar? el) (and el (or (eq? el bar) (memq bar (element-ancestors el))) #t))
    (define (dismiss!)
      (define r (element-root-of bar))
      ;; a button of it that was pressed has the focus: it goes back to where the person was
      (when (and r (in-bar? (root-focused r)))
        (root-focus! r (and focus-before (eq? (element-root-of focus-before) r) focus-before)))
      (unless (signal? current) (signal-set! now #f))
      (when on-dismiss (on-dismiss)))
    (define (leave! t)
      (define r (element-root-of bar))
      (if (or (in-bar? (root-focused r)) (in-bar? (root-hovered r)))
          (element-wake! bar longer leave! #:from t)
          (dismiss!)))
    (define (show! n)
      (define r (element-root-of bar))
      (cond
        [n (unless (in-bar? (root-focused r)) (set! focus-before (root-focused r)))
           (signal-set! last n)
           (define ms (said-time n))
           (element-wake! bar (or ms 0) (and ms leave!))]
        [else (element-wake! bar 0 #f)]))
    (define (contents n)
      (if n
         (row #:gap 10 #:padding 8 #:align 'center #:shadow 'shadow-flyout #:shadow-radius 'radius-lg
              #:backdrop (ground #:fill 'surface #:line (if (eq? (said-kind n) 'info) 'stroke (said-kind n)) #:radius 'radius-lg)
              #:keys (hash 'escape dismiss!)
              (and (not (eq? (said-kind n) 'info)) (kind-icon (said-kind n)))
              (text (said-text n) #:grow 1 #:wrap? #t)
              (and (said-undo n) (button (kit-word 'undo) #:action (lambda () (dismiss!) ((said-undo n)))))
              (icon-button 'dismiss #:name (kit-word 'dismiss) #:action dismiss!))
         (row)))
    (define (of-kind error other) (signal-map (lambda (n) (if (and n (eq? (said-kind n) 'error)) error other)) last))
    (define bar
      (reveal #:open? (signal-map (lambda (n) (and n #t)) now) #:padding margin #:live (of-kind 'assertive 'polite) #:role (of-kind 'alert 'status)
              (signal-view last contents)))
    (define el (pass notice-layer page bar))
    (while-attached! el (lambda () (show! (signal-peek now)) (signal-observe! now show!)))
    el))
