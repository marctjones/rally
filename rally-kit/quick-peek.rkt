#lang racket/base
;; Quick peek (#362): Space on a row shows what the row stands for, without opening it.
;;
;;   (quick-peek #:grow 1 #:show (lambda (letter) (letter-preview letter))
;;               (list-view #:source letters #:grow 1))
;;
;; It goes round a list, a tree or a grid, or a page that has some. #:show is given the value that the row with the focus
;; presents, the item itself unless its source says otherwise (#:presents), and gives an element, or #f when there is nothing to
;; show. The focus stays in the list: the arrows go on to the next row, and the preview with them. Space or Escape
;; closes it, as does a press or the focus elsewhere.
;;
;; A list has the first call on Space: while a name is being typed to find a row it is a part of the name, and in a list
;; of which several rows can be selected it selects. #:peek-keys gives other keys for those.
(require racket/contract/base "../main.rkt" "../draw.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide quick-peek)

(define (find-node id nodes)
  (for/or ([n (in-list nodes)])
    (if (equal? (accessibility-node-id n) id) n (find-node id (accessibility-node-children n)))))

(define quick-peek
  (control-procedure 'quick-peek stack-type #:without '(orientation keys)
    (properties [show #f #:required #:contract (takes/c (-> any/c (or/c #f element?)))]
                [peek-keys (list #\space) #:contract (listof key-spec/c)])
    (lambda (opts pass view)
      (define show (hash-ref opts '#:show))
      (define open? (signal #f))
      (define shown (signal #f #:equal? eq?))   ; what #:show gave
      (define place (signal #f))                ; the row, in this element
      (define value #f)                         ; what shown was made for
      (define (close!) (signal-set! open? #f))
      ;; the row, or cell, that has the focus, when it is one in here and in view
      (define (row-now)
        (define r (element-root-of el))
        (define on (and r (root-focused r)))
        (define id (and on (memq el (element-ancestors on)) (accessibility-focus-id on)))
        (and id (not (equal? id (element-id on))) (find-node id (accessibility-nodes on))))
      ;; Shows what the row stands for, and answers whether there is anything
      (define (look-at! row)
        (define v (accessibility-node-presents row))
        (define b (accessibility-node-bounds row))
        (define at (element-absolute-bounds el))
        (define content
          (cond [(and (signal-peek shown) (equal? v value)) (signal-peek shown)]
                [else (and v (show v))]))
        (set! value v)
        (when content
          (with-transaction
            (signal-set! shown content)
            (signal-set! place (rect (- (rect-x b) (rect-x at)) (- (rect-y b) (rect-y at)) (rect-w b) (rect-h b)))))
        (and content #t))
      ;; after each frame while it is open, since a row changes by keys, by the pointer and by the program
      (define (follow _root)
        (define row (row-now))
        (unless (and row (look-at! row)) (close!)))
      (define (peek!)
        (cond [(signal-peek open?) (close!)]
              [else
               (define row (row-now))
               (signal-set! shown #f)      ; made anew each time it opens
               (when (and row (look-at! row)) (signal-set! open? #t))]))
      (define el
        (pass column #:keys (for/hash ([k (in-list (hash-ref opts '#:peek-keys))]) (values k peek!))
              view
              (popup #:open? open? #:kind 'suggestions #:placement 'right #:anchor place #:on-dismiss close!
                     (column #:role 'group #:name (kit-word 'preview) #:live 'polite #:padding 10 #:max-width 420 #:max-height 360
                             #:clip-children? #t #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 8)
                             #:shadow 'shadow-flyout #:shadow-radius 8
                             (signal-view shown (lambda (content) (or content (column))))))))
      (while-attached! el
        (lambda ()
          (define r (element-root-of el))
          (define stop
            (signal-observe! open? (lambda (o?) (if o? (root-add-frame-hook! r follow) (root-remove-frame-hook! r follow)))))
          (lambda () (stop) (root-remove-frame-hook! r follow) (close!))))
      el)))
