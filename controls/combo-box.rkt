#lang racket/base
;; The combo box (layer 4; rally #214): a text field that takes any text, with a list of texts to choose from. Qt's
;; editable QComboBox, AppKit's NSComboBox, and, with #:button? #f, a search field with suggestions.
;;
;;   (combo-box font-size '(9 10 12 14 18 24) #:format number->string #:parse ... #:on-change ...)
;;   (combo-box "" places #:button? #f #:placeholder "Where to?" #:on-choose go-to!)
;;
;; The focus stays in the field. Typing opens the list with the choices that go with the text; Down, Up and the button
;; open all of them. In the open list Up and Down move, Return or a click chooses, and Escape, Tab or a press elsewhere
;; closes it with the text as it is. Return with nothing chosen is the field's #:on-enter.
;;
;; The choices are values of the field's: a list, or a signal of one, which may come later than the typing that asked for
;; them (#:on-edit gets each text; #:matches? #f shows them all as they come). It takes every keyword of a text field.
;; A choice is put in as if it were typed, so #:on-change hears of it and undo takes it back; #:on-choose
;; is for what only a choice does.
;;
;; `choice` is for one of a few things and no other.
(require racket/contract/base racket/list racket/string "../private/element.rkt" "../signal.rkt" "../layout.rkt" "../root.rkt" "../item-source.rkt"
         (only-in "../words.rkt" word) "../elements/text-field.rkt" "../elements/list-view.rkt" "../elements/popup.rkt" "../elements/button.rkt" "../elements/image.rkt" "base.rkt")
(provide combo-box
         (contract-out [combo-box? (-> any/c boolean?)]
                       [combo-box-text-field (-> combo-box? text-field?)]
                       [combo-box-open? (-> combo-box? boolean?)]
                       [has-the-words? (-> string? string? boolean?)]))

;; Whether each word of what is typed is somewhere in a choice, in either case.
(define (has-the-words? typed choice)
  (define in (string-foldcase choice))
  (for/and ([w (in-list (string-split (string-foldcase typed)))]) (string-contains? in w)))

(define combo-box
  (control-procedure 'combo-box text-field-type #:wraps? #t
    (properties [matches? has-the-words? #:contract (or/c #f (takes/c (-> string? string? any/c)))]
                [button? #t #:contract boolean?]
                [on-edit #f #:contract (or/c #f (takes/c (-> string? any)))]
                [on-choose #f #:contract (or/c #f (takes/c (-> any/c any)))])
    (lambda (opts pass place value choices)
      (define matches? (hash-ref opts '#:matches?))
      (define asked? (signal #f))      ; whether the person wants the list
      (define typed (signal #f))       ; what it is to go with, or #f for all of it
      (define highlight (signal #f))   ; an index in what it shows
      ;; those that start with what is typed come before those that have it further on
      (define (likeliest-first s vs)
        (define-values (starting others)
          (partition (lambda (v) (string-prefix? (string-foldcase (label v)) (string-foldcase s))) vs))
        (append starting others))
      (define (label v) ((or (property field 'format) values) v))
      ;; what the list shows. One choice that is the text already is no help
      (define shown
        (signal-map (lambda (vs s)
                      (define some (if (and s matches?) (likeliest-first s (filter (lambda (v) (matches? s (label v))) vs)) vs))
                      (if (and s (pair? some) (null? (cdr some)) (string=? (label (car some)) s)) '() some))
                    (if (signal? choices) choices (signal choices)) typed))
      (define open? (signal-map (lambda (asked? vs) (and asked? (pair? vs))) asked? shown))
      (define (ask! s [at #f])
        (signal-set! highlight at)
        (signal-set! typed s)
        (signal-set! asked? (not (equal? s ""))))
      (define (close!) (signal-set! asked? #f))
      (define (open-all!)
        (ask! #f)
        (signal-set! highlight (index-of (map label (signal-ref shown)) (text-field-text field))))
      (define (choose! i)
        (define v (list-ref (signal-ref shown) i))
        (text-field-enter-value! field v)
        (close!)
        (define on-choose (hash-ref opts '#:on-choose))
        (when on-choose (on-choose v)))
      (define items
        (list-view #:source (signal-map (lambda (vs) (list-source (range (length vs)) #:label (lambda (i) (label (list-ref vs i))))) shown)
                   #:role 'list-box #:style 'popup-list
                   #:selected highlight #:on-select (lambda (i) (signal-set! highlight i)) #:on-activate choose!))
      (define field
        (pass text-field value #:role 'editable-combo-box #:grow 1 #:suggestions items
              #:on-edit (lambda (s)
                          (define on-edit (hash-ref opts '#:on-edit))
                          (ask! s)
                          (when on-edit (on-edit s)))))
      (define el
        (place row #:keys (hasheq 'down open-all! 'up open-all!)
               field
               (and (hash-ref opts '#:button?)
                    (button #:style 'icon-button #:style-class 'subtle #:min-width 0 #:tab-stop? #f #:name (word 'show-choices) #:expanded? open?
                            #:action (lambda ()
                                       (define r (element-root-of field))
                                       (when r (root-focus! r field))
                                       (if (signal-ref open?) (close!) (open-all!)))
                            (image 'chevron-down #:size 12 #:look-from 'parent)))
               (popup #:kind 'suggestions #:open? open? #:on-dismiss close! #:match-width? #t items)))
      (hash-set! (element-data el) 'combo-box (cons field open?))
      el)))
(define (combo-box? v) (and (element? v) (element-datum v 'combo-box #f) #t))
(define (combo-box-text-field el) (car (element-datum el 'combo-box #f)))
(define (combo-box-open? el) (signal-ref (cdr (element-datum el 'combo-box #f))))
