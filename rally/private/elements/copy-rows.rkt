#lang racket/base
;; Copy in a view of rows (layer 4; rally #409): a list, a tree and a grid put what is selected in them on the clipboard.
;;
;;   #:copy   #t        the text of the rows selected, a line each, out of view or not (tree/row-texts.rkt)
;;                      A grid gives an HTML table beside it, with the cells' looks (grid/html.rkt; rally #540)
;;            f         what (f selected) gives: a string, a clip of several forms, or #f, which copies nothing. What it is
;;                      given is the view's to say: a list's items, a grid's range
;;            #f        Copy is not the view's: the command goes on to the application, which has one of its own
;;
;;   (copy-chosen! el selected #:html html)   does it; selected: a thunk; html: one of the HTML form or #f. #t when something was copied
(require "../base/contract.rkt" "../tree/element.rkt" "../tree/row-texts.rkt" "../tree/clipboard.rkt" (only-in "../tree/invoker.rkt" invoke-callback))
(provide copy/c (contract-out [copy-chosen! (->* (element? (-> any/c)) (#:html (-> (or/c #f string?))) boolean?)]))

(define copy/c (or/c boolean? (takes/c (-> any/c (or/c #f string? clip?)))))
(define (copy-chosen! el selected #:html [html (lambda () #f)])
  (define how (property el 'copy))
  (define what
    (cond [(procedure? how) (invoke-callback #:default #f #:element el #:name 'copy how (selected))]
          [how (define rows (html))
              (define texts (row-texts->string (element-row-texts el 'chosen)))
              (if rows (clip (as-text texts) (as-html rows)) texts)]
          [else #f]))
  (cond [(clip? what) (set-clipboard! what) #t]
        [(string? what) (set-clipboard! (clip (as-text what))) #t]
        [(not what) #f]
        [else (element-error el (raise-arguments-error (element-type-name (element-type el)) "#:copy did not give a string, a clip or #f" "it gave" what))]))
