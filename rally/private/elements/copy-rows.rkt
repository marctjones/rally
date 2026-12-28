#lang racket/base
;; Copy in a view of rows (layer 4; rally #409): a list, a tree and a grid put what is selected in them on the clipboard.
;;
;;   #:copy   #t        the text of the rows selected, a line each, out of view or not (tree/row-texts.rkt)
;;            f         what (f selected) gives: a string, a clip of several forms, or #f, which copies nothing. What it is
;;                      given is the view's to say: a list's items, a grid's range
;;            #f        Copy is not the view's: the command goes on to the application, which has one of its own
;;
;;   (copy-chosen! el selected)   does it; selected: a thunk. #t when something was copied
(require "../base/contract.rkt" "../tree/element.rkt" "../tree/row-texts.rkt" "../tree/clipboard.rkt" (only-in "../tree/invoker.rkt" invoke-callback))
(provide copy/c (contract-out [copy-chosen! (-> element? (-> any/c) boolean?)]))

(define copy/c (or/c boolean? (takes/c (-> any/c (or/c #f string? clip?)))))
(define (copy-chosen! el selected)
  (define how (property el 'copy))
  (define what
    (cond [(procedure? how) (invoke-callback #:default #f #:element el #:name 'copy how (selected))]
          [how (row-texts->string (element-row-texts el 'chosen))]
          [else #f]))
  (cond [(clip? what) (set-clipboard! what) #t]
        [(string? what) (set-clipboard! (clip (as-text what))) #t]
        [(not what) #f]
        [else (raise-arguments-error (element-type-name (element-type el)) "#:copy did not give a string, a clip or #f" "it gave" what)]))
