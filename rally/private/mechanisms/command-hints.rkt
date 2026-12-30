#lang racket/base
;; What a click and the keys do on a thing, in words, from the commands declared for it (rally #655): for a line that a window shows
;; (elements/hint-line.rkt), and for assistive technology as the description of what has the focus (accessibility.rkt).
(require "../base/contract.rkt" racket/list racket/string "../base/words.rkt" "../tree/element.rkt" "../tree/command.rkt" (only-in "../tree/action.rkt" action-keys-now) "menu-bar.rkt")
(provide (contract-out [commands-around (-> element? (listof command?))]
                       [command-hints (->* (element? any/c) (#:written? boolean?) (or/c #f string?))]))

;; An element's #:commands hold for all that is shown in it: those of every element around el, the nearest first
(define (commands-around el)
  (let up ([el el])
    (cond [(not el) '()]
          [else (define mine (property el 'commands))
                (define above (up (element-parent el)))
                (if (or (null? mine) (not (element-enabled? el))) above (append mine above))])))

;; For a thing that el shows: "Double Click: Open   Del: Remove   Right Click: Menu", or #f when no command works on it. A click or a key
;; that two commands have is the nearest one's.
(define (command-hints el thing #:written? [written? #f])
  ;; in a text that is edited, a click or a key alone is the text's; keys in sequence are not
  (define (for-it? press) (or (not written?) (and (pair? press) (for/or ([m (in-list '(control alt meta sequence))]) (and (memq m press) #t)))))
  (define all (commands-around el))
  (define mine (if (null? all) '() (filter (lambda (c) (command-fits? c thing)) all)))
  (and (pair? mine)
       (let ([ready (filter (lambda (c) (command-ready? c thing el)) mine)])
         (define (said how c) (cons how (menu-label-text (command-title c))))
         (define each
           (remove-duplicates
            (append (for/list ([c (in-list ready)] #:when (and (command-press c) (for-it? (command-press c)))) (said (press->string (command-press c)) c))
                    (for*/list ([c (in-list ready)] [k (in-value (action-keys-now c))] #:when (and (pair? k) (for-it? (car k)))) (said (shortcut->string (car k)) c)))
            #:key car))
         (string-join (for/list ([e (in-list (append each (list (cons (word 'right-click) (word 'menu)))))]) (word 'does (car e) (cdr e))) (word 'does-between)))))
