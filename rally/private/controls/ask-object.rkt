#lang racket/base
;; A question that is answered by pointing at one of the program's things (rally #647; docs/DESIGN.md section 11). Everything else
;; in the window goes dim, and the person picks one of those that fit: by the pointer, by the arrows or the first letters of its name
;; and Return, or with a screen reader, which hears a list. The window scrolls and goes on changing meanwhile.
;;
;;   (ask-for-object! r accepts? #:prompt s #:on-answer proc #:more a)
;;       (proc value), or (proc #f) after Escape or Cancel. more: an action, a button beside the question that ends it without an
;;       answer: the program's own list of what is not in sight
;;   (asking-for-object? r)
;;   (allow-asking-for! o accepts?)      code under the owner o may ask with this test
;;
;; Code under an owner gets what the person chose and nothing else. A test of its own would be handed every value in sight, so it
;; may ask only with one that the program let it.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../base/words.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../tree/action.rkt"
         (only-in "../mechanisms/layout.rkt" row) "../drawing/gfx.rkt" (only-in "../drawing/theme.rkt" theme-color) "../runtime/root.rkt" "../runtime/shown-objects.rkt"
         (only-in "../runtime/element-services.rkt" element-theme) "../elements/object-question.rkt" (only-in "simple.rkt" button text))
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: a test is known by eq?
(provide
 (contract-out
  [ask-for-object! (->* (root? accepts/c #:prompt string? #:on-answer (-> any/c any)) (#:more (or/c #f action?)) void?)]
  [asking-for-object? (-> root? boolean?)]
  [allow-asking-for! (-> owner? accepts/c void?)]))

(define allowed (make-weak-hasheq))         ; owner -> the tests it may ask with
(define (allow-asking-for! o accepts?)
  (check-program 'allow-asking-for!)
  (hash-update! allowed o (lambda (tests) (if (memq accepts? tests) tests (cons accepts? tests))) '()))

(define questions (make-weak-hasheq))        ; root -> what ends the question that is asked there
(define (asking-for-object? r) (and (hash-ref questions r #f) #t))

(define (ask-for-object! r accepts? #:prompt prompt #:on-answer on-answer #:more [more #f])
  (define asked-by (current-owner))
  (when (and asked-by (not (memq accepts? (hash-ref allowed asked-by '()))))
    (raise-arguments-error 'ask-for-object! "an owner's code may ask only with a test that the program let it (allow-asking-for!)"
                           "owner" (owner-name asked-by)))
  ;; a second question takes the place of the first, which is not answered
  (let ([end! (hash-ref questions r #f)]) (when end! (end! (lambda () (void)) #f)))
  ;; looking for what fits is the program's own work, whoever asks
  (define (look) (run-as #f (lambda () (shown-objects r accepts?))))
  (define changed? (watch-contents! r))
  (define over? #f)
  (define (end! then value)
    (unless over?
      (set! over? #t)
      (root-remove-frame-hook! r follow)
      (unwatch-contents! r)
      (hash-remove! questions r)
      (root-close-overlay! r question)
      (if value (perform #:owner asked-by #:name 'on-answer on-answer (unbox value)) (then))))
  (define (cancel!) (end! void (box #f)))
  (define (say marks)
    (define n (length (remove-duplicates (map shown-object-value marks) eq?)))
    (if (zero? n) (word 'nothing-to-choose) (word 'choose-from n)))
  (define count (text "" #:style-class 'secondary #:live 'polite))
  (define banner
    (row #:gap 12 #:align 'center #:padding 10 #:shadow 'shadow-flyout #:shadow-radius 8
         #:backdrop (lambda (el g w h) (fill-rounded-rect! g (theme-color (element-theme el) 'surface) 0 0 w h 8))
         (text prompt #:font 'body-strong)
         count
         (and more (button (action-title more) #:action (lambda () (end! (lambda () (perform more)) #f))))
         (button (word 'cancel) #:action cancel!)))
  (define question
    (object-question #:name prompt
                     #:choose (lambda (i) (end! void (box (shown-object-value (list-ref (property question 'marks) i)))))
                     #:cancel cancel!))
  (define (show! now)
    (define was (let ([on (property question 'on)]) (and on (list-ref (property question 'marks) on))))
    (set-property! question 'on #f)
    (set-property! question 'marks now)
    ;; the one that was on stays so, where it is now
    (set-property! question 'on
      (and was (or (index-where now (lambda (s) (equal? s was)))
                   (index-where now (lambda (s) (eq? (shown-object-value s) (shown-object-value was)))))))
    (set-property! count 'text (say now)))
  ;; the window goes on while it is asked: what is shown may move, change or go
  (define (follow _)
    (when (changed?)
      (define now (look))
      (unless (equal? now (property question 'marks)) (show! now))))
  (set-children! question (list (ring) banner))
  (show! (look))
  (hash-set! questions r end!)
  (root-open-overlay! r question #:anchor (rect 0 0 0 0) #:placement 'below #:kind 'modal #:focus question #:on-dismiss cancel!)
  (root-add-frame-hook! r follow)
  (void))
