#lang racket/base
;; A question that is answered by pointing at one of the program's things (rally #647; docs/DESIGN.md section 11). Everything else
;; in the window goes dim, and the person picks one of those that fit: by the pointer, by the arrows or the first letters of its name
;; and Return, or with a screen reader, which hears a list. The window scrolls and goes on changing meanwhile.
;;
;;   (ask-for-object! r accepts? #:prompt s #:on-answer proc #:conversions cs #:more a)
;;       (proc value), or (proc #f) after Escape or Cancel. more: an action, a button beside the question that ends it without an
;;       answer: the program's own list of what is not in sight. conversions: from another thing to one that fits (rally #654). What
;;       leads to one lights up too; where it leads to several, a menu asks which
;;   (asking-for-object? r)
;;   (allow-asking-for! o accepts? #:conversions cs)      code under the owner o may ask with this test, and use these
;;
;; Code under an owner gets what the person chose and nothing else. A test of its own would be handed every value in sight, so it
;; may ask only with one that the program let it. So with conversions, and it is told what one led to and not what was pointed at.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../base/words.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../tree/action.rkt" "../tree/command.rkt"
         (only-in "../mechanisms/layout.rkt" row) "../drawing/gfx.rkt" (only-in "../drawing/theme.rkt" theme-color) "../runtime/root.rkt" "../runtime/shown-objects.rkt" "../runtime/menu-service.rkt"
         (only-in "../runtime/element-services.rkt" element-theme) "../elements/object-question.rkt" (only-in "simple.rkt" button text))
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: a test is known by eq?
(provide
 (contract-out
  [ask-for-object! (->* (root? accepts/c #:prompt string? #:on-answer (-> any/c any)) (#:conversions (listof conversion?) #:more (or/c #f action?)) void?)]
  [check-may-ask (-> symbol? accepts/c (listof conversion?) void?)]
  [asking-for-object? (-> root? boolean?)]
  [allow-asking-for! (->* (owner? accepts/c) (#:conversions (listof conversion?)) void?)]))

(define allowed (make-weak-hasheq))         ; owner -> the tests and conversions it may ask with
(define (allow-asking-for! o accepts? #:conversions [conversions '()])
  (check-program 'allow-asking-for!)
  (hash-update! allowed o (lambda (known) (remove-duplicates (append (cons accepts? conversions) known) eq?)) '()))
(define (check-may-ask who accepts? conversions)
  (define o (current-owner))
  (when o
    (define known (hash-ref allowed o '()))
    (unless (memq accepts? known)
      (raise-arguments-error who "an owner's code may ask only with a test that the program let it (allow-asking-for!)" "owner" (owner-name o)))
    (for ([c (in-list conversions)] #:unless (memq c known))
      (raise-arguments-error who "an owner's code may use only a conversion that the program let it (allow-asking-for!)"
                             "owner" (owner-name o) "conversion" (conversion-title c)))))

;; What pointing at v answers: (conversion . thing) for each that it leads to, or (#f . v) when it is one itself
(define (answers v accepts? conversions)
  (if (accepts? v)
      (list (cons #f v))
      (remove-duplicates
       (for*/list ([c (in-list conversions)]
                   #:when (perform #:default #f #:owner #f #:name 'conversion (conversion-from? c) v)
                   [to (in-value (perform #:default #f #:owner #f #:name 'conversion (conversion-to c) v))]
                   #:when (and to (accepts? to)))
         (cons c to))
       #:key cdr)))
(define (answer-title a)
  (define t (conversion-title (car a)))
  (if (procedure? t) (perform #:default "" #:owner #f #:name 'conversion t (cdr a)) t))

(define questions (make-weak-hasheq))        ; root -> what ends the question that is asked there
(define (asking-for-object? r) (and (hash-ref questions r #f) #t))

(define (ask-for-object! r accepts? #:prompt prompt #:on-answer on-answer #:conversions [conversions '()] #:more [more #f])
  (define asked-by (current-owner))
  (check-may-ask 'ask-for-object! accepts? conversions)
  ;; a second question takes the place of the first, which is not answered
  (let ([end! (hash-ref questions r #f)]) (when end! (end! (lambda () (void)) #f)))
  ;; looking for what fits is the program's own work, whoever asks
  (define (answers-of v) (run-as #f (lambda () (answers v accepts? conversions))))
  (define (look)
    (run-as #f (lambda ()
                 (if (null? conversions)
                     (shown-objects r accepts?)
                     (for/list ([s (in-list (shown-objects r (lambda (v) (pair? (answers-of v)))))])
                       ;; what it leads to is in the name, for who hears the list
                       (define a (first (answers-of (shown-object-value s))))
                       (if (car a) (shown-object (shown-object-value s) (format "~a: ~a" (shown-object-name s) (answer-title a)) (shown-object-bounds s)) s))))))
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
  (define (choose! s)
    (define found (answers-of (shown-object-value s)))
    (cond [(null? found) (void)]                       ; it led to one when it was drawn, and does not now
          [(null? (rest found)) (end! void (box (cdr (first found))))]
          [else (which! s found)]))
  ;; it leads to several: the person says which
  (define (which! s found)
    (define b (shown-object-bounds s))
    (define menu
      (run-as #f (lambda ()
                   ((menu-service-make (root-menus r))
                    (for/list ([a (in-list found)]) (action 'answer (answer-title a) #:run (lambda () (end! void (box (cdr a))))))))))
    (root-open-overlay! r menu #:anchor b #:placement 'below #:kind 'menu #:focus menu #:from question))
  (define question
    (object-question #:name prompt
                     #:choose (lambda (i) (choose! (list-ref (property question 'marks) i)))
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
