#lang racket/base
;; Making a script of what was done (rally/scripts, #741): the steps to pick from, what is asked for each time, and the script to read.
;;
;;   (script-maker (steps-done opened) commands #:on-make (lambda (s) (save! s)))
;;
;; steps: a signal from steps-done. commands: the application's, or a procedure that gives them. What the person makes goes to #:on-make, which can give
;; it to script->command, for a menu or a key, and keep it with script->data; or an off-because, when its name is taken, say: that is shown, and all stays.
;;
;;   (script->text s commands)     the script as the scripting prompt (scripting.rkt) has it: a definition that can be read, changed and run there
;;
;; Not in rally-kit/main, since it needs an application's commands.
(require racket/contract/base racket/list racket/set racket/string "../rally/main.rkt" "../rally/objects.rkt" "../rally/scripts.rkt" "check-list.rkt" "words.rkt" "private/script-text.rkt")
(provide
 (contract-out
  [script->text (-> script? (listof command?) string?)]
  [script-maker (->* (signal? (or/c (listof command?) (-> (listof command?))) #:on-make (-> script? any)) () element?)]))

(define (step-text d)
  (define shown (filter (lambda (s) (not (string=? s ""))) (done-step-shown d)))
  (cond [(not (done-step-command d)) (kit-word 'by-hand (done-step-title d))]
        [(null? shown) (done-step-title d)]
        [else (string-append (done-step-title d) ": " (string-join shown ", "))]))

(define (script-maker steps commands #:on-make on-make)
  (define (known) (if (procedure? commands) (commands) commands))
  (define picked (signal (set) #:equal? equal?))
  (define asked (signal (set)))        ; of the parts, each as (cons name what-it-is): the names go by which steps are picked
  (define name (signal ""))
  (define refused (signal ""))        ; why #:on-make did not take it
  (define (part-id p) (cons (script-part-name p) (script-part-shown p)))
  ;; the script as it stands, or #f while nothing is picked
  (define made
    (computed
     (lambda ()
       (define chosen (filter (lambda (d) (set-member? (signal-ref picked) d)) (signal-ref steps)))   ; steps->script puts them in the order in which they were done
       (define called (string-trim (signal-ref name)))
       (and (pair? chosen)
            (let ([s (steps->script (if (string=? called "") (kit-word 'new-script) called) chosen)])
              (for/fold ([s s]) ([p (in-list (script-parts s))] #:when (set-member? (signal-ref asked) (part-id p))) (script-ask s (script-part-name p) #t)))))))
  (define problem (signal-map (lambda (s) (define all (if s (script-problems s (known)) '())) (if (null? all) "" (cdr (first all)))) made))
  (define wrong (computed (lambda () (define p (signal-ref problem)) (if (string=? p "") (signal-ref refused) p))))
  (define ready? (computed (lambda () (and (signal-ref made) (string=? "" (signal-ref problem)) (not (string=? "" (string-trim (signal-ref name))))))))
  (define parts (signal-map (lambda (s) (if s (script-parts s) '())) made))
  (define (part-row p)
    (define id (part-id p))
    (define always (kit-word 'always (script-part-shown p)))
    (row #:key id #:gap 8 #:align 'center
         (text (let ([q (script-part-prompt p)]) (if (string=? q "") (symbol->string (script-part-name p)) q)) #:grow 1 #:wrap? #t)
         (choice (list always (kit-word 'ask-each-time)) #:name (script-part-prompt p) #:min-width 180
                 #:selected (signal-map (lambda (now) (if (set-member? now id) (kit-word 'ask-each-time) always)) asked)
                 #:on-change (lambda (v) (signal-update! asked (lambda (now) ((if (equal? v always) set-remove set-add) now id)))))))
  (column #:gap 10 #:align 'stretch
          (check-list steps #:label step-text #:checked picked #:on-change (lambda (now) (signal-set! picked now) (signal-set! refused ""))
                      #:name (kit-word 'pick-steps) #:empty (kit-word 'nothing-done) #:grow 1 #:min-height 120)
          ;; of one height, or the list would move under the pointer with each step that is picked
          (scroll-area #:height 104
                       (column #:gap 6 #:align 'stretch
                               (text (kit-word 'pick-first) #:wrap? #t #:style-class 'secondary #:visible? (signal-map not made))
                               (text wrong #:wrap? #t #:live 'polite #:style-class 'error #:visible? (signal-map (lambda (w) (not (string=? w ""))) wrong))
                               (keyed-view parts #:key part-id #:gap 6 part-row)))
          (text-area (signal-map (lambda (s) (if s (script->text s (known)) "")) made) #:read-only? #t #:name (kit-word 'script-text) #:lines 6)
          (row #:gap 8 #:align 'center
               (text-field #:value name #:name (kit-word 'script-name) #:placeholder (kit-word 'script-name) #:grow 1 #:on-change (lambda (v) (signal-set! name v) (signal-set! refused "")))
               (button (kit-word 'make-script) #:enabled? ready?
                       #:action (lambda ()
                                  (define said (on-make (signal-peek made)))
                                  (cond [(off-because? said) (signal-set! refused (off-because-why said))]
                                        [else (signal-set! picked (set)) (signal-set! asked (set)) (signal-set! name "")]))))))
