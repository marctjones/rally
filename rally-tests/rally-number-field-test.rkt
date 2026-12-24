#lang racket/base
;; The number field and the stepper (controls/number-field.rkt, elements/stepper.rkt): rally #212.
(require rackunit racket/list
         "../rally/private/tree/element-author.rkt" "../rally/private/base/geom.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/native/accesskit.rkt" "../rally/private/runtime/accessibility-bridge.rkt" "../rally/private/base/platform-lib.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/stepper.rkt" "../rally/private/controls/number-field.rkt")

(current-format-locale "en-US")   ; whatever this computer is set to
(test-case "numbers and their text"
  (check-equal? (map number->text '(80 -3 1e21)) '("80" "-3" "1000000000000000000000"))
  (check-equal? (map (lambda (n) (number->text n 2)) '(2.5 100 0.05 1/3 -0.5)) '("2.5" "100" "0.05" "0.33" "-0.5"))
  (check-equal? (map text->number '("80" " +7 " "-3" "\u22123" "007")) '(80 7 -3 -3 7))
  (check-equal? (map (lambda (s) (text->number s 2)) '("2.5" ".5" "3." "-0.05" "4")) '(2.5 0.5 3.0 -0.05 4.0))
  (for ([s '("" "-" "1.5" "1e3" "1/2" "#xff" "x")]) (check-pred invalid? (text->number s) s))
  (for ([s '("" "." "1.234" "1,5" "+inf.0")]) (check-pred invalid? (text->number s 2) s))
  (check-equal? (text->number "2.50" 1) 2.5 "zeros at the end are no decimals"))

(test-case "numbers are written and read as the person writes them (#348)"
  (parameterize ([current-format-locale "de-DE"])
    (check-equal? (map (lambda (n) (number->text n 2)) '(2.5 -0.05 1234567)) '("2,5" "-0,05" "1234567"))
    (check-equal? (map (lambda (s) (text->number s 2)) '("2,5" "1.234,5")) '(2.5 1234.5))
    (check-pred invalid? (text->number "2.5" 2) "not twenty-five")
    (define f (number-field 3 #:min 0.5 #:max 2.5 #:decimals 1))
    (check-equal? (text-field-check! (number-field-text-field f)) "From 0,5 to 2,5")))

(test-case "steps count in decimals and stay in the range"
  (check-equal? (for/fold ([n 0]) ([_ 10]) (step-number n 1 #:step 0.1 #:decimals 1)) 1.0)
  (check-equal? (step-number 65530 10 #:max 65535) 65535)
  (check-equal? (step-number 3 -1 #:step 5 #:min 0) 0)
  (check-equal? (step-number 100 -1 #:max 10) 10 "from outside, into the range"))

(define (semantics-actions* f) (accessibility-node-actions (accessibility-root (number-field-text-field f))))
(define (in-window f #:enabled? [on? #t])
  (define hl (make-headless (column #:align 'start #:enabled? on? f) #:width 300 #:height 80 #:theme light-theme))
  (when on? (root-focus! (headless-root hl) (number-field-text-field f)) (headless-frame! hl))
  hl)

(test-case "the keys step, report numbers, and undo takes a step back"
  (define heard '())
  (define f (number-field 60 #:min 1 #:max 100 #:step 2 #:on-change (lambda (n) (set! heard (cons n heard)))))
  (define hl (in-window f))
  (for ([k '(up up down page-up)]) (headless-key! hl k))
  (check-equal? (reverse heard) '(62 64 62 82))
  (headless-key! hl 'page-up)
  (check-equal? (car heard) 100)
  (headless-key! hl 'up)
  (check-equal? (length heard) 5 "at the end of the range a step is no change")
  (headless-key! hl #\z #:mods '(meta))
  (check-equal? (car heard) 82)
  (headless-key! hl 'up)
  (check-equal? (text-field-text (number-field-text-field f)) "84"))

(test-case "a typed number is checked against the range and the caller's own rule"
  (define v (signal 5))
  (define f (number-field v #:min 1 #:max 9 #:validate (lambda (n) (and (= n 7) "Not seven")) #:on-change (lambda (n) (signal-set! v n))))
  (define field (number-field-text-field f)) (define hl (in-window f))
  (headless-key! hl #\0)
  (check-equal? (signal-ref v) 5)
  (check-equal? (text-field-check! field) "From 1 to 9")
  (headless-key! hl 'up)
  (check-equal? (signal-ref v) 6 "a step goes on from the last right number")
  (check-false (text-field-problem field))
  (headless-key! hl 'up)
  (check-equal? (signal-ref v) 6)
  (check-equal? (text-field-check! field) "Not seven"))

(test-case "the stepper steps while it is held, gives the field the focus, and greys at the ends"
  (define low (signal 0))
  (define f (number-field 7 #:min low #:max 9 #:on-change void))
  (define hl (in-window f)) (define r (headless-root hl))
  (root-focus! r #f)
  (define s (findf stepper? (element-children f)))
  (define b (element-absolute-bounds s))
  (define x (+ (rect-x b) 5)) (define y (+ (rect-y b) 6))
  (define (value) (text-field-value (number-field-text-field f)))
  (root-pointer! r 'pointer-move x y) (root-pointer! r 'pointer-down x y)
  (check-equal? (value) 8)
  (check-eq? (root-focused r) (number-field-text-field f))
  (for ([_ 3]) (headless-tick! hl (or (root-next-deadline r) 0)))
  (check-equal? (value) 9)
  (check-false (property s 'up?))
  (root-pointer! r 'pointer-up x y)
  (headless-click! hl x (- (rect-bottom b) 6))
  (check-equal? (value) 8)
  (signal-set! low 8) (headless-frame! hl)
  (check-false (property s 'down?) "the range may be a signal"))

(test-case "a disabled number field does not step"
  (define f (number-field 7)) (define hl (in-window f #:enabled? #f))
  (define b (element-absolute-bounds (findf stepper? (element-children f))))
  (headless-click! hl (+ (rect-x b) 5) (+ (rect-y b) 6))
  (check-equal? (text-field-value (number-field-text-field f)) 7))

(test-case "assistive technology gets a spin button with its number and range, and can step it"
  (define f (number-field 7 #:min 1 #:name "Copies")) (define hl (in-window f))
  (define got #f)
  (define s (attach-accessibility! (headless-root hl) (lambda (u) (set! got (update->json u)))))
  (define node (cadr (assv (element-id (number-field-text-field f)) (hash-ref got 'nodes))))
  (define props (hash-ref node 'properties))
  (check-equal? (hash-ref node 'role) "spinButton")
  (check-equal? (for/list ([k '(label value numericValue minNumericValue maxNumericValue)]) (hash-ref props k #f)) '("Copies" "7" 7.0 1.0 #f))
  (detach-accessibility! s)
  ((hash-ref (semantics-actions* f) 'increment) #f)
  (check-equal? (text-field-value (number-field-text-field f)) 8))

(test-case "a range the wrong way round is refused"
  (check-exn #rx"over #:max" (lambda () (number-field 1 #:min 3 #:max 2))))
