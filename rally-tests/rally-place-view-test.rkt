#lang racket/base
;; A view described in one place and drawn in another, and its events back (rally #129).
(require rackunit racket/list racket/match racket/place syntax/location
         "../rally/private/description/place-view.rkt" "../rally/private/description/describe.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/tree/invoker.rkt" (only-in "../rally/private/tree/element.rkt" fresh-element-id carry-state!)
         "../rally/private/elements/signal-view.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt" (only-in "../rally/private/entry/test-kit.rkt" wait-until find-all))

;; The other place: a to-do list. It sends the view after every event, whether or not it changed.
(module guest racket/base
  (require racket/match racket/place "../rally/private/description/describe.rkt")
  (provide main)
  (define (view draft items)
    (column/data #:gap 4
                 (field/data draft #:key 'draft #:on-change 'typed)
                 (button/data "Add" #:key 'add #:action 'add)
                 (list/data (for/list ([i (in-list items)]) (item i i #:presents (list 'todo i))) #:key 'todo #:on-select 'chosen)
                 (text/data (format "~a to do" (length items)))))
  (define (main ch)
    (let loop ([draft ""] [items '("Write")])
      (place-channel-put ch (view draft items))
      (match (place-channel-get ch)
        [(view-event 'typed 'draft s) (loop s items)]
        [(view-event 'add _ _) (loop "" (append items (list draft)))]
        [(view-event 'chosen 'todo _) (loop draft items)]
        ['garbage (place-channel-put ch (vector 'not 'a 'view)) (loop draft items)]))))

;; Runs frames, as messages come, until ready? holds.
(define (frames-until! hl ready?)
  (wait-until hl ready?))

(test-case "a view described in one place is drawn in another, and its events come back"
  (define cust (make-custodian))
  (parameterize ([current-custodian cust])
    (define-values (p in out err) (dynamic-place* (quote-module-path guest) 'main #:in #f #:out (current-output-port) #:err (current-error-port)))
    (define v (place-view p #:grow 1))
    (define hl (make-headless (column v) #:height 400 #:theme light-theme))
    (define (kids) (element-children (signal-view-child v)))
    (define (said) (and (= (length (kids)) 4) (property (fourth (kids)) 'text)))
    (check-true (frames-until! hl (lambda () (equal? (said) "1 to do"))))
    (match-define (list field add todo _) (kids))
    (root-focus! (headless-root hl) field)
    (for ([c "Rest"]) (headless-key! hl c))
    (check-equal? (text-field-value field) "Rest" "typing does not wait for the other place")
    (define b (element-absolute-bounds add))
    (headless-click! hl (+ (rect-x b) 10) (+ (rect-y b) 10))
    (check-true (frames-until! hl (lambda () (equal? (said) "2 to do"))))
    (check-equal? (kids) (list field add todo (fourth (kids))) "the elements stayed")
    (check-true (frames-until! hl (lambda () (equal? (text-field-value field) ""))))
    ;; an event whose answer is an equal view: the message is new, and nothing is made
    (define id (fresh-element-id))
    (root-focus! (headless-root hl) todo) (headless-key! hl 'down)
    ;; what is not a view is reported, and the view stays. The report comes after the equal view, so that has been read too
    (define reports 0)
    (parameterize ([current-invoker (lambda (thunk default _i) (with-handlers ([exn:fail? (lambda (e) (set! reports (add1 reports)) default)]) (thunk)))])
      (place-channel-put p 'garbage)
      (frames-until! hl (lambda () (positive? reports))))
    (headless-frame! hl)
    (check-equal? (- (fresh-element-id) id) 1 "nothing was made for the equal view")
    (check-equal? (said) "2 to do"))
  (custodian-shutdown-all cust))

;; A guest may put more before anything is drawn; what is wrong with one description never hides another.
(test-case "of what arrives together every malformed description is reported, and the last good one is drawn"
  (define-values (ours theirs) (place-channel))
  (define v (place-view ours))
  (define reports 0)
  (define (put-all! . ds) (for ([d (in-list ds)]) (place-channel-put theirs d)))
  (parameterize ([current-invoker (lambda (thunk default _i) (with-handlers ([exn:fail? (lambda (e) (set! reports (add1 reports)) default)]) (thunk)))])
    (put-all! (text/data "one") 'garbage (text/data "two"))
    (define hl (make-headless (column v) #:theme light-theme))
    (define (shows? s) (lambda () (pair? (find-all hl #:name s))))
    (wait-until hl (lambda () (and ((shows? "two")) (= reports 1))) #:what "the good one after the bad")
    (put-all! (text/data "three") 'garbage 'garbage)
    (wait-until hl (lambda () (and ((shows? "three")) (= reports 3))) #:what "the good one before the bad")))

(test-case "a field is emptied though the answers to what was typed arrive with that"
  (define-values (ours theirs) (place-channel))
  (define (put! text) (place-channel-put theirs (column/data (field/data text #:key 'f #:on-change 'typed))))
  (define v (place-view ours)) (define hl (make-headless (column v) #:theme light-theme))
  (define (field) (first (element-children (signal-view-child v))))
  (put! "")
  (wait-until hl (lambda () (pair? (element-children (signal-view-child v)))))
  (root-focus! (headless-root hl) (field))
  (for ([c "Re"]) (headless-key! hl c))
  (for-each put! '("R" "Re" ""))
  (check-true (frames-until! hl (lambda () (equal? (text-field-value (field)) "")))))

(test-case "one made again (rally #151) shows the last description, which the place does not send twice"
  (define-values (ours theirs) (place-channel))
  (define (said v) (map (lambda (k) (property k 'text)) (element-children (signal-view-child v))))
  (define old (place-view ours)) (define hl (make-headless (column old) #:theme light-theme))
  (place-channel-put theirs (column/data (text/data "Here")))
  (check-true (frames-until! hl (lambda () (equal? (said old) '("Here")))))
  (define new (place-view ours))
  (carry-state! old new)
  (define hl2 (make-headless (column new) #:theme light-theme))
  (check-equal? (said new) '("Here")))
