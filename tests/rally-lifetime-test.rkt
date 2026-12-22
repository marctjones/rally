#lang racket/base
;; What lives while an element is in a root (rally #31): the signals its properties follow, and the
;; threads and subscriptions an application ties to it. And elements that move from one container to
;; another in a view's new inputs (rally #63).
(require rackunit racket/list racket/place
         "../element.rkt" "../signal.rkt" "../invoker.rkt" "../layout.rkt" "../root.rkt" "../dock-layout.rkt" "../view-data.rkt"
         "../elements/dock.rkt" "../elements/popup.rkt" "../elements/signal-view.rkt" "../elements/text.rkt"
         "../controls/place-view.rkt" "../host/headless.rkt" "../theme/default.rkt")

(define (show . kids) (make-headless (apply column kids) #:theme light-theme))
(define (top hl) (root-element (headless-root hl)))
(define (take-out! el) (remove-child! (element-parent el) el))

;; What happened to a label's work: '(start), '(start stop), ...
(define (worker name log #:signal [s #f])
  (while-attached! (text name)
                   (lambda ()
                     (set-box! log (append (unbox log) '(start)))
                     (define stop (if s (signal-observe! s (lambda (v) (set-box! log (append (unbox log) (list v))))) void))
                     (lambda () (stop) (set-box! log (append (unbox log) '(stop)))))))

(test-case "a bound property follows its signal while the element is in a root, and catches up as it joins one"
  (define s (signal "one"))
  (define t (text s))
  (check-equal? (signal-observer-count s) 0)
  (signal-set! s "two")
  (define hl (show t))
  (check-equal? (property t 'text) "two")
  (check-equal? (signal-observer-count s) 1)
  (signal-set! s "three")
  (check-equal? (property t 'text) "three")
  (define p (top hl))
  (take-out! t)
  (check-equal? (signal-observer-count s) 0 "at once, not when it is collected")
  (signal-set! s "four")
  (check-equal? (property t 'text) "three")
  (append-child! p (column t))
  (check-equal? (property t 'text) "four")
  (check-equal? (signal-observer-count s) 1))

(test-case "a computed signal nothing in a root follows is not computed"
  (define runs 0)
  (define s (signal 1))
  (define t (text (signal-map (lambda (v) (set! runs (add1 runs)) (number->string v)) s)))
  (define hl (show t))
  (define before runs)
  (take-out! t)
  (signal-set! s 2) (signal-set! s 3)
  (check-equal? runs before))

(test-case "a signal that fails as an element joins is reported, and followed when it recovers"
  (define s (signal 1))
  (define t (text (signal-map (lambda (v) (number->string (/ 6 v))) s)))
  (signal-set! s 0)
  (define reports 0)
  (define hl
    (parameterize ([current-invoker (lambda (thunk default) (with-handlers ([void (lambda (e) (set! reports (add1 reports)) default)]) (thunk)))])
      (show t)))
  (check-equal? reports 1)
  (check-equal? (property t 'text) "6")
  (signal-set! s 2)
  (check-equal? (property t 'text) "3"))

(test-case "a keyed view catches up with its list as it joins a root"
  (define items (signal '(1 2)))
  (define v (keyed-view items (lambda (i) (text (number->string i))) #:key values))
  (signal-set! items '(2 3))
  (check-equal? (map element-key (element-children v)) '(1 2))
  (define hl (show v))
  (check-equal? (map element-key (element-children v)) '(2 3))
  (check-equal? (map (lambda (k) (property k 'text)) (element-children v)) '("2" "3")))

(test-case "an application's work starts when its element joins a root and ends when it leaves"
  (define log (box '())) (define s (signal 0))
  (define w (worker "w" log #:signal s))
  (check-equal? (unbox log) '())
  (define hl (show w))
  (headless-frame! hl)
  (check-equal? (unbox log) '(start))
  (signal-set! s 1)
  (define p (top hl))
  (take-out! w)
  (headless-frame! hl)
  (signal-set! s 2)
  (check-equal? (unbox log) '(start 1 stop))
  (check-equal? (signal-observer-count s) 0)
  (append-child! p w) (headless-frame! hl)
  (check-equal? (unbox log) '(start 1 stop start))
  (while-attached! w (lambda () (set-box! log (append (unbox log) '(late)))))
  (check-true (root-needs-frame? (headless-root hl)))
  (headless-frame! hl)
  (check-equal? (last (unbox log)) 'late "asked for while it is in a root"))

(test-case "an element that only moves keeps its work running"
  (define log (box '()))
  (define w (worker "w" log))
  (define a (column w)) (define b (column))
  (define hl (show a b))
  (headless-frame! hl)
  (remove-child! a w) (append-child! b w)
  (headless-frame! hl)
  (check-equal? (unbox log) '(start)))

(test-case "threads begun by the work end with it, also when it raised after beginning them"
  (define threads '())
  (define (busy) (set! threads (cons (thread (lambda () (sync never-evt))) threads)))
  (define a (while-attached! (text "a") busy))
  (define b (while-attached! (text "b") (lambda () (busy) (error "refused"))))
  (define hl (show a b))
  (parameterize ([current-invoker (lambda (thunk default) (with-handlers ([exn:fail? (lambda (_) default)]) (thunk)))])
    (headless-frame! hl) (headless-frame! hl))
  (check-equal? (length threads) 2 "it is not begun again")
  (check-true (andmap thread-running? threads))
  (take-out! a) (take-out! b) (headless-frame! hl)
  (check-true (andmap thread-dead? threads)))

(test-case "the custodian a view was made under still ends its work"
  (define c (make-custodian)) (define t #f)
  (define v (parameterize ([current-custodian c])
              (while-attached! (text "v") (lambda () (set! t (thread (lambda () (sync never-evt))))))))
  (define hl (show v))
  (headless-frame! hl)
  (check-true (thread-running? t))
  (custodian-shutdown-all c)
  (check-true (thread-dead? t)))

(test-case "a signal view's old child, a pane that closes, a popup's content: each ends"
  (define logs (for/hash ([k '(a b pane shown)]) (values k (box '()))))
  (define (log k) (unbox (hash-ref logs k)))
  (define mode (signal 'a)) (define layout (signal (dock-layout (dock-tabs '(pane other))))) (define open? (signal #f))
  (define hl
    (show (signal-view mode (lambda (m) (worker "v" (hash-ref logs m))))
          (dock #:layout layout #:grow 1
                #:pane (lambda (id) (if (eq? id 'pane) (worker "p" (hash-ref logs 'pane)) (text "other"))))
          (popup #:open? open? (worker "s" (hash-ref logs 'shown)))))
  (headless-frame! hl)
  (check-equal? (map log '(a b pane shown)) '((start) () (start) ()))
  (signal-set! mode 'b) (signal-set! open? #t)
  (signal-update! layout (lambda (l) (dock-apply l (select-edit 'other))))
  (headless-frame! hl) (headless-frame! hl)
  (check-equal? (map log '(a b pane shown)) '((start stop) (start) (start stop) (start)))
  (signal-set! open? #f)
  (signal-update! layout (lambda (l) (dock-apply l (select-edit 'pane))))
  (headless-frame! hl) (headless-frame! hl)
  (check-equal? (map log '(pane shown)) '((start stop start) (start stop)) "a pane in view again starts again"))

(test-case "an open popup closes when its element leaves the tree, and opens again with it"
  (define mode (signal 'menu))
  (define p (popup #:open? #t (text "menu")))
  (define hl (show (signal-view mode (lambda (m) (if (eq? m 'menu) p (text "none"))))))
  (define (overlays) (length (root-overlays (headless-root hl))))
  (headless-frame! hl) (check-equal? (overlays) 1)
  (signal-set! mode 'none) (headless-frame! hl) (check-equal? (overlays) 0)
  (signal-set! mode 'menu) (headless-frame! hl) (headless-frame! hl) (check-equal? (overlays) 1))

(test-case "closing a root ends everything in it, and its tree can go into another"
  (define log (box '())) (define s (signal "x"))
  (define w (worker "w" log)) (define t (text s))
  (define hl (show w t))
  (headless-frame! hl)
  (root-close! (headless-root hl))
  (check-equal? (unbox log) '(start stop))
  (check-equal? (signal-observer-count s) 0)
  (headless-frame! (make-headless (top hl) #:theme light-theme))
  (check-equal? (unbox log) '(start stop start)))

(test-case "a subtree that left the tree can be collected, whatever it followed"
  (define s (signal "x")) (define items (signal '(1)))
  (define hl (show (text "stays")))
  (define gone
    (let ([k (column (text s) (keyed-view items (lambda (i) (text "i")) #:key values)
                     (while-attached! (text "w") (lambda () (signal-observe! s void))))])
      (append-child! (top hl) k)
      (headless-frame! hl)
      (take-out! k)
      (headless-frame! hl)
      (make-weak-box k)))
  (collect-garbage) (collect-garbage)
  (check-false (weak-box-value gone))
  (check-equal? (signal-observer-count s) 0))

(test-case "a place view reads its channel while it is in a root, and loses nothing out of it"
  (define-values (here there) (place-channel))
  (define v (place-view here))
  (define hl (show v))
  (define (shown-within? what)
    (for/or ([_ (in-range 200)])
      (headless-frame! hl)
      (define k (signal-view-child v))
      (or (and (eq? (element-type-name (element-type k)) 'text) (equal? (property k 'text) what))
          (begin (sleep 0.01) #f))))
  (place-channel-put there (text/data "one"))
  (check-true (shown-within? "one"))
  (take-out! v) (headless-frame! hl)
  (place-channel-put there (text/data "two"))
  (sleep 0.05)
  (check-equal? (sync/timeout 0 here) (text/data "two") "nobody took it")
  (place-channel-put there (text/data "three"))
  (append-child! (top hl) v)
  (check-true (shown-within? "three")))

(test-case "an element given among inputs moves when the new inputs put it elsewhere"
  (define a (text "a")) (define b (text "b"))
  (define wide (signal #t))
  (define v (signal-view wide (lambda (w?)
                                (if w?
                                    (inputs stack-type (inputs stack-type) (inputs stack-type a) b)
                                    (inputs stack-type (inputs stack-type a) (inputs stack-type b))))))
  (define hl (show v))
  (define (shape) (for/list ([k (element-children (signal-view-child v))]) (if (memq k (list a b)) k (element-children k))))
  (check-equal? (shape) (list '() (list a) b))
  (signal-set! wide #f) (headless-frame! hl)
  (check-equal? (shape) (list (list a) (list b)))
  (signal-set! wide #t) (headless-frame! hl)
  (check-equal? (shape) (list '() (list a) b))
  ;; also into an element of another type or key, made anew
  (define key (signal 1))
  (define u (signal-view key (lambda (k) (inputs stack-type #:key k c))))
  (define c (text "c"))
  (define hl2 (show u))
  (signal-set! key 2) (headless-frame! hl2)
  (check-equal? (element-children (signal-view-child u)) (list c))
  ;; but not out of a container the view does not own
  (define elsewhere (text "e"))
  (define other (column elsewhere))
  (check-exn #rx"already in a container" (lambda () (update-element! (inputs->element (inputs stack-type)) (inputs stack-type elsewhere)))))
