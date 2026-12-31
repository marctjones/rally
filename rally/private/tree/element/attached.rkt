#lang racket/base
;; An element in a root and out of it (rally #31): the thread that may change it, and what lives only while it is attached.
(require "../owner.rkt" "../invoker.rkt" "../../base/interface-thread.rkt" "node.rkt")
(provide check-thread! tree-host-of attached? link! unlink! join! leave! rehost! set-host! (struct-out life) while-attached! settle-life!)

;; ---- in a root and out of it (rally #31) -----------------------------------------------------------
;;
;; An element is attached while its tree's top has a host: a root holds the tree, as its own or as
;; an overlay. What follows signals for it follows them only then, so an element that is gone, or kept
;; for later (a pane behind another tab, a closed popup's content), costs a signal nothing.
;;
;; Rally's own links, a bound property or a keyed view's list, start and stop at once, inside the
;; change that attaches or detaches: they run no application callback, and what joined the tree must
;; be up to date before it is laid out. An application's work (while-attached!) waits until the
;; frame's layout is done, so an element that was only moved never notices.
;; What holds the tree that el is in, or #f: its top has it.
(define (tree-host-of el) (element-host (element-root el)))
(define (attached? el) (and (tree-host-of el) #t))
;; A tree that shows somewhere is changed on the interface thread alone. One that is still being built is its maker's.
(define (check-thread! who el)
  (unless (or (on-interface-thread?) (not (attached? el))) (check-interface-thread who)))

;; start: begins what el follows under this key and gives the procedure that ends it.
(struct link (start [stop #:mutable]))
(define (link! el key start)
  (unlink! el key)
  (define l (link start #f))
  (hash-set! (hash-ref! (element-data el) 'links make-hasheq) key l)
  (when (attached? el) (start-link! l el)))
(define (unlink! el key)
  (define links (element-datum el 'links #f))
  (define l (and links (hash-ref links key #f)))
  (when l (hash-remove! links key) (stop-link! l)))
(define (start-link! l el) (unless (link-stop l) (run-as (element-owner el) (lambda () (set-link-stop! l ((link-start l)))))))
(define (stop-link! l [el #f])
  (define stop (link-stop l))
  (when stop (set-link-stop! l #f) (stop)))

;; el's subtree joined, or left, a tree that host holds.
(define ((through-subtree change-link!) el host)
  (let walk ([e el])
    (define links (element-datum e 'links #f))
    (when links (for ([l (in-list (hash-values links))]) (change-link! l e)))
    (when (element-datum e 'lives #f) ((tree-host-life host) e))
    (for-each walk (element-children e))))
(define join! (through-subtree start-link!))
(define leave! (through-subtree stop-link!))

;; el's subtree went from a tree that `from` holds into one that `to` holds, in one step (move-child!, rally #1015); #f is a tree
;; that shows nowhere. Where it shows before and after, it never left: its links go on, and so does what while-attached!
;; began, but for the work that goes by the root it is in, which ends and begins again in the new one. All that a move does
;; to links, lives and hosts is here.
(define (rehost! el from to)
  (cond
    [(eq? from to) (void)]
    [(not from) (join! el to)]
    [(not to) (leave! el from)]
    [else
     ((tree-host-moved to) el from)
     (let walk ([e el])
       (define lives (element-datum e 'lives '()))
       (when (ormap life-each-root? lives)
         (for ([l (in-list lives)] #:when (and (life-each-root? l) (life-running l))) (end-life! e l))
         ((tree-host-life to) e))
       (for-each walk (element-children e)))]))

;; The top of a tree gets a host, or loses it.
(define (set-host! el host)
  (define old (element-host el))
  (set-element-host! el host)
  (cond [(and host (not old)) (join! el host)]
        [(and old (not host)) (leave! el old)]))

;; Runs start each time el joins a root, under a custodian of its own that is shut down when el leaves:
;; a thread start makes ends then. When start gives a procedure, that is called first; signal-observe!
;; gives one. Gives el, so a view can wrap what it returns. running: #f, or (cons custodian stop).
;; each-root?: start goes by the root that el is in (it adds a hook to it, or opens something in it), so the work ends and begins
;; again when el is moved into another root while it shows (move-child!); any other work goes on through such a move.
(struct life (start custodian [running #:mutable] each-root?))
(define (while-attached! el start #:each-root? [each-root? #f])
  (hash-update! (element-data el) 'lives (lambda (ls) (append ls (list (life start (current-custodian) #f (and each-root? #t))))) '())
  (define host (element-host (element-root el)))
  (when host ((tree-host-life host) el))
  el)
;; For the root, once layout is done: brings el's work in line with whether el is attached.
(define (settle-life! el)
  (for ([l (in-list (element-datum el 'lives '()))])
    (define running (life-running l))
    (cond
      [(and (attached? el) (not running)) (invoke-callback #:element el #:name 'while-attached! start-life! l)]
      [(and running (not (attached? el))) (end-life! el l)])))
(define (end-life! el l)
  (define running (life-running l))
  (set-life-running! l #f)
  (when (cdr running) (invoke-callback #:element el #:name 'while-attached! (cdr running)))
  (custodian-shutdown-all (car running)))
(define (start-life! l)
  (define c (make-custodian (life-custodian l)))
  (set-life-running! l (cons c #f))        ; also when start raises: what it began ends with el
  (define stop (parameterize ([current-custodian c]) ((life-start l))))
  (when (procedure? stop) (set-life-running! l (cons c stop))))
