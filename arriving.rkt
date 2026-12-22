#lang racket/base
;; Items that arrive over time (layer 2; rally #153): a folder, a search, an answer from a server. They are items
;; (items.rkt), so a list shows them as they come, and work on a thread of its own fills them.
;;
;;   (define found (arriving-items))
;;   (items-fetch! found (lambda (arrive!) (for ([f (in-directory dir)]) (arrive! f))))
;;       runs the work; the fetch before it, if any, is stopped. The items there were go at once; with #:keep? #t they
;;       stay until the work is done and are then replaced by what came: for a refresh.
;;   (items-fetch-stop! found)
;;   (arriving-items-state found)     a signal: 'idle, 'arriving, 'done, 'stopped, or the exn the work raised
;;   (fetch-while-attached! el found input work)
;;       (work i arrive!) for the value i of the signal input: again when it changes, stopped when el leaves its window
;;
;; The work runs as task-view's does: on a parallel thread, under a custodian of its own, so that stopping it ends its
;; thread, ports and processes. arrive! puts items in a buffer; the interface's thread takes all there is as one change,
;; however often it was called. (Work that never pauses can still hold up a window: rally #320.)
(require racket/contract/base racket/generic racket/list "element.rkt" "items.rkt" "signal.rkt")
(define work/c (-> (->* () #:rest list? void?) any))
(provide (contract-out
          [arriving-items (-> arriving-items?)]
          [arriving-items? (-> any/c boolean?)]
          [arriving-items-state (-> arriving-items? signal?)]
          [items-fetch! (->* (arriving-items? work/c) (#:keep? any/c) void?)]
          [items-fetch-stop! (-> arriving-items? void?)]
          [fetch-while-attached! (->* (element? arriving-items? signal? (-> any/c (->* () #:rest list? void?) any)) (#:keep? any/c) element?)]))

;; held: mutable-items. stop: ends the fetch that runs, or #f.
(struct arriving (held state more? [stop #:mutable])
  #:methods gen:items
  [(define/generic count-of items-count) (define/generic ref-of items-ref)
   (define/generic revision-of items-revision) (define/generic changes-of items-changes-since)
   (define (items-count a) (count-of (arriving-held a)))
   (define (items-ref a i) (ref-of (arriving-held a) i))
   (define (items-revision a) (revision-of (arriving-held a)))
   (define (items-changes-since a rev) (changes-of (arriving-held a) rev))
   (define (items-arriving a) (arriving-more? a))])
(define arriving-items? arriving?)
(define arriving-items-state arriving-state)

(define (arriving-items)
  (define state (signal 'idle #:equal? eq?))
  (arriving (mutable-items) state (signal-map (lambda (s) (eq? s 'arriving)) state) #f))

(define (items-fetch-stop! a) (end-fetch! a 'stopped))
(define (end-fetch! a how)
  (define stop (arriving-stop a))
  (when stop
    (set-arriving-stop! a #f)
    (stop)
    (signal-set! (arriving-state a) how))
  (void))

(define (items-fetch! a work #:keep? [keep? #f])
  (define held (arriving-held a))
  (define custodian (make-custodian))
  (define buffer (box '()))          ; what has come and is not shown yet: lists, the last to come first
  (define ended (box #f))            ; 'done or an exn, once all that comes has come
  (define news (signal #f #:equal? eq?))
  ;; several of these before a turn are one, so it says no more than: look
  (define (tell!) (signal-post! news (box #t)))
  (define (arrive! . items)
    (unless (null? items)
      (let loop ()
        (define before (unbox buffer))
        (if (box-cas! buffer before (cons items before))
            (when (null? before) (tell!))          ; else the interface's thread has not looked since it was told
            (loop))))
    (void))
  (define (take-all!)
    (let loop ()
      (define all (unbox buffer))
      (if (box-cas! buffer all '()) (append* (reverse all)) (loop))))
  (define (look! _)
    (define end (unbox ended))       ; read first: what came before the end is then in the buffer
    (with-transaction
      (cond [(not keep?) (apply items-append! held (take-all!))]
            [(eq? end 'done) (items-reset! held (take-all!))])
      (when end (end-fetch! a end))))
  (with-transaction
    (end-fetch! a 'stopped)
    (unless (or keep? (zero? (items-count held))) (items-reset! held '()))
    (signal-set! (arriving-state a) 'arriving))
  (define unobserve (signal-observe! news look!))
  (set-arriving-stop! a (lambda () (unobserve) (custodian-shutdown-all custodian)))
  (parameterize ([current-custodian custodian] [current-subprocess-custodian-mode 'kill])
    (thread #:pool 'own
            (lambda ()
              (set-box! ended (with-handlers ([void as-exn]) (work arrive!) 'done))
              (tell!))))
  (void))
(define (as-exn v) (if (exn? v) v (exn:fail (format "the work raised a value that is not an exception: ~e" v) (current-continuation-marks))))

(define (fetch-while-attached! el a input work #:keep? [keep? #f])
  (define fetched (string->uninterned-symbol "nothing"))         ; the input of the last fetch
  (while-attached! el
    (lambda ()
      (define (fetch! i)
        ;; a view that comes back has what it had, unless it left before that was all
        (unless (and (eq? i fetched) (eq? (signal-peek (arriving-state a)) 'done))
          (set! fetched i)
          (items-fetch! a (lambda (arrive!) (work i arrive!)) #:keep? keep?)))
      (define stop (signal-observe! input fetch!))
      (fetch! (signal-peek input))
      (lambda () (stop) (items-fetch-stop! a)))))
