#lang racket/base
;; A backend with no OS (layer 3): windows are records, presents are counted, and a test queues
;; host events as a window system would. It proves the driver on every OS and in CI, and is what
;; the driver's tests run against; the GTK and Cocoa backends must behave the same way.
;;
;;   (make-test-backend #:scale s #:appearance m) -> (values backend control)
;;   control: (control 'post! event)  queue a host event (a window handle is what open-window gave)
;;            (control 'windows)      the open handles, oldest first
;;            (control 'presents h)   (list bitmap damage) of the last 64 presents to h, newest first
;;            (control 'resize! h w height [scale])  change a window's size and queue host-resize
;;            (control 'close! h)     the person closes h (its close box): queue host-close
;;            (control 'title h)      (control 'accessibility h) the updates the bridge was handed
;;            (control 'fullscreen h) the index of the screen h fills, or #f
;;            (control 'cursor h)     the pointer's shape over h
;;            (control 'dragged-out)  (list h data actions picture), the last drag handed out, or #f
;;            (control 'drag-answer h)   what a drop over h would do, as the driver last answered
;;   #:screens: the displays (screens answers them); default one 1440 x 900 display
;;   current-file-choice: what a file dialog answers, a procedure
;;       (mode title directory name filters multiple? -> (listof path-string) or #f); default: cancelled
;;   current-choice-answer: what an alert answers, (message buttons -> index or #f); default: dismissed
(require racket/contract/base racket/list "backend.rkt")
(define current-file-choice (make-parameter (lambda (mode title dir name filters multiple?) #f)))
(define current-choice-answer (make-parameter (lambda (message buttons) #f)))
(provide current-file-choice current-choice-answer
         (contract-out
          [make-test-backend (->* () (#:scale (and/c real? positive?) #:appearance (or/c 'light 'dark)
                                  #:accessibility? boolean? #:screens (listof host-screen?))
                                  (values backend? procedure?))]))

(struct twin (id [title #:mutable] [w #:mutable] [h #:mutable] [scale #:mutable] [presents #:mutable]
              [updates #:mutable] [closed? #:mutable] [fullscreen #:mutable] [restore #:mutable] [cursor #:mutable] [drag-answer #:mutable]) #:transparent)

;; The newest records only, so a long test holds no growing history.
(define (keep-recent l) (if (> (length l) 64) (take l 64) l))

(define (make-test-backend #:scale [scale0 1] #:appearance [mode 'light] #:accessibility? [a11y? #t]
                           #:screens [screens (list (host-screen 0 0 1440 900 scale0))])
  (define queue '())
  (define sema (make-semaphore 0))
  (define wins '())
  (define clip #f)
  (define dragged #f)
  (define (post! e) (set! queue (append queue (list e))) (semaphore-post sema))
  (define b
    (backend 'test void
             (lambda () (semaphore-peek-evt sema))
             (lambda ()
               (define q queue)
               (set! queue '())
               (for ([_ (in-list q)]) (semaphore-try-wait? sema))
               q)
             (lambda (title w h)
               (define t (twin (length wins) title w h scale0 '() '() #f #f #f 'default #f))
               (set! wins (append wins (list t)))
               t)
             (lambda (t bm damage) (set-twin-presents! t (keep-recent (cons (list bm damage) (twin-presents t)))))
             (lambda (t) (values (twin-w t) (twin-h t)))
             twin-scale
             set-twin-title!
             (lambda (t) (set-twin-closed?! t #t))
             (lambda (t) (post! (host-frame t)))
             void void void
             (lambda (t full)
               (and a11y? (lambda (u) (set-twin-updates! t (keep-recent (cons u (twin-updates t)))))))
             (lambda () clip)
             (lambda (s) (set! clip s))
             (lambda () mode)
             (lambda (t mode title dir name filters multiple? token)
               (define paths ((current-file-choice) mode title dir name filters multiple?))
               (post! (host-file-chosen t token (and paths (map (lambda (p) (if (path? p) (path->string p) p)) paths)))))
             (lambda (t message detail buttons default title token)
               (post! (host-choice-made t token ((current-choice-answer) message buttons))))
             (lambda () screens)
             ;; full screen: the window takes the screen's size, and leaving gives the old size back
             (lambda (t i)
               (define sc (and i (list-ref screens i)))
               (unless (equal? i (twin-fullscreen t))
                 (cond
                   [sc (unless (twin-fullscreen t) (set-twin-restore! t (cons (twin-w t) (twin-h t))))
                       (set-twin-w! t (host-screen-w sc)) (set-twin-h! t (host-screen-h sc))]
                   [else (set-twin-w! t (car (twin-restore t))) (set-twin-h! t (cdr (twin-restore t)))])
                 (set-twin-fullscreen! t i)
                 (post! (host-resize t (twin-w t) (twin-h t) (twin-scale t)))))
             set-twin-cursor!
             (lambda (on-text) (on-text clip))
             (lambda (t data actions picture) (set! dragged (list t data actions picture)) #t)
             set-twin-drag-answer!))
  (define (control msg . args)
    (case msg
      [(post!) (post! (car args))]
      [(close!) (post! (host-close (car args)))]
      [(windows) (filter (lambda (t) (not (twin-closed? t))) wins)]
      [(presents) (twin-presents (car args))]
      [(title) (twin-title (car args))]
      [(fullscreen) (twin-fullscreen (car args))]
      [(cursor) (twin-cursor (car args))]
      [(dragged-out) dragged]
      [(drag-answer) (twin-drag-answer (car args))]
      [(accessibility) (twin-updates (car args))]
      [(appearance!) (set! mode (car args)) (post! (host-appearance mode))]
      [(resize!)
       (define t (car args))
       (set-twin-w! t (cadr args)) (set-twin-h! t (caddr args))
       (when (pair? (cdddr args)) (set-twin-scale! t (cadddr args)))
       (post! (host-resize t (twin-w t) (twin-h t) (twin-scale t)))]))
  (values b control))
