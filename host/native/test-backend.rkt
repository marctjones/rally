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
;;            (control 'edited? h)  (control 'file h)     what it says of its document
;;            (control 'cursor h)     the pointer's shape over h
;;            (control 'options h)    the window-options it was opened with
;;            (control 'move! h x y [screen])  the person moves it: its corner in a display, the one it is in by default
;;            (control 'maximize! h on?)       the person maximizes it, or puts it back
;;            (control 'front)        the window that was opened, or brought to the front, last and is open still
;;   A window has no frame, and one with no place opens in the middle of the first display. 'resize! keeps to the
;;   smallest size, as a person's resizing does.
;;   #:edited-mark?: whether it has a mark of its own for unsaved changes (default #f, so the title has it)
;;   #:screens: the displays (screens answers them); default one 1440 x 900 display
;;   current-file-choice: what a file dialog answers, a procedure
;;       (mode title directory name filters multiple? -> (listof path-string) or #f); default: cancelled
;;   current-choice-answer: what an alert answers, (message buttons -> index or #f); default: dismissed
(require racket/contract/base racket/list "backend.rkt" "placement.rkt" "../../geom.rkt")
(define current-file-choice (make-parameter (lambda (mode title dir name filters multiple?) #f)))
(define current-choice-answer (make-parameter (lambda (message buttons) #f)))
(provide current-file-choice current-choice-answer
         (contract-out
          [make-test-backend (->* () (#:scale (and/c real? positive?) #:appearance (or/c 'light 'dark)
                                  #:accessibility? boolean? #:screens (listof host-screen?) #:edited-mark? boolean?)
                                  (values backend? procedure?))]))

(struct twin (id [title #:mutable] [w #:mutable] [h #:mutable] [scale #:mutable] [presents #:mutable]
              [updates #:mutable] [closed? #:mutable] [fullscreen #:mutable] [restore #:mutable] [cursor #:mutable]
              options [x #:mutable] [y #:mutable] [screen #:mutable] [maximized? #:mutable]
              [edited? #:auto #:mutable] [file #:auto #:mutable]) #:transparent)

;; The newest records only, so a long test holds no growing history.
(define (keep-recent l) (if (> (length l) 64) (take l 64) l))

(define (make-test-backend #:scale [scale0 1] #:appearance [mode 'light] #:accessibility? [a11y? #t]
                           #:screens [screens (list (host-screen 0 0 1440 900 scale0 (rect 0 0 1440 900)))]
                           #:edited-mark? [mark? #f])
  (define queue '())
  (define sema (make-semaphore 0))
  (define wins '())
  (define clip #f)
  (define order '())   ; the windows, the one in front first
  (define (fitted o)
    (define-values (w h) (values (window-options-width o) (window-options-height o)))
    (define work (host-screen-work (list-ref screens (or (window-options-screen o) 0))))
    (define-values (x y w1 h1) (fit-window (window-options-x o) (window-options-y o) w h work
                                           #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
    (if (window-options-place? o) (values x y w1 h1) (values x y w h)))
  ;; the window's size from now on; what it was is what it goes back to
  (define (fill! t w h)
    (unless (twin-restore t) (set-twin-restore! t (cons (twin-w t) (twin-h t))))
    (set-twin-w! t w) (set-twin-h! t h)
    (post! (host-resize t w h (twin-scale t))))
  (define (go-back! t)
    (define size (twin-restore t))
    (set-twin-restore! t #f)
    (set-twin-w! t (car size)) (set-twin-h! t (cdr size))
    (post! (host-resize t (car size) (cdr size) (twin-scale t))))
  (define (maximize! t on?)
    (define work (host-screen-work (list-ref screens (twin-screen t))))
    (unless (eq? on? (twin-maximized? t))
      (set-twin-maximized?! t on?)
      (if on? (fill! t (rect-w work) (rect-h work)) (go-back! t))))
  (define (post! e) (set! queue (append queue (list e))) (semaphore-post sema))
  (define b
    (backend 'test void
             (lambda () (semaphore-peek-evt sema))
             (lambda ()
               (define q queue)
               (set! queue '())
               (for ([_ (in-list q)]) (semaphore-try-wait? sema))
               q)
             (lambda (o)
               (define-values (x y w h) (fitted o))
               (define t (twin (length wins) (window-options-title o) w h scale0 '() '() #f #f #f 'default
                               o x y (or (window-options-screen o) 0) #f))
               (set! wins (append wins (list t)))
               (set! order (cons t order))
               (when (window-options-maximized? o) (maximize! t #t))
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
                 (set-twin-fullscreen! t i)
                 (cond [sc (fill! t (host-screen-w sc) (host-screen-h sc))]
                       [else (set-twin-maximized?! t #f) (go-back! t)])))
             set-twin-cursor!
             (lambda (on-text) (on-text clip))
             (lambda (t)
               (define s (list-ref screens (twin-screen t)))
               (define size (or (twin-restore t) (cons (twin-w t) (twin-h t))))
               (placement (rect (host-screen-x s) (host-screen-y s) (host-screen-w s) (host-screen-h s))
                          (twin-x t) (twin-y t) (car size) (cdr size)
                          (cond [(twin-fullscreen t) 'fullscreen] [(twin-maximized? t) 'maximized] [else 'normal])))
             (lambda (t) (set! order (cons t (remq t order))) (post! (host-focus t #t)))
             (and mark? set-twin-edited?!)
             set-twin-file!
             ;; the corner stays where the window has room
             (lambda (t w h)
               (define o (twin-options t))
               (define-values (x y w1 h1)
                 (fit-window (twin-x t) (twin-y t) w h (host-screen-work (list-ref screens (twin-screen t)))
                             #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
               (set-twin-x! t x) (set-twin-y! t y) (set-twin-w! t w1) (set-twin-h! t h1)
               (post! (host-resize t w1 h1 (twin-scale t))))))
  (define (control msg . args)
    (case msg
      [(post!) (post! (car args))]
      [(close!) (post! (host-close (car args)))]
      [(windows) (filter (lambda (t) (not (twin-closed? t))) wins)]
      [(presents) (twin-presents (car args))]
      [(title) (twin-title (car args))]
      [(edited?) (twin-edited? (car args))]
      [(file) (twin-file (car args))]
      [(fullscreen) (twin-fullscreen (car args))]
      [(cursor) (twin-cursor (car args))]
      [(options) (twin-options (car args))]
      [(front) (for/first ([t (in-list order)] #:unless (twin-closed? t)) t)]
      [(maximize!) (maximize! (car args) (cadr args))]
      [(move!)
       (define t (car args))
       (set-twin-x! t (cadr args)) (set-twin-y! t (caddr args))
       (when (pair? (cdddr args)) (set-twin-screen! t (cadddr args)))]
      [(accessibility) (twin-updates (car args))]
      [(appearance!) (set! mode (car args)) (post! (host-appearance mode))]
      [(resize!)
       (define t (car args))
       (set-twin-w! t (max (cadr args) (window-options-min-width (twin-options t))))
       (set-twin-h! t (max (caddr args) (window-options-min-height (twin-options t))))
       (when (pair? (cdddr args)) (set-twin-scale! t (cadddr args)))
       (post! (host-resize t (twin-w t) (twin-h t) (twin-scale t)))]))
  (values b control))
