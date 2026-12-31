#lang racket/base
;; A small program of stable names alone (rally #699): tasks, with a drawing of how many are done. It stands for the programs that people
;; wrote, so IT IS NEVER CHANGED: when it no longer works, Rally has broken its promise (docs/DESIGN.md 13.2).
;; rally-tests/rally-stable-names-test.rkt runs it, and looks that it uses nothing that is not promised.
(require racket/list racket/string "../rally/main.rkt" (only-in "../rally/draw.rkt" fill-rect! fill-rounded-rect! draw-label! font text-size))
(provide open-tasks tasks)

(struct task (name done? weight) #:transparent)
(define tasks (mutable-items (list (task "Read the contract" #t 2) (task "Call the client" #f 1) (task "Write the letter" #f 3))))
(define (set-done! i done?) (items-set! tasks i (let ([t (items-ref tasks i)]) (task (task-name t) done? (task-weight t)))))

(define weights '(1 2 3))
(define (weight-name w) (list-ref '("Light" "Usual" "Heavy") (sub1 w)))

(define (open-tasks)
  (define wanted (signal "" #:name 'wanted))
  (define weight (signal 2))
  (define only-open? (signal #f))
  (define notes (signal "Nothing yet"))
  (define scheme (signal 'light))
  (define enough? (signal-map (lambda (s) (positive? (string-length (string-trim s)))) wanted))
  (define done-part
    (computed (lambda ()
                (signal-ref (items-revision tasks))
                (let ([all (items->list tasks)])
                  (if (null? all) 0 (/ (count task-done? all) (length all)))))))
  (define shown
    (items-sort string<? #:key task-name
                (items-filter (signal-map (lambda (open?) (lambda (t) (not (and open? (task-done? t))))) only-open?) tasks)))
  (define (add!)
    (when (signal-ref enough?)
      (with-transaction
        (items-append! tasks (task (string-trim (signal-ref wanted)) #f (signal-ref weight)))
        (signal-set! wanted ""))))
  (define (task-row t)
    (row #:gap 8 #:align 'center
         (checkbox (task-name t) #:checked? (task-done? t)
                   #:on-change (lambda (on?) (set-done! (index-of (items->list tasks) t) on?)))
         (text (weight-name (task-weight t)) #:foreground "gray")))
  (define (draw-part g w h look)
    (fill-rect! g "white" 0 0 w h)
    (fill-rounded-rect! g "seagreen" 0 0 (* w (signal-ref done-part)) h 4)
    (define words (font #:size 12))
    (define-values (wide high) (text-size "Done" words))
    (draw-label! g "Done" 6 (/ (- h high) 2) words "black"))
  (define tasks-page
    (column #:gap 8 #:padding 12 #:grow 1
            (row #:gap 8 #:align 'center
                 (text-field wanted #:name "New task" #:placeholder "What is to be done?" #:grow 1
                             #:on-change (lambda (s) (signal-set! wanted s)) #:on-enter (lambda (_) (add!)))
                 (choice weights #:label weight-name #:name "Weight" #:selected weight #:on-change (lambda (w) (signal-set! weight w)))
                 (button "Add" #:enabled? enough? #:action add!))
            (switch "Only what is open" #:checked? only-open? #:on-change (lambda (on?) (signal-set! only-open? on?)))
            (scroll-area #:grow 1 (keyed-view (computed (lambda () (signal-ref (items-revision shown)) (items->list shown))) #:key task-name task-row))
            (canvas (signal-map (lambda (_) (lambda (g w h look) (draw-part g w h look))) done-part) #:name "How much is done" #:height 24)
            (progress #:name "Done" #:value done-part)))
  (define names-page
    (split-pane #:grow 1
                (list-view #:name "Names" #:grow 1 #:source (list-source tasks #:key task-name #:label task-name)
                           #:empty "No tasks" #:on-select (lambda (t) (signal-set! notes (task-name t))))
                (column #:padding 8 (text notes #:wrap? #t))))
  (define look-page
    (column #:gap 8 #:padding 12
            (radio-group '(light dark) #:label symbol->string #:name "Look" #:selected scheme #:on-change (lambda (s) (signal-set! scheme s)))))
  (open-window #:title "Tasks" #:width 480 #:height 420 #:min-width 300 #:min-height 200
               #:follow-appearance (lambda (_look) (if (eq? (signal-ref scheme) 'dark) dark-theme light-theme))
               (tabs #:name "Pages" #:grow 1
                     (list (tab 'tasks "Tasks" (lambda () tasks-page)) (tab 'names "Names" (lambda () names-page)) (tab 'look "Look" (lambda () look-page))))))

(module+ main
  (void (open-tasks))
  (wait-for-windows))
