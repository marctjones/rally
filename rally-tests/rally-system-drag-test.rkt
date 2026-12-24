#lang racket/base
;; Drags the system carries (rally #16): out of a window, into one from another application, and between two windows, as the
;; driver handles what a backend tells it. The backend is the test one; each system's checks drive its own.
(require rackunit "pixels.rkt" racket/class
         "../rally/private/tree/drag.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/base/geom.rkt" "../rally/private/tree/keys.rkt" "../rally/private/elements/text.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/native/backend.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt")

(define-values (b control) (make-test-backend #:scale 2))
(define (turns) (for ([_ 4]) (native-host-step! b #:timeout 0)))
(define (post! . es) (for ([e (in-list es)]) (control 'post! e)) (turns))
(define (open . children)
  (define nw (open-native-window b (apply column #:align 'stretch children) #:width 200 #:height 200 #:theme light-theme))
  (turns)
  nw)
(define (middle el) (define r (element-absolute-bounds el)) (values (+ (rect-x r) (/ (rect-w r) 2)) (+ (rect-y r) (/ (rect-h r) 2))))

(define plum-file (path->string (path->complete-path "/tmp/plum.txt")))     ; with a drive, on Windows

(define heard '())
(define (hear! . v) (set! heard (cons v heard)))
(define (heard!) (begin0 (reverse heard) (set! heard '())))
(define (taker)
  (drop-target #:over drop-event-action #:on-leave (lambda () (hear! 'left))
               #:on-drop (lambda (e action) (define d (drop-event-data e)) (hear! action (drag-data-text d) (drag-data-files d) (drag-data-value d)))))
(define (place name #:drag [drag #f] #:drop [drop #f]) (text name #:height 40 #:drag drag #:drop drop))

(define preview (text "a pear"))
(define pear
  (place "pear" #:drag (lambda (x y) (drag (drag-data #:text "pear" #:value 'pear) #:preview preview #:on-end (lambda (a) (hear! 'end a))))))
(define near (place "near" #:drop (taker)))
(define far (place "far" #:drop (taker)))
(define w1 (open pear near))
(define w2 (open far (place "nothing")))
(define h1 (native-window-handle w1)) (define h2 (native-window-handle w2))
(define-values (px py) (middle pear)) (define-values (nx ny) (middle near)) (define-values (fx fy) (middle far))
(define (pointer type x y) (make-host-pointer h1 type x y #:button 'left))
(define (drag-out!)
  (post! (pointer 'pointer-down px py) (pointer 'pointer-move (+ px 10) py) (host-frame h1))
  (post! (pointer 'pointer-move -4 py)))
(define both '(copy move))

(test-case "a drag that leaves the window goes to the system, with its preview as a picture"
  (drag-out!)
  (define given (control 'dragged-out))
  (check-eq? (car given) h1)
  (check-equal? (drag-data-text (cadr given)) "pear")
  (check-equal? (caddr given) '(move copy))
  (define picture (cadddr given))
  (check-equal? (list (image-width picture) (image-scale picture))
                (list (inexact->exact (ceiling (rect-w (element-bounds preview)))) 2))
  (define px* (make-bytes (* 4 (image-width picture) (image-height picture))))
  (get-argb-pixels picture 0 0 (image-width picture) (image-height picture) px*)
  (check-true (for/or ([c (in-bytes px*)]) (positive? c)) "something is drawn on it")
  ;; the other application took a copy
  (post! (host-drag-ended h1 'copy))
  (check-equal? (heard!) '((end copy)))
  (check-false (root-dragged (native-window-root w1))))

(test-case "between two windows the value goes too, and the source hears what the target did"
  (drag-out!)
  (post! (host-drag-over h2 fx fy 'own both '()))
  (check-equal? (control 'drag-answer h2) 'move)
  (post! (host-drag-over h2 fx 190 'own both '()))
  (check-equal? (control 'drag-answer h2) #f)
  (check-equal? (heard!) '((left)))
  (post! (host-drag-over h2 fx fy 'own both '()) (host-drop h2 fx fy 'own both '()) (host-drag-ended h1 'copy))
  (check-equal? (heard!) '((left) (move "pear" () pear) (end move)) "a move, whatever the system says"))

(test-case "it comes back to the window it left, and is dropped there"
  (drag-out!)
  (post! (host-drag-over h1 nx ny 'own both '()))
  (check-equal? (control 'drag-answer h1) 'move)
  (post! (host-drag-over h1 nx 190 'own both '()))
  (check-equal? (control 'drag-answer h1) #f)
  (post! (host-drop h1 nx ny 'own both '()))
  (check-equal? (control 'drag-answer h1) 'move "the backend hears what the drop did")
  (post! (host-drag-ended h1 'move))
  (check-equal? (heard!) '((left) (left) (move "pear" () pear) (end move))))

(test-case "given up, or over a window that closed: the source hears that nothing took it"
  (drag-out!)
  (post! (host-drag-over h2 fx fy 'own both '()) (host-drag-leave h2) (host-drag-ended h1 #f))
  (check-equal? (heard!) '((left) (end #f)))
  (check-false (root-dragged (native-window-root w2)))
  ;; the system tells of it once more when it is over: nothing there is ours
  (post! (host-drag-over h2 fx fy 'own both '()) (host-drop h2 fx fy 'own both '()))
  (check-equal? (control 'drag-answer h2) #f)
  (check-equal? (heard!) '()))

(test-case "from another application: copied, and moved only when the person asks for that"
  (define theirs (drag-data #:text "plum" #:files (list plum-file)))
  (post! (host-drag-over h2 fx fy theirs both '()))
  (check-equal? (control 'drag-answer h2) 'copy)
  (check-equal? (root-dragged (native-window-root w2)) theirs)
  ;; which key it is, is the system's: a window has the parameters it was opened with
  (for ([on '(macosx windows)] [mod '(meta shift)])
    (define w (parameterize ([current-key-os on]) (open (place "far" #:drop (taker)))))
    (define h (native-window-handle w))
    (post! (host-drag-over h fx fy theirs both (list mod)))
    (check-equal? (control 'drag-answer h) 'move)
    (native-window-close! w))
  (heard!)
  (post! (host-drag-over h2 fx fy theirs '(move) '()))
  (check-equal? (control 'drag-answer h2) 'move "it allows nothing else")
  (post! (host-drop h2 fx fy theirs both '()))
  (check-equal? (heard!) (list '(left) (list 'copy "plum" (list plum-file) #f)))
  (check-false (root-dragged (native-window-root w2))))

(test-case "a window closed while the system has its drag"
  (define gone (place "gone" #:drag (lambda (x y) (drag (drag-data #:text "g") #:on-end (lambda (a) (hear! 'end a))))))
  (define w3 (open gone))
  (define h3 (native-window-handle w3))
  (define-values (x y) (middle gone))
  (post! (make-host-pointer h3 'pointer-down x y #:button 'left) (make-host-pointer h3 'pointer-move (+ x 9) y #:button 'left)
         (make-host-pointer h3 'pointer-move -5 y #:button 'left))
  (native-window-close! w3)
  (check-equal? (heard!) '((end #f)))
  (post! (host-drag-ended h3 'move))
  (check-equal? (heard!) '() "told once"))

(test-case "a window that waits for a modal one takes no drop, and the source hears that"
  (drag-out!)
  (post! (host-drag-over h2 fx fy 'own both '()))
  (check-equal? (control 'drag-answer h2) 'move)
  (define asks (open-native-window b (text "Sure?") #:title "Ask" #:width 100 #:height 60 #:theme light-theme #:owner w2 #:modal? #t))
  (turns)
  (post! (host-drag-over h2 fx fy 'own both '()))
  (check-equal? (control 'drag-answer h2) #f)
  ;; the drop was on its way already
  (post! (host-drop h2 fx fy 'own both '()) (host-drag-ended h1 'move))
  (check-equal? (heard!) '((left) (end #f)))
  (native-window-close! asks) (turns))
