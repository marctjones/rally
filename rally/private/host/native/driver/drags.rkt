#lang racket/base
;; Drags that the system has (rally #16).
(require racket/math "../../../tree/action.rkt" "../../../base/geom.rkt" "../../../tree/element.rkt" "../../../runtime/root.rkt"
         "../../../tree/drag.rkt" (only-in "../../../tree/keys.rkt" current-key-os) "../../../drawing/drawing-backend.rkt" "../backend.rkt"
         "window.rkt" "frames.rkt")
(provide (struct-out outgoing) out hand-out! handed-back! told)

;; The drag a window handed to the system, while the system has it: there is one pointer, so one at most. done: what
;; a window of this process did with it, or 'elsewhere, when only the system can say.
(struct outgoing (window drag [done #:mutable]))
(define out #f)

(define (hand-out! nw d)
  ;; the backend makes the forms of what is dragged, which may run the program's code
  (define took? (perform #:default #f (backend-window-begin-drag! (native-window-backend nw))
                         (native-window-handle nw) (drag-dragged d) (drag-actions d) (preview-picture nw)))
  (when took? (set! out (outgoing nw d 'elsewhere)))
  took?)
(define (handed-back! action)
  (define o out)
  (set! out #f)
  (when (and o (not (native-window-closed? (outgoing-window o))))
    (define done (outgoing-done o))
    (root-drag-ended! (native-window-root (outgoing-window o)) (if (eq? done 'elsewhere) action done))))

;; The drag's preview as a picture, or #f when it has none or was not laid out yet.
(define (preview-picture nw)
  (define r (native-window-root nw))
  (define el (root-drag-preview r))
  (define-values (w h) (if el (let ([b (element-bounds el)]) (values (exact-ceiling (rect-w b)) (exact-ceiling (rect-h b)))) (values 0 0)))
  (and (positive? w) (positive? h)
       (let ([f (new-frame w h ((backend-window-scale (native-window-backend nw)) (native-window-handle nw)) '() #:transparent? #t)])
         (root-paint-element! r el f)
         ((drawing-backend-read-frame (frame-backend f)) f))))

;; What a drag the system tells of carries, and what may be done with it; #f for this process's own when it is over.
;; What comes from another application is copied, and moved only when the person holds the key for that (as the
;; systems do between applications): a target that would take either must not make the other one lose it.
(define (told data actions mods)
  (define move-key (if (eq? (current-key-os) 'macosx) 'meta 'shift))
  (cond [(eq? data 'own) (values (and out (drag-dragged (outgoing-drag out))) actions)]
        [(and (memq 'copy actions) (memq 'move actions)) (values data (if (memq move-key mods) '(move) '(copy)))]
        [else (values data actions)]))
