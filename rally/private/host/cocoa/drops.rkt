#lang racket/base
;; Drags over a window and out of it (rally #16; layer 3, macOS only; drag.rkt has the pasteboard's side).
(require ffi/unsafe "ffi.rkt" "app.rkt" "../native/backend.rkt" "drag.rkt" "../native/turns.rkt" "window-state.rkt")
(provide hold-event! session session? begin-drag! start-session! end-session! drag-over drag-left dropped)

(import-class NSEvent)

;; The last press or move with the left button down: a dragging session begins from the event itself.
(define held-event #f)
(define (hold-event! e) (retain e) (release held-event) (set! held-event e))

;; What the session under way allows, while there is one: a list of actions, or #f.
(define session #f)
(define (session?) (and session #t))

;; The driver hands over a drag that has left window w. It must go to AppKit while the button is held.
(define (begin-drag! w data actions picture)
  (cond
    [(or session (window-closed? w) (not held-event) (not (odd? (tell #:type _NSUInteger NSEvent pressedMouseButtons)))) #f]
    [else (start-session! w held-event data actions picture) #t]))
(define (start-session! w event data actions picture)
  (define items (drag-items data))   ; runs the program's code for a form that is made when it is wanted
  (set! session actions)
  (retain event)
  (call-on-pump!
   (lambda ()
     (guarded (end-session! w 0)
       (define-values (x y) (event-point (window-ns-view w) event))
       (begin-session! (window-ns-view w) event items picture (+ x 12) (+ y 12)))
     (release event))
   #:while (lambda () session)))
(define (end-session! w operation)
  (set! session #f)
  (tell-now! (host-drag-ended w (let ([done (mask->actions operation)]) (and (pair? done) (car done))))))

;; A drag is over the view: what a drop there would do, as an NSDragOperation. AppKit wants it now. The driver is given
;; time to say when AppKit was called by the pump, as in a session of this process; otherwise this is what it said
;; last, and AppKit asks again many times a second.
(define slowest-answer 50)   ; ms
;; AppKit may tell of a drag inside the wait for events, which queueing alone does not end.
(define (tell-now! e) (queue-event! e) (post-dummy-event))
(define (drag-over view info entered?)
  (define w (owner-of view))
  (cond
    [(not w) 0]
    [else
     (define source (tell info draggingSource))
     (when entered?
       (set-window-answer! w #f)
       (set-window-drag-in! w (if (and source (for/or ([o (in-list windows)]) (ptr-equal? (window-ns-view o) source)))
                                  'own
                                  (pasteboard-data (tell info draggingPasteboard)))))
     (define actions (mask->actions (tell #:type _NSUInteger info draggingSourceOperationMask)))
     (cond
       [(and (window-drag-in w) (pair? actions))
        (define last-answer (window-answer w))
        (set-window-answer! w 'asked)
        (tell-now! (drag-event host-drag-over w view info actions))
        (give-turns #:until (lambda () (or (window-closed? w) (not (eq? (window-answer w) 'asked)))) #:most slowest-answer)
        (when (eq? (window-answer w) 'asked) (set-window-answer! w last-answer))
        (action->operation (window-answer w))]
       [else (set-window-answer! w #f) 0])]))
(define (drag-event make w view info actions)
  (define p (tell #:type _NSPoint view convertPoint: #:type _NSPoint (tell #:type _NSPoint info draggingLocation) fromView: #f))
  (make w (NSPoint-x p) (NSPoint-y p) (window-drag-in w) actions (mods-of (tell #:type _NSUInteger NSEvent modifierFlags))))
(define (drag-left view)
  (define w (owner-of view))
  (when w (set-window-drag-in! w #f) (set-window-answer! w #f) (tell-now! (host-drag-leave w))))
(define (dropped view info)
  (define w (owner-of view))
  (define actions (mask->actions (tell #:type _NSUInteger info draggingSourceOperationMask)))
  (define taken? (and w (window-drag-in w) (window-answer w) (pair? actions)))
  (cond
    [taken?
     (define promised? (promised-files? (tell info draggingPasteboard)))
     (set-window-answer! w 'asked)
     (tell-now! (drag-event host-drop w view info actions))
     ;; a target asks for promised files in its #:on-drop, and AppKit wants that before this returns
     (when promised?
       (give-turns #:until (lambda () (or (window-closed? w) (not (eq? (window-answer w) 'asked)))) #:most slowest-drop))
     (set-window-drag-in! w #f)
     (set-window-answer! w #f)]
    [else (drag-left view)])
  (and taken? #t))
(define slowest-drop 2000)   ; ms
