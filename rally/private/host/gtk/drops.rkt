#lang racket/base
;; Drags over a window and out of it (rally #16; layer 3, Linux only; drag.rkt has GDK's side). Every step is a signal, so nothing here waits.
(require ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "../native/backend.rkt" "../native/clip-parts.rkt" "../../tree/drag.rkt" "clip.rkt"
         "drag.rkt" (only-in "pointer.rkt" mods-of) "loop.rkt" "gwin.rkt" "clipboard.rkt")
(provide hear-drops! answer-drag! visit-over! begin-drag!)

;; The data is read as the drag comes over the window, so that a target can say whether it takes it. Until it has come,
;; the drag is refused, and a drop waits.
(define (drag-enters! gw drop x y)
  (when (gwin-visit gw) (visit-over! gw))
  (g_object_ref drop)
  (define v (visit drop 'reading x y #f #f 0 #f))
  (set-gwin-visit! gw v)
  (define (known! data)
    (when (eq? (gwin-visit gw) v)   ; it may have gone
      (set-visit-data! v data)
      (if (visit-dropped? v) (ask-drop! gw v) (ask-over! gw v))))
  (if (own-drop? drop) (known! 'own) (read-drop! drop (lambda (wanted folder on-answer) (read-visit! v wanted on-answer)) known!)))

(define (hear-drops! gw)
  (define drops (gtk_drop_target_async_new #f (actions->mask '(copy move))))
  (connect! drops "drag-enter" drag-over-type (lambda (c drop x y data) (drag-enters! gw drop x y) 0))
  (connect! drops "drag-motion" drag-over-type
            (lambda (c drop x y data)
              (define v (gwin-visit gw))
              (cond [v (set-visit-x! v x) (set-visit-y! v y) (ask-over! gw v) (action->mask (visit-answer v))]
                    [else 0])))
  (connect! drops "drag-leave" drag-leave-type
            (lambda (c drop data)
              (define v (gwin-visit gw))
              ;; one that was dropped leaves too, before it is finished
              (when (and v (not (visit-dropped? v))) (visit-over! gw) (post! (host-drag-leave gw)))))
  (connect! drops "drop" drop-type (lambda (c drop x y data) (dropped! gw x y) #t))
  (gtk_widget_add_controller (gwin-area gw) drops))

;; Posts what the driver answers with window-answer-drag!, one answer for each, in order.
(define (ask! gw v make kind)
  (define data (visit-data v))
  (define actions (mask->actions (gdk_drop_get_actions (visit-drop v))))
  (and data (not (eq? data 'reading)) (pair? actions)
       (begin
         (set-gwin-asked! gw (append (gwin-asked gw) (list (cons v kind))))
         (post! (make gw (visit-x v) (visit-y v) data actions (mods-of (keyboard-state))))
         #t)))
(define (ask-over! gw v) (ask! gw v host-drag-over 'over))
(define (ask-drop! gw v) (unless (ask! gw v host-drop 'drop) (visit-over! gw)))
(define (dropped! gw x y)
  (define v (gwin-visit gw))
  (when v
    (set-visit-x! v x) (set-visit-y! v y) (set-visit-dropped?! v #t)
    (unless (eq? (visit-data v) 'reading) (ask-drop! gw v))))

(define (answer-drag! gw action)
  (define asked (gwin-asked gw))
  (when (pair? asked)
    (set-gwin-asked! gw (cdr asked))
    (define v (car (car asked)))
    (when (eq? v (gwin-visit gw))
      (call-as-atomic
       (lambda ()
         (cond
           [(eq? (cdr (car asked)) 'drop) (visit-over! gw action)]
           [else
            (set-visit-answer! v action)
            ;; GDK tells only of moves, so it hears the answer now, not at the next one
            (unless (visit-dropped? v)
              (define mask (action->mask action))
              (gdk_drop_status (visit-drop v) mask mask))]))))))

;; It is over the window no more: a drop is finished with what was done.
(define (visit-over! gw [action #f])
  (define v (gwin-visit gw))
  (set-gwin-visit! gw #f)
  (set-visit-done! v (box action))
  (close-visit! v))
;; Its other application stops answering once the drop is finished, so that waits for what a target asked for.
(define (close-visit! v)
  (when (and (visit-done v) (zero? (visit-reads v)))
    (when (visit-dropped? v) (gdk_drop_finish (visit-drop v) (action->mask (unbox (visit-done v)))))
    (g_object_unref (visit-drop v))))
;; For request-drag-data. A target that asks when the drag has gone gets nothing.
(define (read-visit! v wanted on-answer)
  (call-as-atomic
   (lambda ()
     (cond
       [(visit-done v) (answer-later! on-answer #f #f)]
       [else
        (set-visit-reads! v (add1 (visit-reads v)))
        (read-forms! (drop-source (visit-drop v)) wanted
                     (lambda (form raw)
                       (answer-later! on-answer form raw)
                       (set-visit-reads! v (sub1 (visit-reads v)))
                       (close-visit! v)))]))))

;; The drag one of our windows handed out: (cons gw GdkDrag), or #f. There is one pointer to drag with.
(define outgoing #f)
(define (begin-drag! gw data actions picture)
  (define made (made-parts (drag-data-clip data)))
  (call-as-atomic
   (lambda ()
     (define click (gwin-click gw))
     (define drag
       (and (not outgoing) (not (gwin-closed? gw)) (gwin-native-surface gw) (gtk_gesture_is_active click)   ; a button is down
            (begin-gdk-drag! (gwin-native-surface gw) (gtk_gesture_get_device click) made actions picture)))
     (when drag
       (set! outgoing (cons gw drag))
       (g_signal_connect_data drag "dnd-finished" drag-finished #f #f 0)
       (g_signal_connect_data drag "cancel" drag-cancelled #f #f 0)
       ;; GDK has the pointer from here: the gesture will see no release
       (gtk_event_controller_reset click))
     (and drag #t))))
(define (drag-ended! drag done?)
  (when (and outgoing (ptr-equal? (cdr outgoing) drag))
    (define gw (car outgoing))
    (set! outgoing #f)
    (define done (if done? (mask->actions (gdk_drag_get_selected_action drag)) '()))
    (gdk_drag_drop_done drag done?)
    (g_object_unref drag)
    (post! (host-drag-ended gw (and (pair? done) (car done))))))
(define drag-finished (cb (lambda (drag data) (drag-ended! drag #t)) void-type))
(define drag-cancelled (cb (lambda (drag reason data) (drag-ended! drag #f)) cancel-type))
