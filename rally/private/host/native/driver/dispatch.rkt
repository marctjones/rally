#lang racket/base
;; What the driver does with each event of a backend's (backend.rkt lists them).
(require "../../../tree/action.rkt" "../../../tree/signal.rkt" (only-in "../../../tree/paste-check.rkt" call-as-input) "../../../runtime/root.rkt" "../../../runtime/accessibility-bridge.rkt"
         "../backend.rkt" "work.rkt" "window.rkt" "frames.rkt" "drags.rkt" "opening.rkt" "dialogs.rkt")
(provide dispatch! input? event-window)

(define (dispatch! b e)
  (cond
    ;; even when the window closed meanwhile, the caller hears how its dialog ended
    [(host-file-chosen? e)
     (answer! (host-file-chosen-token e) (host-file-chosen-paths e))]
    [(host-choice-made? e)
     (answer! (host-choice-made-token e) (host-choice-made-index e))]
    ;; a menu-bar.rkt command's action (the backend passes it as the id). The bar may be the application's, so
    ;; the action runs even when its window has closed
    [(host-menu? e)
     (define a (host-menu-id e))
     (define nw (window-of b (host-menu-window e)))
     (when (procedure? a) (call-as-input #f (lambda () (if nw (root-perform! (native-window-root nw) a) (perform a)))))]
    ;; the look the windows already have is no change, whoever says so
    [(host-appearance? e)
     (unless (equal? (host-appearance-look e) (signal-peek (look-signal b)))
       (signal-set! (look-signal b) (host-appearance-look e)))]
    [(host-drag-ended? e) (handed-back! (host-drag-ended-action e))]
    ;; a service's own news (tree/service.rkt): the driver knows nothing of it
    [(host-call? e) ((host-call-thunk e))]
    ;; whether windows have frames meanwhile is host-seen's to say
    [(host-life? e) (signal-set! (work-life (work-of b)) (host-life-state e))]
    [(host-memory-low? e) (collect-garbage)]
    [else
     (define nw (window-of b (event-window e)))
     (when nw
       (define r (native-window-root nw))
       (define waits-for (blocker nw))
       (cond
         [(and waits-for (or (asks-for-window? e) (input? e))) (when (asks-for-window? e) (native-window-to-front! waits-for))]
         [(host-frame? e) (render! nw)]
         [(host-resize? e) (give-wanted-size! nw) (note-place! nw) (request! nw)]
         [(host-move? e) (note-place! nw)]
         [(host-metrics-changed? e) (note-metrics! nw)]
         [(host-popup-moved? e) (request! nw)]
         [(host-popups-dismissed? e) (root-dismiss-overlays! r)]
         [(host-seen? e) (note-seen! nw (host-seen-seen? e))]
         [(host-close? e) (native-window-request-close! nw)]
         [(host-pointer? e)
          (root-pointer! r (host-pointer-type e) (host-pointer-x e) (host-pointer-y e)
                         #:button (or (host-pointer-button e) 'left) #:clicks (max 1 (host-pointer-clicks e))
                         #:mods (host-pointer-mods e) #:device (host-pointer-device e) #:id (host-pointer-id e)
                         #:pressure (host-pointer-pressure e) #:time (host-pointer-time e))
          (update-cursor! nw)]
         [(host-wheel? e)
          (root-pointer! r 'wheel (host-wheel-x e) (host-wheel-y e) #:dx (host-wheel-dx e) #:dy (host-wheel-dy e)
                         #:mods (host-wheel-mods e) #:phase (host-wheel-phase e) #:time (host-wheel-time e))]
         [(host-gesture? e)
          (root-gesture! r (host-gesture-type e) (host-gesture-x e) (host-gesture-y e) #:phase (host-gesture-phase e)
                         #:scale (host-gesture-scale e) #:angle (host-gesture-angle e)
                         #:direction (host-gesture-direction e) #:mods (host-gesture-mods e) #:time (host-gesture-time e))]
         [(host-key? e) (root-key! r (host-key-type e) (host-key-key e) #:mods (host-key-mods e) #:unshifted (host-key-unshifted e))]
         [(host-text? e) (text-input! r e)]
         ;; a window that waits for a modal one takes no drop
         [(host-drag-over? e)
          (define-values (data actions)
            (if waits-for (values #f '()) (told (host-drag-over-data e) (host-drag-over-actions e) (host-drag-over-mods e))))
          (unless data (root-drag-leave! r))
          ((backend-window-answer-drag! (native-window-backend nw)) (native-window-handle nw)
           (and data (root-drag-over! r (host-drag-over-x e) (host-drag-over-y e) data #:actions actions
                                      #:mods (host-drag-over-mods e))))]
         [(host-drag-leave? e) (root-drag-leave! r)]
         [(host-drop? e)
          (define-values (data actions)
            (if waits-for (values #f '()) (told (host-drop-data e) (host-drop-actions e) (host-drop-mods e))))
          (unless data (root-drag-leave! r))
          (define done
            (and data (root-drop! r (host-drop-x e) (host-drop-y e) data #:actions actions #:mods (host-drop-mods e))))
          (when (and out (eq? (host-drop-data e) 'own)) (set-outgoing-done! out done))
          ((backend-window-answer-drag! (native-window-backend nw)) (native-window-handle nw) done)]
         [(host-focus? e)
          (when (and waits-for (host-focus-in? e)) (native-window-to-front! waits-for))
          (unless (host-focus-in? e) (root-dismiss-overlays! r))   ; the person turned to another window
          (signal-set! (native-window-active nw) (host-focus-in? e))
          (perform (native-window-on-activate nw) (host-focus-in? e))]
         [(host-accessibility-action? e)
          (define s (native-window-session nw))
          ;; AccessKit's click is press, toggle or select, whichever the node has
          (define a (host-accessibility-action-action e))
          (when s
            (for/or ([act (in-list (if (memq a '(press click)) '(press toggle select) (list a)))])
              (call-as-input #f (lambda () (accessibility-action! s (host-accessibility-action-id e) act (host-accessibility-action-arg e))))))]))]))

;; What a window that waits for a modal one does not hear: input, and the person's wish to close it. A press, a key and a
;; wish to have the window at all are answered with the modal one.
(define (input? e) (or (host-pointer? e) (host-wheel? e) (host-gesture? e) (host-key? e) (host-text? e) (host-accessibility-action? e)))
(define (asks-for-window? e)
  (or (host-close? e) (and (host-pointer? e) (eq? (host-pointer-type e) 'pointer-down))
      (and (host-key? e) (eq? (host-key-type e) 'key-down))))

(define (event-window e)
  (cond [(host-pointer? e) (host-pointer-window e)] [(host-wheel? e) (host-wheel-window e)]
        [(host-gesture? e) (host-gesture-window e)]
        [(host-key? e) (host-key-window e)] [(host-text? e) (host-text-window e)]
        [(host-resize? e) (host-resize-window e)] [(host-move? e) (host-move-window e)] [(host-frame? e) (host-frame-window e)]
        [(host-close? e) (host-close-window e)] [(host-focus? e) (host-focus-window e)]
        [(host-accessibility-action? e) (host-accessibility-action-window e)]
        [(host-file-chosen? e) (host-file-chosen-window e)]
        [(host-choice-made? e) (host-choice-made-window e)]
        [(host-popup-moved? e) (host-popup-moved-window e)] [(host-popups-dismissed? e) (host-popups-dismissed-window e)] [(host-seen? e) (host-seen-window e)]
        [(host-metrics-changed? e) (host-metrics-changed-window e)]
        [(host-drag-over? e) (host-drag-over-window e)] [(host-drag-leave? e) (host-drag-leave-window e)]
        [(host-drop? e) (host-drop-window e)] [(host-drag-ended? e) (host-drag-ended-window e)]
        [(host-menu? e) (host-menu-window e)]
        [else #f]))

;; An input method's composition and committed text go to the focused element, which draws the
;; composition inline.
(define (text-input! r e)
  (root-text-input! r (host-text-type e) (host-text-text e) #:start (host-text-start e) #:length (host-text-length e)))
