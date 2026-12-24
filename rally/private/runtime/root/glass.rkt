#lang racket/base
;; Glass, which blurs what is under it, and what the system lays behind the window (rally #262).
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../drawing/material.rkt" "state.rkt" "scene.rkt" "effects.rkt")
(provide with-glass root-set-backdrops! tell-backdrops! time-glass!)

;; Damage in the window, grown until each glass is in one of the rectangles, with its reach, or in none.
(define (with-glass r rects window)
  (define panes
    (for*/list ([(el under) (in-hash (root-glazed r))] #:when (and (glass? under) (element-shown? el))
                [shown (in-value (rect-intersect (carried r el (element-bounds el) #f) window))] #:unless (rect-empty? shown))
      (rect-intersect (grown shown (* 3 (glass-sigma under))) window)))
  (define (meets? q pane) (not (rect-empty? (rect-intersect q pane))))
  (define (holds? q pane)     ; but for what rounding leaves
    (define both (rect-intersect q pane))
    (and (< (- (rect-w pane) (rect-w both)) 1e-3) (< (- (rect-h pane) (rect-h both)) 1e-3)))
  (let grow ([rects rects])
    (define next
      (for/fold ([rects rects]) ([pane (in-list panes)])
        (define-values (touching apart) (partition (lambda (q) (meets? q pane)) rects))
        (if (or (null? touching) (and (null? (cdr touching)) (holds? (car touching) pane)))
            rects
            (cons (foldl rect-union pane touching) apart))))
    (if (eq? next rects) rects (grow (merge-damage next)))))
;; The system's glass, which the host lays behind the window where the frame is clear (tree/backdrop.rkt). names: what it has.
(define (root-set-backdrops! r names show!)
  (set-root-backdrop-host! r (cons names show!))
  (root-theme-changed! r))
(define (tell-backdrops! r)
  (define host (root-backdrop-host r))
  (when host
    (define window (rect 0 0 (root-width r) (root-height r)))
    (define now
      (sort (for*/list ([(el under) (in-hash (root-glazed r))] #:when (and (behind? under) (element-shown? el))
                        [popup? (in-value (and (memq (element-root el) (root-surfaced r)) #t))]
                        [all (in-value (carried r el (element-bounds el) #f))]
                        [shown (in-value (if popup? all (rect-intersect all window)))] #:unless (rect-empty? shown))
              ;; in the window the frame is clear in the corners too, so the host fills them
              (backdrop (behind-name under) shown (if popup? (behind-radius under) 0) (behind-dark? under) popup?))
            (lambda (a b) (or (< (rect-y a) (rect-y b)) (and (= (rect-y a) (rect-y b)) (< (rect-x a) (rect-x b)))))
            #:key backdrop-rect))
    (unless (equal? now (root-backdrops r))
      (set-root-backdrops! r now)
      ((cdr host) now))))
(define glass-budget 40)
(define-logger rally)
(define (time-glass! r ms)
  (when (< (root-slow r) slow-frames)
    (set-root-slow! r (if (> ms glass-budget) (add1 (root-slow r)) 0))
    (when (= (root-slow r) slow-frames)
      (log-rally-warning "glass: ~a frames in a row took over ~a ms to paint, so this window shows its materials' fallbacks" slow-frames glass-budget)
      (for ([el (in-hash-keys (root-glazed r))]) (effect-due! r el))
      ((root-request r)))))
