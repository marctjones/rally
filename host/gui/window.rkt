#lang racket/base
;; The racket/gui host's windows (layer 8): the same operations as the Cocoa host's
;; (host/cocoa/window.rkt), on a frame% holding one rally-surface% (surface.rkt). host/window.rkt
;; picks one of the two at startup; this one runs everywhere racket/gui does and is the fallback.
;;
;;   (open-window tree #:title #:width #:height #:theme #:on-close) -> window
;;   (window-root w)  (window-close! w)  (window-set-title! w s)  (window-closed? w)
;;   (window-run-frame! w)   a frame now, painted to the screen (benchmarks, tests)
;;   (window-surface w)      the rally-surface%
;;   (set-menu-bar! mb)      menu-bar.rkt's data in every open window's menu-bar%, updated in place
;;   (wait-for-windows)      until every window is closed
(require racket/class racket/gui/base racket/list
         "surface.rkt" "../../root.rkt" "../../menu-bar.rkt" (only-in "../../element.rkt" element?))
(provide open-window window? window-root window-close! window-set-title! window-closed? window-run-frame!
         window-surface window-frame set-menu-bar! wait-for-windows)

(struct window (frame surface [closed? #:mutable] [menus #:mutable]))

(define windows '())
(define all-closed (make-semaphore 0))
(define current-bar #f)

(define (open-window tree #:title [title ""] #:width [width 480] #:height [height 320]
                     #:theme [theme #f] #:on-close [on-close (lambda () #t)])
  (unless (element? tree) (raise-argument-error 'open-window "element?" tree))
  (define w-box (box #f))
  (define f (new (class frame%
                   (super-new)
                   (define/augment (can-close?) (on-close))
                   (define/augment (on-close) (closed! (unbox w-box))))
                 [label title] [width width] [height height]))
  (define s (new rally-surface% [parent f] [tree tree] [theme theme]))
  (define w (window f s #f '()))
  (set-box! w-box w)
  (set! windows (cons w windows))
  (when current-bar (install-bar! w current-bar))
  (send f show #t)
  (send s focus)
  w)

(define (closed! w)
  (unless (window-closed? w)
    (set-window-closed?! w #t)
    (set! windows (remq w windows))
    (when (null? windows) (semaphore-post all-closed))))

(define (window-root w) (send (window-surface w) get-root))
(define (window-close! w) (send (window-frame w) show #f) (closed! w))
(define (window-set-title! w s) (send (window-frame w) set-label s))
(define (window-run-frame! w)
  (send (window-surface w) run-frame!)
  (send (window-surface w) refresh-now))
(define (wait-for-windows) (unless (null? windows) (yield all-closed)))

;; ---- the menu bar: one menu-bar% per frame, updated in place ----------------------------------------

;; (window-menus w): per menu, (cons menu% items), items the menu-item% or separator-menu-item% shown
(define (set-menu-bar! mb)
  (set! current-bar mb)
  (for ([w (in-list windows)]) (install-bar! w mb)))

(define (install-bar! w mb)
  (define f (window-frame w))
  (define bar (or (send f get-menu-bar) (new menu-bar% [parent f])))
  (define menus (menu-bar*-menus mb))
  (define old (window-menus w))
  (define slots
    (for/list ([m (in-list menus)] [i (in-naturals)])
      (define slot (and (< i (length old)) (list-ref old i)))
      (define menu (if slot (car slot) (new menu% [parent bar] [label (bar-menu*-label m)])))
      (unless (equal? (send menu get-label) (bar-menu*-label m)) (send menu set-label (bar-menu*-label m)))
      (cons menu (update-items! menu (if slot (cdr slot) '()) (bar-menu*-items m)))))
  (for ([slot (in-list (drop old (min (length old) (length menus))))]) (send (car slot) delete))
  (set-window-menus! w slots))

(define (shortcut-of c)
  (define s (menu-command*-shortcut c))
  (if (and s (char? (shortcut-key s)))
      (values (shortcut-key s)
              (let ([ms (for/list ([m (in-list (shortcut-mods s))])
                          (case m [(meta) 'cmd] [(control) 'ctl] [(alt) 'option] [else m]))])
                (if (eq? (system-type 'os) 'macosx) ms (map (lambda (m) (if (eq? m 'cmd) 'ctl m)) ms))))
      (values #f #f)))

(define (update-items! menu old items)
  ;; a position keeps its item when its kind is unchanged; otherwise everything after it is rebuilt
  ;; (racket/gui appends items only at the end)
  (define kept
    (let loop ([old old] [items items] [acc '()])
      (cond
        [(or (null? old) (null? items)) (reverse acc)]
        [(and (menu-separator? (car items)) (is-a? (car old) separator-menu-item%)) (loop (cdr old) (cdr items) (cons (car old) acc))]
        [(and (menu-command*? (car items)) (is-a? (car old) checkable-menu-item%))
         (define it (car old)) (define c (car items))
         (unless (equal? (send it get-label) (menu-command*-label c)) (send it set-label (menu-command*-label c)))
         (unless (eq? (send it is-enabled?) (menu-command*-enabled? c)) (send it enable (menu-command*-enabled? c)))
         (when (is-a? it checkable-menu-item%)
           (unless (eq? (send it is-checked?) (menu-command*-checked? c)) (send it check (menu-command*-checked? c))))
         (define-values (key mods) (shortcut-of c))
         (unless (equal? (send it get-shortcut) key) (send it set-shortcut key))
         (when (and mods (not (equal? (send it get-shortcut-prefix) mods))) (send it set-shortcut-prefix mods))
         (hash-set! item-actions it (menu-command*-action c))
         (loop (cdr old) (cdr items) (cons it acc))]
        [else (reverse acc)])))
  (for ([it (in-list (drop old (length kept)))]) (send it delete))
  (append kept
          (for/list ([c (in-list (drop items (length kept)))])
            (cond
              [(menu-separator? c) (new separator-menu-item% [parent menu])]
              [else
               (define-values (key mods) (shortcut-of c))
               (define it (new checkable-menu-item% [parent menu] [label (menu-command*-label c)]
                               [checked (menu-command*-checked? c)] [shortcut key]
                               [shortcut-prefix (or mods (get-default-shortcut-prefix))]
                               [callback (lambda (it e) ((hash-ref item-actions it void)))]))
               (send it enable (menu-command*-enabled? c))
               (hash-set! item-actions it (menu-command*-action c))
               it]))))
(define item-actions (make-weak-hasheq))
