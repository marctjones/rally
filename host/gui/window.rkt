#lang racket/base
;; The racket/gui host's windows (layer 8): the same operations as the Cocoa host's
;; (host/cocoa/window.rkt), on a frame% holding one rally-surface% (surface.rkt). host/window.rkt
;; picks one of the two at startup; this one runs everywhere racket/gui does and is the fallback.
;;
;;   (open-window tree #:title #:width #:height #:theme #:follow-appearance #:on-close) -> window
;;       on-close: a thunk run once when the person closes the window (not by window-close!)
;;   (window-root w)  (window-close! w)  (window-set-title! w s)  (window-closed? w)
;;   (window-run-frame! w)   a frame now, painted to the screen (benchmarks, tests)
;;   (window-surface w)      the rally-surface%
;;   (set-menu-bar! mb)      menu-bar.rkt's data in every open window's menu-bar%, updated in place
;;   (wait-for-windows)      until every window is closed
;;   (call-soon thunk)  (call-after ms thunk) -> cancel thunk     on the windows' eventspace
;;   (clipboard-text)  (set-clipboard-text! s)                     plain text, the-clipboard
;;   (choose-file w mode on-done #:title #:directory #:name #:filters #:multiple?)
;;       get-file, get-file-list or put-file, then (on-done paths-or-#f), on the eventspace
;;   (system-appearance) -> 'light or 'dark    mrlib/panel-wob's guess at the desktop's mode
;;   (ask-choice w message buttons on-done #:title #:detail #:default)   message-box/custom, then
;;       (on-done index-or-#f), on the eventspace
;;   (wait-for-answer start) -> v     yield to the eventspace until start's done is called
(require racket/class racket/gui/base racket/list racket/string racket/math (only-in mrlib/panel-wob white-on-black-panel-scheme?)
         "surface.rkt" "../../root.rkt" "../../menu-bar.rkt" (only-in "../../element.rkt" element?))
(provide open-window window? window-root window-close! window-set-title! window-closed? window-run-frame!
         window-surface window-frame set-menu-bar! wait-for-windows
         call-soon call-after clipboard-text set-clipboard-text! choose-file system-appearance
         ask-choice wait-for-answer)

(struct window (frame surface [closed? #:mutable] [menus #:mutable]))

(define windows '())
(define all-closed (make-semaphore 0))
(define current-bar #f)

(define (open-window tree #:title [title ""] #:width [width 480] #:height [height 320]
                     #:theme [theme0 #f] #:follow-appearance [follow #f]
                     #:on-close [on-close void])
  (define theme (if follow (follow (system-appearance)) theme0))
  (define on-close-thunk on-close)
  (unless (element? tree) (raise-argument-error 'open-window "element?" tree))
  (define w-box (box #f))
  (define f (new (class frame%
                   (super-new)
                   ;; on-close runs only when the person closes the frame; window-close! hides it
                   (define/augment (on-close) (on-close-thunk) (closed! (unbox w-box))))
                 [label title] [width width] [height height]))
  (define s (new rally-surface% [parent f] [tree tree] [theme theme]))
  (define w (window f s #f '()))
  (set-box! w-box w)
  (set! windows (cons w windows))
  (when follow (set! followers (cons (cons w follow) followers)) (watch-appearance!))
  (when current-bar (install-bar! w current-bar))
  (send f show #t)
  (send s focus)
  w)

(define (closed! w)
  (unless (window-closed? w)
    (set-window-closed?! w #t)
    (set! windows (remq w windows))
    (set! followers (filter (lambda (p) (not (eq? (car p) w))) followers))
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

;; ---- services: the eventspace, the clipboard, file dialogs, the desktop's appearance ----------------

(define (call-soon thunk) (queue-callback thunk #t))
(define (call-after ms thunk)
  (define t (new timer% [notify-callback thunk] [interval (max 1 (exact-round ms))] [just-once? #t]))
  (lambda () (send t stop)))

(define (clipboard-text) (send the-clipboard get-clipboard-string 0))
(define (set-clipboard-text! s) (send the-clipboard set-clipboard-string s 0))

;; racket/gui's filters are (list label "glob;glob")
(define (gui-filters filters)
  (for/list ([f (in-list filters)]) (list (car f) (string-join (cadr f) ";"))))
(define (choose-file w mode on-done #:title [title #f] #:directory [dir #f] #:name [name #f]
                     #:filters [filters '()] #:multiple? [multiple? #f])
  (call-soon
   (lambda ()
     (define parent (and w (not (window-closed? w)) (window-frame w)))
     (define fs (if (null? filters) '(("Any" "*.*")) (gui-filters filters)))
     (define r
       (case mode
         [(save) (let ([p (put-file title parent dir name #f '() fs)]) (and p (list p)))]
         [else (if multiple?
                   (get-file-list title parent dir name #f '() fs)
                   (let ([p (get-file title parent dir name #f '() fs)]) (and p (list p))))]))
     (on-done (and r (map path->string r))))))

(define (system-appearance) (if (white-on-black-panel-scheme?) 'dark 'light))

;; message-box/custom's buttons are numbered from 1, and it shows at most three
(define (ask-choice w message buttons on-done #:title [title #f] #:detail [detail #f] #:default [default #f])
  (call-soon
   (lambda ()
     (define parent (and w (not (window-closed? w)) (window-frame w)))
     (define (label i) (and (< i (length buttons)) (list-ref buttons i)))
     (define r (message-box/custom (or title "") (if detail (string-append message "\n\n" detail) message)
                                   (label 0) (label 1) (label 2) parent
                                   (append '(caution)
                                           (if default
                                               (list (string->symbol (format "default=~a" (add1 default))))
                                               '(no-default)))
                                   #f))
     (on-done (and r (sub1 r))))))

(define (wait-for-answer start)
  (define done (make-semaphore 0))
  (define answer #f)
  (start (lambda (v) (set! answer v) (semaphore-post done) (void)))
  (if (eq? (current-thread) (eventspace-handler-thread (current-eventspace)))
      (yield done)
      (semaphore-wait done))
  answer)

;; Windows opened with #:follow-appearance get their theme again when the desktop's mode changes,
;; where racket/gui reports it (application-dark-mode-handler; macOS only).
(define followers '()) ; (cons window follow)
(define watching? #f)
(define (watch-appearance!)
  (unless watching?
    (set! watching? #t)
    (define handler (dynamic-require 'racket/gui/base 'application-dark-mode-handler (lambda () #f)))
    (when handler
      (handler (lambda ()
                 (define mode (system-appearance))
                 (for ([p (in-list followers)])
                   (send (window-surface (car p)) set-theme ((cdr p) mode))))))))
