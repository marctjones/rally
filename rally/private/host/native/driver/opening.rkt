#lang racket/base
;; A window opened, resized and closed, and what it shows of its document.
(require racket/contract/base ffi/unsafe/custodian "../../../tree/action.rkt" "../../../tree/signal.rkt" "../../../base/geom.rkt"
         "../../../runtime/root.rkt" "../../../runtime/accessibility-bridge.rkt" "../backend.rkt" "../placement.rkt" "work.rkt" "window.rkt"
         "frames.rkt" "drags.rkt")
(provide can-close/c open-native-window native-window-set-title! native-window-resize! give-wanted-size! native-window-close!
  native-window-request-close!)

(define can-close/c (or/c (-> any/c) (-> (-> any) any)))

(define (open-native-window b tree #:title [title "Rally"] #:edited? [edited? #f] #:file [file #f] #:width [w 640] #:height [h 480]
                            #:theme [theme #f] #:follow-appearance [given-follow #f] #:can-close? [can-close? (lambda () #t)]
                            #:on-close [on-close void]
                            #:on-activate [on-activate void]
                            #:x [x #f] #:y [y #f] #:screen [screen #f] #:placement [placement #f]
                            #:min-width [min-width 0] #:min-height [min-height 0] #:resizable? [resizable? #t]
                            #:owner [owner #f] #:modal? [modal? #f] #:icon [icon #f] #:clock [clock current-inexact-milliseconds]
                            #:by-hand? [by-hand? #f])
  (when (and owner (native-window-closed? owner))
    (raise-arguments-error 'open-window "the owner is closed" "owner" owner))
  (when (and modal? (not owner))
    (raise-arguments-error 'open-window "a modal window needs an owner" "modal?" modal?))
  (ensure-started! b)
  (define displays ((backend-screens b)))
  (when (and screen (not placement) (>= screen (length displays)))
    (raise-arguments-error 'open-window "no display has this index" "screen" screen "displays" (length displays)))
  ;; in the settings of now, whenever it runs, and still heard by the computed signal below
  (define follow
    (and given-follow (let ([opener (settings-now)]) (lambda (look) (in-settings opener (keep-reading (lambda () (given-follow look))))))))
  ;; The theme that follow gives, again when the desktop's look or a signal that follow reads changes; #f when it fails.
  (define followed
    (and follow
         (computed (lambda () (let ([look (signal-ref (look-signal b))]) (perform #:default #f follow look))) #:equal? eq?)))
  (define t (if followed (signal-peek followed) theme))
  (define nw-box (box #f))
  ;; the root is there before its window, which may open at the size of what the root holds
  (define r (make-root tree #:theme t #:scale (if (pair? displays) (host-screen-scale (list-ref displays (or screen 0))) 1)
                       #:clock clock
                       #:request-frame (lambda () (request! (unbox nw-box)))))
  (when follow (set-root-theme-maker! r (lambda () (follow ((backend-appearance b))))))
  (define sized? (and (not placement) (or (eq? w 'content) (eq? h 'content))))
  (define-values (w0 h0 least-w least-h) (opening-size r w h min-width min-height (and (pair? displays) (list-ref displays (or screen 0)))))
  (define-values (w1 h1) (if placement (values (placement-width placement) (placement-height placement)) (values w0 h0)))
  (define-values (x1 y1 screen1)
    (cond [placement (values (placement-x placement) (placement-y placement) (screen-of placement displays))]
          [(or x y screen) (values x y screen)]
          ;; with no place of its own, over the middle of its owner
          [owner (define at (native-window-placement owner))
                 (define-values (ox oy) (centred-in at w1 h1))
                 (values ox oy (screen-of at displays))]
          ;; a window with a place is brought wholly into what is free of its display, which one as large as what it holds may need
          [(and sized? (pair? displays)) (values #f #f 0)]
          [else (values #f #f #f)]))
  (define state (if placement (placement-state placement) 'normal))
  (define handle
    ((backend-open-window b)
     (make-window-options (title-shown b (now title) (now edited?)) w1 h1 #:x x1 #:y y1 #:screen screen1 #:maximized? (eq? state 'maximized)
                          #:min-width least-w #:min-height least-h #:resizable? resizable?
                          #:owner (and owner (native-window-handle owner)) #:modal? modal? #:icon icon)))
  (define-values (cw ch) ((backend-window-size b) handle))
  (define scale ((backend-window-scale b) handle))
  (root-resize! r (points cw) (points ch) scale)
  (define nw (native-window b handle r #f #f #f '() #f can-close? on-close on-activate owner modal? 'default (hasheq) (now title) (now edited?) '() (cons least-w least-h) #f (and (not by-hand?) (settings-now)) (make-semaphore 0) by-hand? 0 '()
                            (signal ((backend-window-placement b) handle) #:name 'window-placement)
                            (signal (cons (points cw) (points ch)) #:name 'window-size) (signal #f #:name 'window-active)))
  (set-box! nw-box nw)
  (when (backend-popups b) (root-set-popup-host! r (popup-host-of nw (backend-popups b))))
  (add-window! nw)
  (root-set-drag-out! r (lambda (d) (hand-out! nw d)))
  (attach-bridge! nw)
  (when modal?
    (root-dismiss-overlays! (native-window-root owner))
    (let-go-of-pointer! (native-window-root owner)))
  (when (eq? state 'fullscreen) ((backend-window-set-fullscreen! b) handle (or screen1 0)))
  (follow! nw followed (lambda (t) (when t (root-set-theme! r t))))
  (follow! nw title (lambda (s) (native-window-set-title! nw s)))
  (follow! nw edited? (lambda (on?) (set-native-window-edited?! nw (and on? #t)) (show-edited! nw)))
  (follow! nw file (lambda (path) (show-file! nw path)))
  (when (native-window-edited? nw) (show-edited! nw))
  (when (now file) (show-file! nw (now file)))
  (request! nw)
  (keep-in-custodian! nw)
  (give-back-when-left-alone! b)
  nw)

;; A window is its opener's custodian's, whose shutdown closes it. That is told in atomic mode, on any thread, so it only
;; queues the close.
(define (keep-in-custodian! nw)
  (define (close-soon! nw) (queue! (native-window-backend nw) (job #f (lambda () (native-window-close! nw)))))
  (define kept (register-custodian-shutdown nw close-soon! #:weak? #t))   ; an open window is its backend's, not the custodian's
  (unless kept
    (native-window-close! nw)
    (raise-arguments-error 'open-window "the custodian is shut down" "custodian" (current-custodian)))
  (set-native-window-kept! nw kept))

;; The size to open at and the smallest, where 'content is what r's tree takes by itself: at the width that is given, if one
;; is. No more than is free of the display; what has no end of its own, as a drawing that takes all there is, gets the usual size.
(define (opening-size r w h min-w min-h display)
  (define (given v) (and (not (eq? v 'content)) v))
  (define-values (free-w free-h)
    (if display (let ([work (host-screen-work display)]) (values (rect-w work) (rect-h work))) (values +inf.0 +inf.0)))
  (define (some v usual most) (if (and (rational? v) (positive? v)) (min (ceiling v) most) usual))
  (cond
    [(memq 'content (list w h min-w min-h))
     (define-values (natural-w natural-h) (root-natural-size r (given w)))
     (define content-w (if (given w) (let-values ([(own _h) (root-natural-size r)]) own) natural-w))
     (values (or (given w) (some natural-w 480 free-w)) (or (given h) (some natural-h 320 free-h))
             (or (given min-w) (some content-w 0 free-w)) (or (given min-h) (some natural-h 0 free-h)))]
    [else (values w h min-w min-h)]))

(define (now v) (if (signal? v) (signal-peek v) v))
(define (follow! nw v show!)
  (when (signal? v) (set-native-window-following! nw (cons (signal-observe! v show!) (native-window-following nw)))))
;; Where the system has no mark for unsaved changes, the title has one, before the name as GNOME's programs have it, where
;; a title that is cut short still shows it.
(define (title-shown b title edited?)
  (if (and edited? (not (backend-window-set-edited! b))) (string-append "\u2022 " title) title))
(define (show-title! nw)
  (define b (native-window-backend nw))
  ((backend-window-set-title! b) (native-window-handle nw) (title-shown b (native-window-title nw) (native-window-edited? nw))))
(define (show-edited! nw)
  (define mark! (backend-window-set-edited! (native-window-backend nw)))
  (if mark! (mark! (native-window-handle nw) (native-window-edited? nw)) (show-title! nw)))
(define (show-file! nw path)
  (define set-file! (backend-window-set-file! (native-window-backend nw)))
  (when set-file! (set-file! (native-window-handle nw) (and path (path->string (path->complete-path path))))))

;; Ends what the pointer is doing in a window that is to hear no more of it: a release outside every element, which ends
;; a press or a drag and makes no click, and then the pointer is gone.
(define (let-go-of-pointer! r)
  (root-pointer! r 'pointer-up nowhere nowhere)
  (root-pointer! r 'pointer-leave nowhere nowhere))

;; The accessibility bridge, when the backend has one: once the backend says that somebody listens, the session diffs
;; the tree after each frame and hands the changes to the backend's adapter: one turn later, when the frame can be seen (tell-tree!, loop.rkt).
(define (attach-bridge! nw)
  (define r (native-window-root nw))
  (define early? #f)   ; whether the backend asked before there was a session
  (define (start!)
    (define s (native-window-session nw))
    (if s
        (in-settings (native-window-settings nw) (lambda () (accessibility-session-start! s)))
        (set! early? #t)))
  (define adapter ((backend-window-attach-accessibility! (native-window-backend nw)) (native-window-handle nw) start!))
  (when adapter (set-native-window-session! nw (attach-accessibility! r adapter #:start? early? #:later? (lambda () (not (native-window-by-hand? nw)))))))

(define (native-window-set-title! nw s)
  (unless (native-window-closed? nw)
    (set-native-window-title! nw s)
    (show-title! nw))
  (void))

(define (native-window-resize! nw w h)
  (unless (native-window-closed? nw)
    (define r (native-window-root nw))
    (define-values (natural-w natural-h) (if (and w h) (values w h) (root-natural-size r w)))
    ;; What has no end of its own, as a drawing that takes all there is, stays as it is. Up to a whole point, so that no
    ;; host rounds the width to less than a line of text needs.
    (define (some v now least) (max least (if (and (rational? v) (positive? v)) (ceiling v) now)))
    (set-native-window-wanted! nw (cons (some (or w natural-w) (root-width r) (car (native-window-least nw)))
                                        (some (or h natural-h) (root-height r) (cdr (native-window-least nw)))))
    (give-wanted-size! nw))
  (void))
(define (give-wanted-size! nw)
  (define size (native-window-wanted nw))
  (define b (native-window-backend nw))
  (define h (native-window-handle nw))
  (when (and size (eq? (placement-state ((backend-window-placement b) h)) 'normal))
    (set-native-window-wanted! nw #f)
    ((backend-window-resize! b) h (car size) (cdr size))))

(define (native-window-close! nw)
  (unless (native-window-closed? nw)
    (set-native-window-closed?! nw #t)
    (for ([stop! (in-list (native-window-following nw))]) (stop!))
    ;; what belongs to it goes first, while it is still there
    (for ([w (in-list (owned-by nw))] #:unless (native-window-closed? w))
      (perform-for w (native-window-on-close w))
      (native-window-close! w))
    (end-secure-input! nw)
    (define s (native-window-session nw))
    (when s (detach-accessibility! s))
    (root-close! (native-window-root nw))
    ((backend-window-close! (native-window-backend nw)) (native-window-handle nw))
    (remove-window! nw)
    (when (native-window-kept nw) (unregister-custodian-shutdown nw (native-window-kept nw)))
    (semaphore-post (native-window-gone nw)))
  (void))

;; As the person closes it (close box, Command-W, Quit). It stays when the program says no, or fails to say; else the
;; program hears so, then it closes. Asking may run the loop, and close it meanwhile. A can-close? that takes an
;; argument answers by calling it, now or later.
(define (native-window-request-close! nw)
  (define (go!)
    (unless (native-window-closed? nw)
      (perform-for nw (native-window-on-close nw))
      (native-window-close! nw)))
  (define can-close? (native-window-can-close? nw))
  (define waits-for (blocker nw))
  (cond
    [(native-window-closed? nw) (void)]
    [waits-for (native-window-to-front! waits-for)]
    [(procedure-arity-includes? can-close? 0) (when (perform-for nw #:default #f can-close?) (go!))]
    [else (perform-for nw can-close? go!)])
  (void))
