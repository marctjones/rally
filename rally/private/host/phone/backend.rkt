#lang racket/base
;; The host for iOS and Android (layer 3; docs/DESIGN.md section 13; an experiment, #957): the native library's events as Rally's, and its one surface as
;; the program's windows. A trial: text is typed without the input method knowing what is there (#971), the clipboard is the program's own,
;; and there are no dialogs of the system's (#979).
;;
;; Each window has the whole surface, and the one opened last, or brought to the front, is seen. The others keep the frame they had, and
;; show it when they are seen again. Android's Back closes the one in front when another is behind it.
(require racket/list racket/math (only-in ffi/unsafe memcpy ptr-add) "library.rkt" "../native/backend.rkt" "../native/event-clock.rkt" "../native/event-queue.rkt" "../native/placement.rkt"
         "../../base/geom.rkt" (only-in "../../base/host-os.rkt" machine-host-os) "../../drawing/drawing-backend.rkt" "../../drawing/system-look.rkt"
         (only-in "../../tree/clipboard.rkt" memory-clipboard) (only-in "../../mechanisms/input.rkt" wheel-step))
(provide phone-backend)

(define-logger rally)

(struct pane ([frame #:mutable] [frame-wanted? #:mutable] [input? #:mutable] [secret? #:mutable] [caret #:mutable] [seen? #:mutable]))
(define panes '())                    ; the open ones, the one in front first
(define (front) (and (pair? panes) (car panes)))
(define now-state #f)                 ; the library's newest that was heard of
(define queue (make-event-queue))
(define (post! e) (event-post! queue e))
(define clock (make-event-clock))

(define (start!) (unless now-state (set! now-state (known-state))))

;; ---- windows ----
(define (open-window o)
  (start!)
  (define p (pane #f #f #f #f (rect 0 0 0 0) #t))
  (come-to-front! p)
  p)
(define (come-to-front! p)
  (define before (front))
  (unless (eq? p before)
    (set! panes (cons p (remq p panes)))
    (when before (post! (host-focus before #f)))
    (front-changed!)))
(define (close! p)
  (define was-front? (eq? p (front)))
  (set! panes (remq p panes))
  (set-pane-frame! p #f)
  (when was-front? (front-changed!)))
(define (front-changed!)
  (define p (front))
  (ph-take-back (> (length panes) 1))
  (tell-input!)
  (when p
    (when (state-active? now-state) (post! (host-focus p #t)))
    (when (pane-frame p) (show! (pane-frame p) #f)))
  (tell-seen!))
(define (tell-seen!)
  (for ([p (in-list panes)])
    (define seen? (and (state-surface? now-state) (eq? p (front))))
    (unless (eq? seen? (pane-seen? p)) (set-pane-seen?! p seen?) (post! (host-seen p seen?)))))

(define (size p) (values (positive (state-w now-state)) (positive (state-h now-state))))
(define (positive v) (if (> v 0) v 1.0))        ; before there is a surface
(define (scale p) (positive (state-scale now-state)))
(define (metrics p) (host-metrics (apply insets (state-safe now-state)) (state-keyboard now-state) (apply insets (state-gestures now-state))))
(define (whole) (let-values ([(w h) (size #f)]) (rect 0 0 w h)))

;; ---- frames ----
(define (request-frame! p) (when (memq p panes) (set-pane-frame-wanted?! p #t) (ph-request-frame)))
(define (present! p f damage)
  (set-pane-frame! p f)
  (when (eq? p (front)) (show! f damage)))
;; damage: #f for all
(define (show! f damage)
  (define-values (wide high) (values (frame-wide f) (frame-high f)))
  (define-values (to stride kept?) (ph-frame-begin wide high))
  (when to
    (define rects (and kept? damage (filter values (map (lambda (r) (within r wide high (frame-scale f))) damage))))
    (define from (frame-pointer f)) (define from-stride (frame-stride f))
    (for ([r (in-list (or rects (list (list 0 0 wide high))))])
      (define-values (x y w h) (apply values r))
      (for ([row (in-range y (+ y h))])
        (memcpy (ptr-add to (+ (* row stride) (* 4 x))) (ptr-add from (+ (* row from-stride) (* 4 x))) (* 4 w))))
    (ph-present (and rects (append* (map (lambda (r) (map (lambda (v) (/ v (exact->inexact (frame-scale f)))) r)) rects))) (if rects (length rects) 0))))
;; the whole pixels that r touches -> (list x y w h), or #f when there are none
(define (within r wide high s)
  (define (pixel v most) (max 0 (min most v)))
  (define-values (x0 y0) (values (pixel (exact-floor (* s (rect-x r))) wide) (pixel (exact-floor (* s (rect-y r))) high)))
  (define-values (x1 y1) (values (pixel (exact-ceiling (* s (+ (rect-x r) (rect-w r)))) wide) (pixel (exact-ceiling (* s (+ (rect-y r) (rect-h r)))) high)))
  (and (< x0 x1) (< y0 y1) (list x0 y0 (- x1 x0) (- y1 y0))))

;; ---- text ----
(define field 0)      ; another number each time the input method turns to a field
(define composing? #f)
(define shown-field #f)
(define (tell-input!)
  (define p (front))
  (define on? (and p (pane-input? p)))
  (when (and on? (not shown-field)) (set! field (add1 field)))
  (tell-text! (and on? field) (and on? (pane-secret? p)) (if on? (pane-caret p) (rect 0 0 0 0)))
  (unless (eq? on? shown-field) (set! shown-field on?) (set! composing? #f) (ph-show-keyboard on?)))
(define ((setting set-it!) p v)
  (set-it! p v)
  (when (eq? p (front)) (tell-input!)))

;; ---- events ----
(define mod-names '((0 . shift) (1 . control) (2 . alt) (3 . meta)))
(define (mods-of n) (for/list ([m (in-list mod-names)] #:when (bitwise-bit-set? n (car m))) (cdr m)))
(define named-keys
  (vector #f 'enter 'tab 'backspace 'delete 'insert 'escape 'left 'right 'up 'down 'home 'end 'page-up 'page-down 'menu #\space))
(define (named-key n)
  (cond [(< 0 n (vector-length named-keys)) (vector-ref named-keys n)]
        [(<= 64 n 87) (string->symbol (format "f~a" (- n 63)))]
        [else #f]))
(define (char-of n) (and (positive? n) (not (<= #xD800 n #xDFFF)) (<= n #x10FFFF) (integer->char n)))

(define touches '())      ; the fingers that are down
(define (pointer-events p b)
  (define type (case (u8 b 16) [(1) 'pointer-down] [(2) 'pointer-move] [(3) 'pointer-up] [(4) 'pointer-leave] [else 'pointer-cancel]))
  (define device (case (u8 b 17) [(2) 'touch] [(3) 'pen] [else 'mouse]))
  (define id (u32 b 20))
  (define pressure (f32 b 28))
  (define time (event-clock-time! clock (f64 b 8)))
  (define e (make-host-pointer p type (f64 b 40) (f64 b 48) #:button (and (memq type '(pointer-down pointer-up)) (case (u8 b 18) [(2) 'middle] [(3) 'right] [else 'left]))
                               #:clicks (max 1 (u8 b 19)) #:mods (mods-of (u32 b 24)) #:device device #:id id #:time time
                               #:pressure (and (not (eq? device 'mouse)) (<= 0 pressure) (min 1.0 pressure))))
  (cond
    [(not (eq? device 'touch)) (list e)]
    [(eq? type 'pointer-down) (set! touches (cons id (remv id touches))) (list e)]
    [(memq type '(pointer-up pointer-cancel))
     (set! touches (remv id touches))
     (if (null? touches) (list e (make-host-pointer p 'pointer-leave 0 0 #:device 'touch #:time time)) (list e))]   ; no finger stays over anything
    [else (list e)]))

(define phases (vector #f 'began 'changed 'ended 'momentum 'momentum-ended #f))
(define (wheel-event p b)
  (define phase (u32 b 20))
  (make-host-wheel p (f64 b 24) (f64 b 32) #:dx (/ (f64 b 40) wheel-step) #:dy (/ (f64 b 48) wheel-step) #:mods (mods-of (u32 b 16))
                   #:phase (and (< phase (vector-length phases)) (vector-ref phases phase)) #:time (event-clock-time! clock (f64 b 8))))

(define (key-events p b)
  (define mods (mods-of (u32 b 20)))
  (define down? (= 1 (u8 b 16)))
  (define typed (char-of (u32 b 32)))
  (define key (or (named-key (u32 b 28)) typed))
  (define unshifted (and (char? key) (memq 'shift mods) (char-of (u32 b 36))))
  (if key (list (host-key p (if down? 'key-down 'key-up) key mods unshifted)) '()))

;; The library's copy of the text is empty so far, so an edit is what is composed, or what is typed.
(define (edit-events p b)
  (define text (span-text b 48 96))
  (define marked? (not (= (f64-bits b 72) (f64-bits b 80))))
  (define was-composing? composing?)
  (set! composing? marked?)
  (append (cond [marked? (list (host-text p 'compose text (string-length text) 0))]
                [else (append (if was-composing? (list (host-text p 'compose "" 0 0)) '())
                              (if (string=? text "") '() (list (host-text p 'commit text 0 0))))])
          (if (zero? (u32 b 92)) '() (list (host-key p 'key-down 'enter '() #f) (host-key p 'key-up 'enter '() #f)))))
(define (f64-bits b at) (integer-bytes->integer b #f #f at (+ at 8)))

(define (state-events s)
  (define old now-state)
  (set! now-state s)
  (define (differs? . fields) (ormap (lambda (f) (not (equal? (f old) (f s)))) fields))
  (tell-seen!)
  (append (if (differs? state-w state-h state-scale) (let-values ([(w h) (size #f)]) (for/list ([p (in-list panes)]) (host-resize p w h (scale p)))) '())
          (if (differs? state-safe state-keyboard state-gestures) (map host-metrics-changed panes) '())
          (if (and (front) (differs? state-active?)) (list (host-focus (front) (state-active? s))) '())))

(define (record-events b)
  (define p (front))
  (case (u16 b 4)
    [(1) (if p (pointer-events p b) '())]
    [(2) (if p (list (wheel-event p b)) '())]
    [(3) (if p (key-events p b) '())]
    [(4) (if p (edit-events p b) '())]
    [(5) (if p (list (host-close p)) '())]
    [(16) (state-events (record->state b 16))]
    [(17) (for/list ([p (in-list panes)] #:when (pane-frame-wanted? p)) (set-pane-frame-wanted?! p #f) (host-frame p))]
    ;; what the program keeps when it goes to the back is kept by the event before the last
    [(18) (case (u32 b 16) [(1) (list (host-life 'active))] [(2) (list (host-life 'inactive))]
            [(3) (list (host-life 'background) (host-call ph-life-done))] [else (list (host-life 'ending))])]
    [(19) (list (host-memory-low))]
    [(20) (list (host-appearance (appearance)))]
    [(127) (log-rally-error "the phone's library: ~a" (span-text b 16 24)) '()]
    [else '()]))

(define (appearance)
  (define l (known-look))
  (make-system-look #:scheme (if (look-dark? l) 'dark 'light) #:high-contrast? (look-high-contrast? l)
                    #:accent (and (look-accent l) (string-append "#" (string-upcase (substring (number->string (+ #x1000000 (look-accent l)) 16) 1))))
                    #:text-scale (max 1/2 (min 4 (look-text-scale l)))
                    #:reduced-motion? (look-reduced-motion? l) #:reduced-transparency? (look-reduced-transparency? l)))

(define (not-here what answer)
  (log-rally-warning "~a: not on phones yet; it is answered as given up" what)
  (post! answer))

(define phone-backend
  (make-backend
   #:name 'phone #:frame-kinds '() #:start! start!
   #:event-evt (lambda () (choice-evt (descriptor-evt) (event-queue-evt queue)))
   #:pump! (lambda ()
             (start!)
             (define heard (append-map record-events (take-records!)))
             (append (event-take! queue) heard))
   #:open-window open-window #:window-close! close! #:window-present! present! #:window-size size #:window-scale scale #:window-metrics metrics
   #:window-request-frame! request-frame! #:window-set-title! void
   #:window-set-input-rect! (setting (lambda (p r) (when r (set-pane-caret! p r))))
   #:window-set-input-enabled! (setting set-pane-input?!) #:window-set-secure-input! (setting set-pane-secret?!)
   #:window-set-menu-bar! void #:window-attach-accessibility! (lambda (p start!) #f)
   #:appearance appearance
   #:choose-file! (lambda (p mode title directory name filters multiple? add-ending? token) (not-here "a file dialog" (host-file-chosen p token #f)))
   #:ask-choice! (lambda (p message detail buttons default title token) (not-here "an alert" (host-choice-made p token #f)) void)
   #:screens (lambda () (start!) (list (host-screen 0 0 (rect-w (whole)) (rect-h (whole)) (scale #f) (whole))))
   #:window-set-fullscreen! void #:window-set-cursor! void
   #:window-placement (lambda (p) (placement (whole) #f #f (rect-w (whole)) (rect-h (whole)) 'normal))
   #:window-to-front! (lambda (p) (when (memq p panes) (come-to-front! p)))
   #:window-begin-drag! (lambda (p data actions picture) #f) #:window-answer-drag! void
   #:popups #f #:window-set-edited! #f #:window-set-file! #f #:window-set-dark! void #:window-resize! void
   #:services (list (memory-clipboard))
   #:capabilities (make-host-capabilities #:os (if (memq (machine-host-os) '(ios android)) (machine-host-os) 'android))))
