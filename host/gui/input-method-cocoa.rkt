#lang racket/base
;; The macOS half of input-method.rkt: inline composition (docs/TEXT-ENGINE-DESIGN.md §6, criterion 3)
;; for a racket/gui canvas, by giving the canvas's NSView a subclass of racket/gui's own view class
;; that answers the input method's calls itself.
;;
;; What racket/gui does (mred/private/wx/cocoa/window.rkt, KeyMouseTextResponder): a key goes through
;; [view interpretKeyEvents:]; when the input method calls setMarkedText:selectedRange:, racket/gui
;; drops the key (its `current-set-mark` box) and shows the composition in a floating panel of its own,
;; away from the text; insertText: delivers the committed text as on-char events, one per character.
;;
;; What this changes, and only for a canvas that asked (attach): setMarkedText: still calls racket/gui's
;; own, with an empty string, so the key is still dropped and no panel is shown; the composition is
;; kept here and handed to the canvas's client to draw inline. A composition emptied (Escape, the last
;; character deleted) also calls racket/gui's unmarkText, so its next key is an ordinary one.
;; insertText: ends the composition here, then is racket/gui's own: committed text still arrives
;; through on-char, as it does today, so nothing that handles keys changes. firstRectForCharacterRange:
;; answers the caret the client last reported, so the candidate window opens at the text.
;;
;; The subclass adds no instance variables, so changing an existing view's class to it (object_setClass,
;; as key-value observing does) is safe. Only a view of racket/gui's plain canvas class, RacketView, is
;; changed; a GL canvas or anything else is left alone, and attach answers #f.
;;
;; The methods run in the Cocoa callback, in atomic mode: they only read and set this module's state
;; and queue the client's notice on the canvas's eventspace; they never call into the client.
(require racket/class (only-in racket/gui/base queue-callback current-eventspace)
         ffi/unsafe
         (only-in ffi/unsafe/objc tell tellv define-objc-class objc_lookUpClass _id _BOOL super-tell self))
(provide cocoa-input-available? cocoa-attach! cocoa-discard! utf16-length utf16->index)

(define cocoa-input-available? (eq? (system-type 'os) 'macosx))

;; ---- UTF-16: the input method's ranges count UTF-16 units, Racket strings count characters ----
(define (char-units c) (if (> (char->integer c) #xFFFF) 2 1))
(define (utf16-length s) (for/sum ([c (in-string s)]) (char-units c)))
;; The character index of UTF-16 offset u in s, clamped to s.
(define (utf16->index s u)
  (let loop ([k 0] [at 0])
    (if (or (>= k (string-length s)) (>= at u)) k
        (loop (add1 k) (+ at (char-units (string-ref s k)))))))

;; ---- Cocoa ----
(define-cstruct _NSPoint ([x _double] [y _double]))
(define-cstruct _NSSize ([width _double] [height _double]))
(define-cstruct _NSRect ([origin _NSPoint] [size _NSSize]))
(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define NSNotFound (sub1 (arithmetic-shift 1 63)))
(define (cls name) (objc_lookUpClass name))
;; ffi/unsafe/objc uses these but does not export them
(define object_getClass (and cocoa-input-available? (get-ffi-obj "object_getClass" #f (_fun _pointer -> _pointer))))
(define object_setClass (and cocoa-input-available? (get-ffi-obj "object_setClass" #f (_fun _pointer _pointer -> _pointer))))
(define (ns s) (tell (cls "NSString") stringWithUTF8String: #:type _string s))
(define (->string o)
  (cond
    [(not o) ""]
    [(tell #:type _BOOL o isKindOfClass: (cls "NSAttributedString")) (->string (tell o string))]
    [else (or (tell #:type _string o UTF8String) "")]))

;; ---- what each attached view keeps ----
;; client: a weak box of the object told (composition-changed! text sel-start sel-len);
;; caret: (vector x y w h) in the canvas's coordinates, y down, or #f; text and sel: the composition.
(struct holder (client eventspace [caret #:mutable] [text #:mutable] [sel #:mutable]))
(define holders (make-hash))              ; NSView address -> holder
(define (addr v) (cast v _pointer _intptr))
(define (holder-of v)
  (define h (hash-ref holders (addr v) #f))
  (cond [(and h (weak-box-value (holder-client h))) h]
        [h (hash-remove! holders (addr v)) #f]
        [else #f]))

;; Keeps the composition and tells the client, later, on its own eventspace.
(define (set-marked! h text start len)
  (set-holder-text! h text)
  (set-holder-sel! h (cons start len))
  (define c (weak-box-value (holder-client h)))
  (when c
    (parameterize ([current-eventspace (holder-eventspace h)])
      (queue-callback (lambda () (send c composition-changed! text start len)) #t))))
(define (composing? h) (positive? (string-length (holder-text h))))

;; The caret's rectangle on the screen (y up), for the candidate window.
(define (caret-screen-rect view h)
  (define c (holder-caret h))
  ;; flonums: _double takes no exact number (a caret at x = 12 raised in ptr-set!)
  (define-values (x y w ch)
    (apply values (map real->double-flonum
                       (if c (list (vector-ref c 0) (vector-ref c 1) (vector-ref c 2) (vector-ref c 3)) (list 0 0 1 16)))))
  (define flipped? (tell #:type _BOOL view isFlipped))
  (define vh (NSSize-height (NSRect-size (tell #:type _NSRect view bounds))))
  (define vy (if flipped? (+ y ch) (- vh (+ y ch))))      ; the caret's bottom-left, in the view
  (define in-win (tell #:type _NSPoint view convertPoint: #:type _NSPoint (make-NSPoint x vy) toView: #f))
  (define win (tell view window))
  (if win
      (tell #:type _NSRect win convertRectToScreen: #:type _NSRect (make-NSRect in-win (make-NSSize (max 1.0 w) ch)))
      (make-NSRect in-win (make-NSSize (max 1.0 w) ch))))

(define RackmacInputView #f)
(define (ensure-class!)
  (unless RackmacInputView
    (define-objc-class RackmacInputView* (cls "RacketView")
      []
      (-a _void (setMarkedText: [_id str] selectedRange: [_NSRange sel])
          (define h (holder-of self))
          (cond
            [h
             (define s (->string str))
             ;; racket/gui's own, given nothing to show: it drops this key and opens no panel
             (super-tell #:type _void setMarkedText: (ns "") selectedRange: #:type _NSRange (make-NSRange 0 0))
             (when (string=? s "") (super-tell #:type _void unmarkText))
             (define loc (if (= (NSRange-location sel) NSNotFound) (utf16-length s) (NSRange-location sel)))
             (define start (utf16->index s loc))
             (define end (utf16->index s (+ loc (NSRange-length sel))))
             (set-marked! h s start (- end start))]
            [else (super-tell #:type _void setMarkedText: str selectedRange: #:type _NSRange sel)]))
      (-a _void (unmarkText)
          (define h (holder-of self))
          (when (and h (composing? h)) (set-marked! h "" 0 0))
          (super-tell #:type _void unmarkText))
      (-a _BOOL (hasMarkedText)
          (define h (holder-of self))
          (if h (composing? h) (super-tell #:type _BOOL hasMarkedText)))
      (-a _NSRange (markedRange)
          (define h (holder-of self))
          (cond [(and h (composing? h)) (make-NSRange 0 (utf16-length (holder-text h)))]
                [h (make-NSRange NSNotFound 0)]
                [else (super-tell #:type _NSRange markedRange)]))
      (-a _NSRange (selectedRange)
          (define h (holder-of self))
          (cond [(and h (composing? h))
                 (define s (holder-text h)) (define sel (holder-sel h))
                 (define from (utf16-length (substring s 0 (car sel))))
                 (make-NSRange from (utf16-length (substring s (car sel) (+ (car sel) (cdr sel)))))]
                [else (super-tell #:type _NSRange selectedRange)]))
      (-a _void (insertText: [_id str])
          (define h (holder-of self))
          (when (and h (composing? h)) (set-marked! h "" 0 0))
          (super-tell #:type _void insertText: str))
      (-a _NSRect (firstRectForCharacterRange: [_NSRange r])
          (define h (holder-of self))
          (if h (caret-screen-rect self h) (super-tell #:type _NSRect firstRectForCharacterRange: #:type _NSRange r)))
      (-a _BOOL (resignFirstResponder)
          (define h (holder-of self))
          (when (and h (composing? h)) (set-marked! h "" 0 0))
          (super-tell #:type _BOOL resignFirstResponder)))
    (set! RackmacInputView RackmacInputView*)))

;; Gives canvas's view inline composition, telling client. Returns a procedure that takes the caret's
;; rectangle (x y w h, the canvas's coordinates), or #f when the view is not racket/gui's plain canvas
;; view (or this is not macOS).
(define (cocoa-attach! canvas client)
  (and cocoa-input-available?
       (let ([view (send canvas get-client-handle)])
         (ensure-class!)
         (define kind (object_getClass view))
         (cond
           [(or (ptr-equal? kind RackmacInputView) (ptr-equal? kind (cls "RacketView")))
            (void (object_setClass view RackmacInputView))
            (define h (holder (make-weak-box client) (send (send canvas get-top-level-window) get-eventspace) #f "" (cons 0 0)))
            (hash-set! holders (addr view) h)
            (lambda (x y w ch) (set-holder-caret! h (vector x y w ch)))]
           [else #f]))))

;; Ends a composition without committing it (a click elsewhere, the caret moved by a command): the input
;; method forgets it, and the client is told it is empty.
(define (cocoa-discard! canvas)
  (when cocoa-input-available?
    (define view (send canvas get-client-handle))
    (define h (holder-of view))
    (when (and h (composing? h))
      (define ctx (tell view inputContext))
      (when ctx (tellv ctx discardMarkedText))
      (set-holder-text! h "") (set-holder-sel! h (cons 0 0))
      (tellv view unmarkText))))
