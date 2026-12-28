#lang racket/base
;; Drag and drop (layer 1; docs/DESIGN.md §5, rally #16): what is dragged, and what an element says about it. The root
;; runs a drag (root.rkt); a window hands one that leaves it to the system, and brings in the system's.
;;
;;   #:drag, every element's: (x y -> drag or #f), asked when a left press at (x, y) in it begins to move
;;       (drag data #:actions '(move copy) #:preview el #:on-end proc #:within-window? #t)
;;   (drag-data #:text s #:files paths #:value v)
;;   (drag-data #:clip c #:value v)       c: a clip, the same content in any of the clipboard's forms (clipboard.rkt)
;;       value is any Racket value and never leaves the process; other applications see the text, the files or the clip
;;   #:drop, every element's: a drop-target
;;       (drop-target #:over (e -> 'move, 'copy or #f) #:on-drop (e action -> any) #:on-leave thunk)
;;       e: a drop-event, its x and y in the element
;;   (drop-event-action e)   the action to answer when a target takes either: what the modifiers ask for
;;
;; What a target may know. drag-data-forms are the forms, known at once, which is what #:over needs. drag-data-text and
;; drag-data-files are at hand. Anything else is asked for in #:on-drop, as of the clipboard, and may come later:
;;   (request-drag-data d '(html text) (lambda (form value) ...))     form #f: none of them could be had
;;       #:folder dir     where files go that the other application has only promised, and writes once they are dropped
;;                        (Mail's attachments, Photos; rally #293); a new temporary folder without one. Such a drag has
;;                        the form 'files, and none in drag-data-files
;; It is asked for in #:on-drop or not at all: once that returns the system lets go of what was dropped.
;;
;; #:on-end hears, after the target's on-drop, the action done, or #f when nothing took it: a source takes away what was
;; moved there, and nowhere else.
(require racket/contract/base (only-in "../base/geom.rkt" rect?) "keys.rkt" "clipboard.rkt" (only-in "service.rkt" host-callback))
(define action/c (or/c 'move 'copy))
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(provide
 (contract-out
  [rename action/c drop-action/c flat-contract?]
  [rename make-drag-data drag-data
          (->i () (#:text [text (or/c #f string?)] #:files [files (listof path-string?)] #:clip [c (or/c #f clip?)] #:value [value any/c])
               #:pre/name (text files c value) "something to drag"
               (or (string? text) (pair? files) (clip? c) (not (unsupplied-arg? value)))
               #:pre/name (text files c) "a clip, or text and files: a clip can have both"
               (not (and (clip? c) (or (string? text) (pair? files))))
               [_ drag-data?])]
  [arriving-drag-data (-> #:text (or/c #f string?) #:files (listof path-string?) #:forms (listof clip-form/c)
                          #:read (-> (listof clip-form/c) (or/c #f path-string?) (-> (or/c #f clip-form/c) any/c any) any)
                          drag-data?)]
  [drag-data-clip (-> drag-data? clip?)]
  [drag-data-forms (-> drag-data? (listof clip-form/c))]
  [request-drag-data (->* (drag-data? (listof clip-form/c) (-> (or/c #f clip-form/c) any/c any))
                          (#:folder (or/c #f (and/c path-string? complete-path?)))
                          any)]
  [drag-data? (-> any/c boolean?)]
  [drag-data-text (-> drag-data? (or/c #f string?))]
  [drag-data-files (-> drag-data? (listof string?))]
  [drag-data-value (-> drag-data? any/c)]
  [rename make-drag drag
          (->* (drag-data?) (#:actions (non-empty-listof action/c) #:preview any/c #:on-end (-> (or/c #f action/c) any)
                             #:within-window? boolean?)
               drag?)]
  [drag? (-> any/c boolean?)]
  [drag-dragged (-> drag? drag-data?)]
  [drag-actions (-> drag? (non-empty-listof action/c))]
  [drag-preview (-> drag? any/c)]
  [drag-on-end (-> drag? (-> (or/c #f action/c) any))]
  [drag-within-window? (-> drag? boolean?)]
  [struct drop-event ([data drag-data?] [x real?] [y real?] [actions (non-empty-listof action/c)] [mods mods/c])]
  [drop-event-action (-> drop-event? action/c)]
  [rename make-drop-target drop-target
          (->* (#:over (-> drop-event? (or/c #f action/c)) #:on-drop (-> drop-event? action/c any)) (#:on-leave (-> any))
               drop-target?)]
  [drop-target? (-> any/c boolean?)]
  ;; for an element with something in it that scrolls by itself: area is x y -> the rectangle of that at a place, or #f, in the
  ;; element's coordinates. A drag held at the rectangle's edge has the element take a wheel's step there
  [drop-target-within (-> drop-target? (-> real? real? (or/c #f rect?)) drop-target?)]
  [drop-target-area (-> drop-target? procedure?)]
  [drop-target-over (-> drop-target? procedure?)]
  [drop-target-on-drop (-> drop-target? procedure?)]
  [drop-target-on-leave (-> drop-target? procedure?)]))

;; clip: what is at hand. away: for a drag of another application's, what it has besides and how to get it, or #f
(struct drag-data (clip value away))
(struct away (forms read))
(define (clip-of text files)
  (apply clip (append (if text (list (as-text text)) '())
                      (if (pair? files) (list (as-files (map path->complete-path files))) '()))))
;; Named as it is called, for what an error says (rally #404).
(define make-drag-data
  (procedure-rename (lambda (#:text [text #f] #:files [files '()] #:clip [c #f] #:value [value #f]) (drag-data (or c (clip-of text files)) value #f))
                    'drag-data))
;; For a host: text and files are what it has read already, forms all the drag has, and (read wanted folder on-answer) gets
;; the first of wanted that can be had, as request-drag-data says, at once or later.
(define (arriving-drag-data #:text text #:files files #:forms forms #:read read)
  (drag-data (clip-of text files) #f (away forms read)))

(define (drag-data-text d) (clip-ref (drag-data-clip d) 'text))
(define (drag-data-files d) (or (clip-ref (drag-data-clip d) 'files) '()))
(define (drag-data-forms d) (if (drag-data-away d) (away-forms (drag-data-away d)) (clip-forms (drag-data-clip d))))
(define (request-drag-data d wanted on-answer #:folder [folder #f])
  (define from (drag-data-away d))
  (if from
      ((away-read from) wanted folder (host-callback on-answer))
      (call-with-values (lambda () (clip-first (drag-data-clip d) wanted)) on-answer)))

(struct drag (dragged actions preview on-end within-window?))
(define (make-drag data #:actions [actions '(move copy)] #:preview [preview #f] #:on-end [on-end void] #:within-window? [within? #f])
  (drag data actions preview on-end within?))

(struct drop-event (data x y actions mods) #:transparent)
;; As the systems' own: Option on macOS and Control elsewhere copies, Shift moves; with neither, a move if there is one.
(define (drop-event-action e)
  (define offered (drop-event-actions e))
  (define (held? m) (memq m (drop-event-mods e)))
  (cond [(and (memq 'copy offered) (held? (if (eq? (current-key-os) 'macosx) 'alt 'control))) 'copy]
        [(memq 'move offered) 'move]
        [else (car offered)]))

(struct drop-target (over on-drop on-leave area))
(define (make-drop-target #:over over #:on-drop on-drop #:on-leave [on-leave void]) (drop-target over on-drop on-leave (lambda (x y) #f)))
(define (drop-target-within t area) (struct-copy drop-target t [area area]))

(module+ test
  (require rackunit)
  (define (wanted os actions . mods)
    (parameterize ([current-key-os os]) (drop-event-action (drop-event (make-drag-data #:text "a") 0 0 actions mods))))
  (check-equal? (wanted 'macosx '(copy move)) 'move)
  (check-equal? (wanted 'macosx '(copy move) 'alt) 'copy)
  (check-equal? (wanted 'macosx '(copy move) 'control) 'move)
  (check-equal? (wanted 'windows '(copy move) 'control) 'copy)
  (check-equal? (wanted 'windows '(copy) 'shift) 'copy)
  (check-equal? (wanted 'windows '(move) 'control) 'move))
