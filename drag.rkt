#lang racket/base
;; Drag and drop (layer 1; docs/DESIGN.md §5, rally #16): what is dragged, and what an element says about it. The root
;; runs a drag (root.rkt); a window hands one that leaves it to the system, and brings in the system's.
;;
;;   #:drag, every element's: (x y -> drag or #f), asked when a left press at (x, y) in it begins to move
;;       (drag data #:actions '(move copy) #:preview el #:on-end proc #:within-window? #t)
;;   (drag-data #:text s #:files paths #:value v)
;;       value is any Racket value and never leaves the process; other applications see the text and the files
;;   #:drop, every element's: a drop-target
;;       (drop-target #:over (e -> 'move, 'copy or #f) #:on-drop (e action -> any) #:on-leave thunk)
;;       e: a drop-event, its x and y in the element
;;   (drop-event-action e)   the action to answer when a target takes either: what the modifiers ask for
;;
;; #:on-end hears, after the target's on-drop, the action done, or #f when nothing took it: a source takes away what was
;; moved there, and nowhere else.
(require racket/contract/base "keys.rkt")
(define action/c (or/c 'move 'copy))
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(provide
 (contract-out
  [rename action/c drop-action/c flat-contract?]
  [rename make-drag-data drag-data
          (->i () (#:text [text (or/c #f string?)] #:files [files (listof path-string?)] #:value [value any/c])
               #:pre/name (text files value) "something to drag"
               (or (string? text) (pair? files) (not (unsupplied-arg? value)))
               [_ drag-data?])]
  [drag-data? (-> any/c boolean?)]
  [drag-data-text (-> drag-data? (or/c #f string?))]
  [drag-data-files (-> drag-data? (listof path-string?))]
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
  [drop-target-over (-> drop-target? procedure?)]
  [drop-target-on-drop (-> drop-target? procedure?)]
  [drop-target-on-leave (-> drop-target? procedure?)]))

(struct drag-data (text files value) #:transparent)
(define (make-drag-data #:text [text #f] #:files [files '()] #:value [value #f]) (drag-data text files value))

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

(struct drop-target (over on-drop on-leave))
(define (make-drop-target #:over over #:on-drop on-drop #:on-leave [on-leave void]) (drop-target over on-drop on-leave))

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
