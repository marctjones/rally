#lang racket/base
;; The values a view description is made of (layer 1; docs/DESIGN.md §11, C3; rally #127, #129). They
;; are prefab structs over plain data, so a description or an event can be sent to another place and
;; compared with equal?. describe.rkt gives applications the constructors, with their checks; a
;; prefab struct can be made without them, so whoever is handed one checks it (view-kinds.rkt).
(provide (struct-out drag-struct) (struct-out row-drag-struct) (struct-out drop-struct) (struct-out dropped)
         plain-data? (struct-out description) (struct-out item-struct) (struct-out action-data-struct) (struct-out view-event))

;; Immutable data with no procedure, object or channel in it. A string may be mutable: sending one to
;; another place makes it so.
(define (plain-data? v)
  (cond
    [(pair? v) (and (plain-data? (car v)) (plain-data? (cdr v)))]
    [(or (null? v) (boolean? v) (number? v) (symbol? v) (string? v) (char? v) (keyword? v) (bytes? v) (path? v) (void? v)) #t]
    [(vector? v) (and (immutable? v) (for/and ([x (in-vector v)]) (plain-data? x)))]
    [(hash? v) (and (immutable? v) (for/and ([(k x) (in-hash v)]) (and (plain-data? k) (plain-data? x))))]
    [(prefab-struct-key v) (for/and ([x (in-vector (struct->vector v) 1)]) (plain-data? x))]
    [else #f]))

;; One element's description. kind: a name in the vocabulary (view-kinds.rkt); key: names it among
;; its siblings, and in its events; properties: an immutable hash from a name to plain data.
(struct description (kind key properties children) #:prefab)

;; One row of a list, a tree or a table. presents: the value the row stands for, opaque to Rally.
(struct item (key label cells detail icon enabled? presents text children) #:prefab
  #:name item-struct #:constructor-name item*)

;; A command on a list's selection, by its id. checked?: 'none for a plain command, else whether the check item
;; is on; icon: an icon's name or #f (action.rkt's #:checked? and #:icon, as data).
(struct action-data (id title keys enabled? checked? icon) #:prefab #:name action-data-struct #:constructor-name action-data*)

;; What a part of a view drags (rally #249): the forms another application can take, and value, plain data for a
;; described part of this one. on-end: the id of the event that says how the drag ended, or #f.
(struct drag-description (text html files value actions on-end) #:prefab #:name drag-struct #:constructor-name drag-description*)
;; What a list's rows drag: the value (list* tag keys), and their text.
(struct row-drag-description (tag actions on-end) #:prefab #:name row-drag-struct #:constructor-name row-drag-description*)
;; What may be dropped: the event's id, the forms taken, the likeliest first, and where among a list's rows.
(struct drop-description (id takes actions places) #:prefab #:name drop-struct #:constructor-name drop-description*)
;; The value of a drop's event. row and place: among a list's rows, else #f.
(struct dropped (form value action row place) #:prefab)

;; What happened in a described view: the id the description gave for it, the key of the element it
;; happened in, and the new value or the row.
(struct view-event (id key value) #:prefab)
