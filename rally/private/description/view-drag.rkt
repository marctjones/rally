#lang racket/base
;; What a description says of drag and drop (rally #249), as a drag, and as what takes one.
(require racket/list racket/set (only-in racket/string string-join) "../tree/clipboard.rkt" "../tree/drag.rkt"
         "../mechanisms/grid-source.rkt" "../tree/element.rkt" "../tree/view-values.rkt" "view-grid.rkt"
         (only-in "../elements/grid-view.rkt" grid-drop) (only-in "../elements/list-view.rkt" row-drop) "view-node.rkt")
(provide drag-made row-drag-made drop-made row-drop-made cells-drag-made cells-drop-made)

;; ---- drag and drop (rally #249) ---------------------------------------------------------------------------
;; (report id value) sends the event. What a drop takes is settled here from the description alone: its author may
;; be in another place, and the pointer does not wait for it.

(define ((end-of id report) action) (when id (report id action)))
(define ((drag-made d report) x y)
  (define parts
    (append (if (drag-description-text d) (list (as-text (drag-description-text d))) '())
            (if (drag-description-html d) (list (as-html (drag-description-html d))) '())
            (if (pair? (drag-description-files d)) (list (as-files (map path->complete-path (drag-description-files d)))) '())))
  (drag (drag-data #:clip (apply clip parts) #:value (drag-description-value d))
        #:actions (drag-description-actions d) #:on-end (end-of (drag-description-on-end d) report)))

;; The pressed row, or all the rows chosen when it is one of them, in the list's order.
(define ((row-drag-made d items list-element report) pressed)
  (define el (list-element))
  (define chosen (if (eq? (property el 'selection) 'many) (property el 'selected-keys) (set)))
  (define dragged
    (if (set-member? chosen (item-key pressed))
        (let chosen-in ([items items])
          (append* (for/list ([i (in-list items)])
                     (define under (chosen-in (item-children i)))
                     (if (set-member? chosen (item-key i)) (cons i under) under))))
        (list pressed)))
  (drag (drag-data #:text (string-join (map item-copy dragged) "\n")
                   #:value (cons (row-drag-description-tag d) (map item-key dragged)))
        #:actions (row-drag-description-actions d) #:on-end (end-of (row-drag-description-on-end d) report)))

;; The first of what d takes that the drag has: its form, or #f.
(define (form-taken d data)
  (define value (drag-data-value data))
  (define forms (drag-data-forms data))
  (for/or ([t (in-list (drop-description-takes d))])
    (cond [(symbol? t) (and (if (eq? t 'value) (and value (plain-data? value)) (member t forms)) t)]
          [else (and (pair? value) (eq? (car value) (cadr t)) (plain-data? value) 'value)])))
;; How a drop at e would be taken, or #f.
(define (action-taken d e)
  (define allowed (filter (lambda (a) (memq a (drop-description-actions d))) (drop-event-actions e)))
  (and (pair? allowed) (form-taken d (drop-event-data e))
       (drop-event-action (drop-event (drop-event-data e) (drop-event-x e) (drop-event-y e) allowed (drop-event-mods e)))))
;; Reports it, once what was dropped has been read; what another application fails to give is no event.
(define (report-drop d e action row place report #:as [as (lambda (form value) (dropped form value action row place))])
  (define data (drop-event-data e))
  (define form (form-taken d data))
  (define (tell value) (report (drop-description-id d) (as form value)))
  (cond [(eq? form 'value) (tell (drag-data-value data))]
        [form (request-drag-data data (list form) (lambda (got value) (when got (tell value))))]))
(define (drop-made d report)
  (drop-target #:over (lambda (e) (action-taken d e))
               #:on-drop (lambda (e action) (report-drop d e action #f #f report))))
;; An empty list has no row to be before or after: a drop there is 'on no row, whatever the places.
(define (row-drop-made d report)
  (row-drop #:over (lambda (e it place) (and (or (not it) (memq place (drop-description-places d))) (action-taken d e)))
            #:on-drop (lambda (e action it place) (report-drop d e action (and it (item-key it)) place report))))

;; Cells (rally #434). What is dragged says the version its places are of, for whoever it is dropped on; its text goes along when all of it is there.
(define ((cells-drag-made d table report) what range)
  (define text (table-text table range))
  (drag (drag-data #:text text
                   #:value (list (row-drag-description-tag d) (table-version table) what
                                 (list (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range))))
        #:actions (row-drag-description-actions d) #:on-end (end-of (row-drag-description-on-end d) report)))
;; 'on is a cell, and 'before or 'after a line between two rows or columns.
(define (cells-drop-made d table report)
  (define places (drop-description-places d))
  (grid-drop #:over (lambda (e place) (and (if (eq? (car place) 'cell) (memq 'on places) (or (memq 'before places) (memq 'after places))) (action-taken d e)))
             #:on-drop (lambda (e action place)
                         (table-send! table)
                         (define-values (version number) (values (table-version table) (table-number table)))
                         (report-drop d e action #f #f report #:as (lambda (form value) (cells-dropped version number form value action place))))))
