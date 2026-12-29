#lang racket/base
;; The gallery's page of tiles (rally #640): 10,000 pictures in a list that shows them beside each other, as many as there is room for.
(require racket/contract/base racket/list racket/set
         "page.rkt" "../../rally/main.rkt" "../../rally/transfer.rkt" "../../rally/draw.rkt" "../../rally/element.rkt"
         (only-in "../../rally/test.rkt" headless-frame! headless-key!))
(provide (contract-out [tile-pages (listof page?)]))

(define total 10000)
;; Each picture is made of its number: a sky, a sun and hills
(struct scene (number) #:transparent)
(define (scene-name s) (format "Hills ~a" (add1 (scene-number s))))
(define (scene-size s) (format "~a KB" (+ 120 (modulo (* 37 (scene-number s)) 900))))
(define skies '#("#8fb8de" "#f2b880" "#c79ac4" "#9fd3c7" "#f4d58d"))
(define grounds '#("#3f6b4f" "#6b4f3f" "#4b4a6b" "#2f6f73"))
(define ((draw-scene s) g w h look)
  (define n (scene-number s))
  (define (hill at high role)
    (fill-path! g role (path (list (list 'move 0 h) (list 'line 0 (* h high)) (list 'line (* w at) (* h (- high 0.25))) (list 'line w (* h (+ high 0.05))) (list 'line w h) '(close))) 0 0))
  (gfx-set-smoothing! g 'smoothed)
  (fill-rect! g (vector-ref skies (modulo n 5)) 0 0 w h)
  (fill-rounded-rect! g "#fff4c2" (* w (/ (+ 10 (modulo (* n 13) 70)) 100)) (* h 0.12) 16 16 8)
  (hill (/ (+ 20 (modulo (* n 29) 60)) 100) 0.65 (vector-ref grounds (modulo n 4)))
  (hill (/ (+ 20 (modulo (* n 17) 60)) 100) 0.85 (color-shade (vector-ref grounds (modulo n 4)) -0.1)))
(define (scene-tile s selected?)
  (column #:gap 4 #:align 'stretch
          (canvas (draw-scene s) #:grow 1)
          (text (scene-name s) #:align 'center)))

(define kinds '(pictures icons list))
(define (tiles-view)
  (define scenes (mutable-items (build-list total scene)))
  (define look (signal 'pictures))
  (define chosen (signal (set)))
  ;; the pictures chosen go before or after the one they are dropped at, in their order
  (define (put! moved item place)
    (define moving (list->set moved))
    (define kept (filter (lambda (s) (not (set-member? moving s))) (items->list scenes)))
    (unless (set-member? moving item)
      (define at (+ (index-of kept item) (if (eq? place 'after) 1 0)))
      (define-values (before after) (split-at kept at))
      (items-reset! scenes (append before moved after))))
  (define pictures
    (list-view #:key 'pictures #:grow 1 #:name "Pictures" #:selection 'many
               #:source (list-source scenes #:label scene-name #:key scene-number #:icon (lambda (s) 'image) #:detail scene-size)
               #:tile-size (signal-map (lambda (v) (case v [(pictures) (cons 132 110)] [(icons) (cons 104 92)] [else #f])) look)
               #:row (signal-map (lambda (v) (and (eq? v 'pictures) scene-tile)) look)
               #:selected-keys chosen #:on-select-keys (lambda (keys) (signal-set! chosen keys))
               #:drag-row (lambda (s)
                            (define moved (if (set-member? (signal-peek chosen) (scene-number s))
                                              (filter (lambda (s) (set-member? (signal-peek chosen) (scene-number s))) (items->list scenes))
                                              (list s)))
                            (drag (drag-data #:value moved) #:actions '(move)))
               #:drop-row (row-drop #:over (lambda (e item place) (and item (not (eq? place 'on)) (drag-data-value (drop-event-data e)) 'move))
                                    #:on-drop (lambda (e action item place) (put! (drag-data-value (drop-event-data e)) item place)))))
  (column #:gap 8 #:grow 1
          (row #:gap 12 #:align 'center
               (radio-group '("Pictures" "Icons" "A list") #:key (quote as) #:name "Show as" #:orientation 'horizontal #:selection (signal-map (lambda (v) (index-of kinds v)) look)
                            #:on-change (lambda (i) (signal-set! look (list-ref kinds i))))
               (text (signal-map (lambda (keys) (format "~a of ~a chosen" (set-count keys) total)) chosen) #:style-class 'secondary))
          pictures))

(define (tops el) (define l (part el 'pictures)) (for/list ([i (in-range 3)]) (list-view-row-rect l i)))
(define tiles-page
  (page 'tiles "Tiles" #:icon 'image
        #:about "10,000 pictures in one list, as tiles with an element each, as icons with a name and a size, or as rows. Only those in sight are made. What is chosen and where the list is stay when the kind changes. The arrows go in all four directions, Shift chooses a range, and what is chosen can be dragged to another place."
        #:view tiles-view
        #:exercise (exercise "scroll" (lambda (el root) (lambda (i) (wheel! root (part el 'pictures) (if (< (modulo i 60) 30) 1 -1)))))
        #:checks
        (list
         (check "tiles are beside each other, and only those in sight are made"
                (lambda (hl el)
                  (define at (tops el))
                  (expect "one line" (rect-y (first at)) (rect-y (second at)))
                  (expect "side by side" (rect-x (second at)) (+ (rect-x (first at)) (rect-w (first at))))
                  (expect "few elements" (< (length (element-children (part el 'pictures))) 200) #t)))
         (check "Right goes to the next tile and Down to the next line, and the choice stays in a list of rows"
                (lambda (hl el)
                  (define l (part el 'pictures))
                  (focus-on! hl l)
                  (list-view-select! l 0)
                  (headless-key! hl 'right) (headless-key! hl 'down)
                  (define now (property l 'selected))
                  (expect "a line further" (rect-x (list-view-row-rect l now)) (rect-x (list-view-row-rect l 1)))
                  (click! hl (third (element-children (part el 'as))))
                  (headless-frame! hl)
                  (expect "the same" (property l 'selected) now)
                  (expect "rows" (rect-x (list-view-row-rect l 1)) (rect-x (list-view-row-rect l 0))))))
        #:gaps '()))
(define tile-pages (list tiles-page))
