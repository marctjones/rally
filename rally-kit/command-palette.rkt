#lang racket/base
;; A command palette (#362): every command of an application, found by typing.
;;
;;   (define asking? (signal #f))
;;   (column #:keys (hash '(meta shift #\p) (lambda () (signal-set! asking? #t)))
;;           ...
;;           (command-palette commands #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))))
;;
;; commands is a list of actions, or a signal of one: the actions of the menu bar and the toolbar, which carry their titles,
;; keys, icons and whether they can run. One that cannot is left out. It takes no room where it is put, and opens near the
;; top of the window. The focus stays in its field; the arrows move in the list, Return or a click runs the command, and
;; Escape or a press elsewhere closes it. The focus is back where it was before the command runs, so Copy copies from there.
;;
;; #:rank says how well a command goes with what is typed: a number, higher first, or #f to leave it out. Commands that go
;; equally well keep their order.
(require racket/contract/base racket/list racket/string "../main.rkt" "../draw.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide command-palette
         (contract-out [command-rank (-> string? action? (or/c #f real?))]))

;; Each word typed is in the title. Best when the title starts with what is typed, then when each word starts one of its words.
(define (command-rank typed act)
  (define title (string-foldcase (menu-label-text (action-title act))))
  (define sought (string-foldcase (string-trim typed)))
  (cond [(not (has-the-words? sought title)) #f]
        [(string-prefix? title sought) 2]
        [(for/and ([s (in-list (string-split sought))])
           (for/or ([w (in-list (string-split title))]) (string-prefix? w s)))
         1]
        [else 0]))

(define (ranked rank typed acts)
  (define found
    (for*/list ([a (in-list acts)] #:when (action-offered? a) [r (in-value (rank typed a))] #:when r) (cons r a)))
  (map cdr (sort found > #:key car)))

(define widest 560) (define highest 320)
(define from-top 48)   ; how far below the window's top it opens

(define command-palette
  (control-procedure 'command-palette popup-type #:without '(anchor placement kind match-width?)
    (properties [open? #f #:contract boolean?] [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))]
                [rank command-rank #:contract (takes/c (-> string? action? (or/c #f real?)))])
    (lambda (opts pass commands)
      (define given (hash-ref opts '#:open?))
      (define open? (->signal given))
      (define on-dismiss (hash-ref opts '#:on-dismiss))
      (define rank (hash-ref opts '#:rank))
      (define all (->signal commands))
      (define typed (signal ""))
      (define chosen (signal 0))   ; an index in what is shown
      (define shown (computed (lambda () (ranked rank (signal-ref typed) (signal-ref all)))))
      (define anchor (signal #f))
      (define width (signal widest))
      (define height (signal highest))
      (define (close!)
        (unless (signal? given) (signal-set! open? #f))
        (when on-dismiss (on-dismiss)))
      (define (run! i)
        (define act (list-ref (signal-peek shown) i))
        (define r (element-root-of el))
        (close!)
        ;; once the frame that closes it is laid out the focus is where it was
        (element-after-layout! el (lambda () (root-perform! r act))))
      (define commands-list
        (list-view #:source (signal-map command-source shown) #:role 'list-box #:style 'popup-list #:name (kit-word 'commands)
                   #:height height #:empty (kit-word 'no-commands)
                   #:selected (signal-map (lambda (i acts) (and (< i (length acts)) i)) chosen shown)
                   #:on-select (lambda (i) (signal-set! chosen i)) #:on-activate run!))
      (define el
        (pass popup #:open? open? #:on-dismiss close! #:anchor anchor
              (column #:role 'dialog #:name (kit-word 'commands) #:width width #:padding 8 #:gap 6
                      #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 8)
                      #:shadow (shadow #:y 8 #:blur 16) #:shadow-radius 8
                      (text-field typed #:name (kit-word 'find-command) #:placeholder (kit-word 'find-command)
                                  #:suggestions commands-list
                                  #:on-edit (lambda (s) (with-transaction (signal-set! typed s) (signal-set! chosen 0))))
                      commands-list)))
      ;; each time it opens: nothing typed, and in the middle of the window as wide as that is now
      (define (begin! now?)
        (define r (element-root-of el))
        (when (and now? r)
          (define at (let ([p (element-parent el)]) (if p (element-absolute-bounds p) (rect 0 0 0 0))))
          (define w (min widest (max 0 (- (root-width r) 24))))
          (with-transaction
            (signal-set! typed "") (signal-set! chosen 0) (signal-set! width w)
            (signal-set! height (max 60 (min highest (- (root-height r) from-top 64))))
            (signal-set! anchor (rect (- (/ (- (root-width r) w) 2) (rect-x at)) (- from-top (rect-y at)) w 0)))))
      (while-attached! el (lambda () (begin! (signal-peek open?)) (signal-observe! open? begin!)))
      el)))

(define (command-source acts)
  (define (act i) (list-ref acts i))
  (list-source (range (length acts))
               #:label (lambda (i) (menu-label-text (action-title (act i))))
               #:icon (lambda (i) (action-icon (act i)))
               #:detail (lambda (i) (let ([keys (action-keys (act i))]) (and (pair? keys) (shortcut->string (car keys)))))))
