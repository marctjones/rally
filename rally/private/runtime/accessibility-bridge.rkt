#lang racket/base
;; Accessibility sessions (layer 3; design §9): the seam a platform bridge attaches to. A bridge
;; (AccessKit for VoiceOver, NVDA and Orca, after the MVP) is an adapter: a procedure that takes
;; tree updates. Attaching one sends the whole accessibility tree; after each frame in which anything the
;; tree shows may have changed, the session has the window's kept tree (kept-tree.rkt) brought up to date and sends only
;; the nodes that changed, the ids that went away, and the focus. That is AccessKit's TreeUpdate
;; shape, so the bridge is a translation, and controls never know a bridge exists. A window can have several sessions.
;;
;;   (attach-accessibility! r adapter #:start? [#t]) -> session      adapter: (accessibility-update -> any)
;;   (accessibility-session-start! s)   the whole tree now, if it was attached with #:start? #f and not started since. Till
;;       then no tree is made: that walks every element, after each frame, for nobody (#399)
;;   #:later? to attach: a procedure that is asked after a frame in which the tree changed whether it may wait. When it says yes, whoever attached the session calls
;;       (accessibility-session-tell! s) as soon as the frame is on the screen, so that nobody waits for the tree to see what they typed (rally #735). It waits
;;       for one frame at most: the next one tells it with what that changed. (accessibility-session-owes? s): whether it waits. Where the focus is and what is
;;       open never waits: a menu on the screen that VoiceOver has not been told of, it reads by itself, and says a word twice
;;   (detach-accessibility! s)
;;   (accessibility-action! s id action [arg]) -> #t when the node supports it, else #f
;;       runs it as input would: a press fires the click, 'focus moves the focus
;;   (accessibility-session-node s id)  the node as last sent, or #f
;;   (window-node r)   kept-tree.rkt's: the whole tree, made now, which rally/test finds in
;;
;;   accessibility-update: nodes (flat accessibility-nodes whose children are ids and whose actions are
;;   names, as kept-tree.rkt has them), removed (ids), focus (an id or #f),
;;   root (the window node's id), announcements (what live nodes' changes say: (cons 'polite text)
;;   or (cons 'assertive text), for a platform that speaks them itself; and (cons 'left text), what is wrong with the field that the
;;   focus just left, for one whose screen reader doesn't say it by itself), live (id -> the node as it was
;;   built, or #f: its whole text and its text-bounds can be read from it, for a platform that is asked
;;   for more than the update says; good until the next update, and the newest tree's even when no
;;   update was sent for it).
(require "../base/contract.rkt" racket/list "../tree/element.rkt" "../mechanisms/accessibility.rkt" "kept-tree.rkt" "root.rkt")
(define id/c exact-positive-integer?)
(provide
 (contract-out
  [attach-accessibility! (->* (root? (-> accessibility-update? any)) (#:start? boolean? #:later? (-> any/c)) accessibility-session?)]
  [accessibility-session-owes? (-> accessibility-session? boolean?)]
  [accessibility-session-tell! (-> accessibility-session? void?)]
  [accessibility-session-start! (-> accessibility-session? void?)]
  [detach-accessibility! (-> accessibility-session? void?)]
  [accessibility-action! (->* (accessibility-session? id/c symbol?) (any/c) boolean?)]
  [accessibility-session-node (-> accessibility-session? id/c (or/c #f accessibility-node?))]
  [accessibility-session? (-> any/c boolean?)]
  [window-node (-> root? accessibility-node?)]
  [accessibility-node-says (-> accessibility-node? (or/c #f string?))]
  [struct accessibility-update
    ([nodes (listof accessibility-node?)] [removed (listof id/c)] [focus (or/c #f id/c)] [root id/c]
     [announcements (listof (cons/c (or/c 'polite 'assertive 'left) string?))]
     [live (-> id/c (or/c #f accessibility-node?))])]))

(struct accessibility-update (nodes removed focus root announcements live) #:transparent)
;; tree: the window's kept tree, #f until the session starts. stop!: ends its watch
(struct accessibility-session (root adapter [hook #:mutable] [tree #:mutable] [stop! #:mutable] [owes? #:mutable]))
(define (accessibility-session-started? s) (and (accessibility-session-tree s) #t))

(define (attach-accessibility! r adapter #:start? [start? #t] #:later? [later? (lambda () #f)])
  (define s (accessibility-session r adapter #f #f void #f))
  ;; the tree tells every session that has started, whichever hook has it read; before a start there is none, and it tells it all.
  ;; Each session has a procedure of its own, as the root takes a hook away by eq?
  (define at #f)   ; the focus and the overlays as they were last told
  (define (hook r)
    (define now (cons (root-focused r) (root-overlays r)))
    (define stayed? (equal? now at))
    (set! at now)
    (cond
      [(accessibility-session-owes? s) (accessibility-session-tell! s)]
      [(and (accessibility-session-started? s) (root-accessibility-dirty? r) stayed? (later?))
       (set-root-accessibility-dirty?! r #f)      ; or it would ask for a frame
       (set-accessibility-session-owes?! s #t)]
      [else (read-changes! r)]))
  (set-accessibility-session-hook! s hook)
  (root-add-frame-hook! r hook)
  (when start? (accessibility-session-start! s))
  s)
(define (accessibility-session-tell! s)
  (when (accessibility-session-owes? s)
    (define r (accessibility-session-root s))
    (set-accessibility-session-owes?! s #f)
    (set-root-accessibility-dirty?! r #t)
    (read-changes! r)
    (void)))
(define (accessibility-session-start! s)
  (unless (accessibility-session-started? s)
    (define r (accessibility-session-root s))
    (define tree (window-tree r))
    (set-root-accessibility-dirty?! r #f)
    (set-accessibility-session-tree! s tree)
    (define (send! nodes removed focus announcements)
      ((accessibility-session-adapter s)
       (accessibility-update nodes removed focus (accessibility-node-id (kept-top tree)) announcements
                             (lambda (id) (kept-node tree id)))))
    ;; What the live nodes behind a modal dialog said last, by id: they leave the tree while it is open, and are no news when it closes.
    (define behind (make-hasheqv))
    (define at (kept-focus tree)) (define wrong-then (mistake-of (and at (kept-flat tree at))))   ; where the focus is, and what was wrong there as it came
    (define (follow changed removed focus old)
      (define modal? (root-modal r))
      (when modal?
        (for* ([id (in-list removed)] [n (in-value (old id))] #:when (and n (accessibility-node-live n))) (hash-set! behind id (accessibility-node-says n))))
      (define news
        (for*/list ([n (in-list changed)] #:when (accessibility-node-live n)
                    [before (in-value (let ([o (old (accessibility-node-id n))]) (if o (accessibility-node-says o) (hash-ref behind (accessibility-node-id n) #f))))]
                    [a (in-value (announcement before n))] #:when a)
          a))
      (unless modal? (hash-clear! behind))
      (define wrong (and at (not (equal? at focus)) (mistake-of (kept-flat tree at))))
      ;; a form's live text may say the same
      (define left (if (and wrong (not (equal? wrong wrong-then)) (not (member wrong (map cdr news)))) (list (cons 'left wrong)) '()))
      (unless (equal? at focus)
        (set! at focus)
        (set! wrong-then (mistake-of (and at (kept-flat tree at)))))
      (send! changed removed focus (append news left)))
    (set-accessibility-session-stop!! s (kept-watch! tree follow))
    ;; the first update is the tree as it stands: nothing in it has just happened
    (send! (kept-flats tree) '() (kept-focus tree) '())))

(define (detach-accessibility! s)
  (define r (accessibility-session-root s))
  (when (accessibility-session-owes? s)        ; another session of the window still waits for it
    (set-accessibility-session-owes?! s #f)
    (set-root-accessibility-dirty?! r #t))
  (root-remove-frame-hook! r (accessibility-session-hook s))
  ((accessibility-session-stop! s))
  (forget-window-tree! r))

;; What is wrong with what a node holds, or #f.
(define (mistake-of n)
  (define said (and n (memq 'invalid (accessibility-node-states n)) (assq 'description (accessibility-node-extras n))))
  (and said (cdr said)))
;; What a live node says: its value or its name.
(define (accessibility-node-says n)
  (define v (accessibility-node-value n))
  (cond [(assq 'value-text (accessibility-node-extras n)) => cdr]   ; "40 percent", not 40
        [(string? v) v] [v (format "~a" v)] [else (accessibility-node-name n)]))
;; What a live node's change says: its new value or name, when that differs from the last one sent.
(define (announcement before n)
  (define now (accessibility-node-says n))
  (and now (not (string=? now "")) (not (equal? now before)) (cons (accessibility-node-live n) now)))

(define (accessibility-session-node s id) (let ([t (accessibility-session-tree s)]) (and t (kept-flat t id))))

;; A node's action, as the platform's assistive technology asks for it. The element's own actions
;; run as its class says; 'focus moves the focus to the element (or, for a virtual child, to the
;; element that holds it, and then runs the child's own 'focus when it has one).
(define (accessibility-action! s id action [arg #f])
  (define r (accessibility-session-root s))
  (define n (let ([t (accessibility-session-tree s)]) (and t (kept-node t id))))
  (define acts (and n (accessibility-node-actions n)))
  (cond
    [(not (and acts (hash-has-key? acts action))) #f]
    [else
     (define f (hash-ref acts action))
     (cond
       [(and (eq? action 'focus) (not f))
        (define el (find-element r id))
        (when el (root-focus! r el))]
       [else (f arg)])
     #t]))

(define (find-element r id)
  (for/or ([top (in-list (cons (root-element r) (root-overlays r)))])
    (for/first ([e (in-list (cons top (element-descendants top)))] #:when (= (element-id e) id)) e)))
