#lang racket/base
;; The element itself: what is kept of one, its place in the tree, whose it is, and its type's hooks called on it. Nothing here
;; changes what an element shows; properties are read in reading.rkt and set in writing.rkt.
(require racket/list "../../base/geom.rkt" "../../base/site.rkt" "../owner.rkt" "../invoker.rkt" "type.rkt")
(provide (struct-out focus-in) (struct-out painted) painted-ops element-min-content set-element-min-content! forget-min-content!
         (struct-out element) (struct-out tree-host) element-guarded? hook-failed hook-failed? call-hook element-edge? mark-edge!
         element-within-reach? element-data element-datum element-style-map type-of element-is? fresh-element-id element-made-at element-made-site element-error set-element-made-hook! make-element
         mark-control! element-control control? none element-children set-element-children! element-ancestors element-root
         element-descendants entries-within element-absolute-bounds all-kinds)

(struct focus-in (element))

;; What an element drew last, as the root keeps it (root/paint.rkt): the stamp of the run, and the operations
;; below its children and above them.
(struct painted (stamp under over))
(define (painted-ops p) (append (painted-under p) (painted-over p)))

;; The narrowest width of each container that was asked (layout.rkt's min-content-width), until what
;; it holds may have changed. Beside the element and not in it: few are ever asked.
(define min-contents (make-weak-hasheq))
(define (element-min-content el [none 'unknown]) (hash-ref min-contents el none))
(define (set-element-min-content! el w) (hash-set! min-contents el w))
(define (forget-min-content! el) (hash-remove! min-contents el))

;; ---- elements -------------------------------------------------------------------------------------

(struct element (id [type #:mutable] [key #:mutable] [parent #:mutable] [kids #:mutable] [appended #:mutable]
                 ;; locals: the properties set on it, an immutable table: most elements set two or three
                 [locals #:mutable]
                 ;; what its theme's rules say of it: a resolved-style (type.rkt) that it shares with all like it
                 [style #:mutable]
                 ;; the same by the properties' numbers (slots.rkt, rally #797): which it was given, as bits of two fixnums, and
                 ;; their values in the order of the numbers, a vector that is never changed, only replaced
                 [set0 #:mutable] [set1 #:mutable] [own #:mutable]
                 [states #:mutable] [flags #:mutable]
                 [size #:mutable] [bounds #:mutable] [last-c #:mutable] [intrinsic #:mutable]
                 ;; #f, or (cons constraints size): what it takes under other constraints than last-c (layout.rkt)
                 [other-size #:mutable]
                 ;; data*: #f until something is kept of the element (element-data)
                 ;; host: at the top of a tree that shows somewhere, what holds it (tree-host), else #f. owner: whose code made it (owner.rkt)
                 [host #:mutable] owner [data* #:mutable]
                 [context-cache #:mutable] [boundary? #:mutable]
                 ;; #f, or (cons stamp display-list): what its painter drew when it last ran (root.rkt)
                 [painted #:mutable]
                 ;; the controls it is, the outermost first: names (mark-control!)
                 [controls #:mutable]
                 ;; where the program made it, or #f (base/site.rkt)
                 site)
  #:property prop:owned (list (lambda (el) (element-owner el)) (lambda (el) (element-type-name (type-of el))) (lambda (el) (element-made-site el)))
  ;; #<button 17 "OK">: its type, its id, and its name or its content when that is text
  #:property prop:custom-write
  (lambda (el port mode)
    (define locals (element-locals el))
    (define content (element-type-content (type-of el)))
    (define label (or (hash-ref locals 'name #f) (and content (hash-ref locals content #f))))
    (fprintf port "#<~a ~a" (element-type-name (type-of el)) (element-id el))
    (when (string? label) (fprintf port " ~s" (if (> (string-length label) 40) (string-append (substring label 0 40) "...") label)))
    (write-string ">" port)))

;; What the top of a tree that shows somewhere has: procedures of the root that holds it (runtime/root/open.rkt), which hears what
;; changed and answers for the whole.
;;   (invalidated el kinds) (damaged el) (overflowed el) (leaving el) (subtree el kinds) (layout el) (life el) (claim-press el)
;;   (context) -> the inherited properties of the top   (fire el event within)   (shown-bounds el)   (root) -> the root
(struct tree-host (invalidated damaged overflowed leaving subtree layout context fire life claim-press shown-bounds root))

;; ---- hooks, and whose they are (rally #412, #461) ---------------------------------------------------------------------
;;
;; A hook of a type that a program defines, and any hook of an element that an owner's code made, is the application's code: it goes
;; through the invoker, told of the element and the hook, so one that raises, or that is ended, ends nothing else. A hook of Rally's own
;; types is called directly otherwise, which costs a frame nothing.
(define (element-guarded? el) (and (or (element-owner el) (element-type-outside? (type-of el))) #t))
(define hook-failed (string->uninterned-symbol "failed"))
(define (hook-failed? v) (eq? v hook-failed))
;; (call-hook el kind name accessor default arg ...)   what the hook gives; default, an expression, when it failed.
;; #:check says what a guarded one has to give.
(define-syntax call-hook
  (syntax-rules ()
    [(_ el kind name accessor default #:check ok? arg ...)
     (let* ([e el] [f (accessor (type-of e))])
       (if (element-guarded? e)
           (let ([v (invoke (lambda () (check-hook-result e 'name ok? (f e arg ...))) hook-failed 'kind 'name (element-owner e) e)])
             (if (hook-failed? v) default v))
           (f e arg ...)))]
    [(_ el kind name accessor default arg ...) (call-hook el kind name accessor default #:check values* arg ...)]))
(define (values* v) #t)
(define (check-hook-result el name ok? v)
  (unless (ok? v)
    (raise-arguments-error (element-type-name (type-of el)) (format "its ~a gave something else than it has to" name) "gave" v "wanted" ok?))
  v)

;; ---- a view that keeps to itself (rally #411) ---------------------------------------------------------------------------
;;
;; An edge is the element that holds an owner's view (elements/owned-view.rkt). What Rally looks up by a name in the tree stops at one,
;; and so does what an owner's code can walk to: from its own elements up to the edge, and all that is in them.
(define (element-edge? el) (element-datum el 'edge? #f))
(define (mark-edge! el) (hash-set! (element-data el) 'edge? #t))
;; Whether the code that runs may have el: the program's any, an owner's what it made and what is in that.
(define (element-within-reach? el)
  (define o (current-owner))
  (or (not o) (let up ([e el]) (and e (or (eq? (element-owner e) o) (up (element-parent e)))))))

;; What is kept of an element besides its properties, by the element's own type and by the engine: a mutable table,
;; made when it is first asked for. element-datum reads it without making one, and gives default back
;; as it is, a procedure too; what looks at every element uses that, since most keep nothing (rally #162).
(define (element-data el)
  (or (element-data* el)
      (let ([made (make-hasheq)]) (set-element-data*! el made) made)))
(define (element-datum el key default)
  (define data (element-data* el))
  (if data (hash-ref data key (lambda () default)) default))

;; What its style says, by name; the same map for the same style (rally #798)
(define (element-style-map el) (resolved-style-map (element-style el)))

;; An element's type now: the one it was made of, or what has replaced that since.
(define (type-of el) (latest (element-type el)))
(define (element-is? v c) (and (element? v) (eq? (type-of v) (latest c))))

(define next-id 0)
;; A process-unique id, from the same counter as elements' ids: accessibility.rkt gives one to each row of a
;; virtualized view, which is a node of the accessibility tree but not an element.
(define (fresh-element-id) (set! next-id (add1 next-id)) next-id)
;; What is told of each element made, or #f: for a program that is being developed (reload.rkt).
(define made-hook #f)
(define (set-element-made-hook! h) (set! made-hook h))
(define (make-element c #:key [key #f])
  (define el (new-element (latest c) key))
  (when made-hook (made-hook el))
  el)
;; The struct's constructor by name, so that a field added later shifts nothing (rally #797).
(define (element* #:id id #:type type #:key key #:parent parent #:kids kids #:appended appended #:locals locals #:style style
                  #:set0 set0 #:set1 set1 #:own own #:states states #:flags flags #:size size #:bounds bounds #:last-c last-c
                  #:intrinsic intrinsic #:other-size other-size #:host host #:owner owner #:data* data* #:context-cache context-cache
                  #:boundary? boundary? #:painted painted #:controls controls #:site site)
  (element id type key parent kids appended locals style set0 set1 own states flags size bounds last-c intrinsic other-size
           host owner data* context-cache boundary? painted controls site))
(define (new-element c key)
  (set! next-id (add1 next-id))
  (element* #:id next-id #:type c #:key key #:parent #f #:kids '() #:appended '() #:locals (hasheq) #:style (element-type-unstyled c)
            #:set0 0 #:set1 0 #:own no-values #:states (seteq*) #:flags all-kinds #:size no-size #:bounds no-bounds #:last-c #f
            #:intrinsic #f #:other-size #f #:host #f #:owner (current-owner) #:data* #f #:context-cache #f #:boundary? #f
            #:painted #f #:controls '() #:site (site-now)))
(define no-values (vector->immutable-vector (vector)))
;; Of an element that Rally made later, where what it is in was made
(define (element-made-site el) (and el (or (element-site el) (element-made-site (element-parent el)))))
(define (element-made-at el) (let ([s (element-made-site el)]) (and s (site->srcloc s))))
;; A control is made of elements, and the one that a person would call the control says so (rally #462): what define-control
;; makes is marked with its name. One made of another control is both, and its own name comes first.
(define (mark-control! el name) (set-element-controls! el (cons name (remq name (element-controls el)))))
(define (element-control el) (let ([names (element-controls el)]) (and (pair? names) (car names))))
(define (control? v name) (and (element? v) (memq name (element-controls v)) #t))
(define no-size (size 0 0))
(define no-bounds (rect 0 0 0 0))
(define (seteq*) '())

;; What raising raises for a wrong value says at its end where the program made el
(define-syntax-rule (element-error el raising) (placed-at "made at" (element-made-site el) raising))

;; `none` is type.rkt's
;; ---- the tree ---------------------------------------------------------------------------------------

;; An element's children are a list, which every reader walks. Children appended since the list was
;; last read wait, newest first, in `appended`, and join it at the next read: appending is constant
;; time, and building n children one at a time is linear (rally #131).
(define (element-children el)
  (define more (element-appended el))
  (cond
    [(null? more) (element-kids el)]
    [else
     (define all (append (element-kids el) (reverse more)))
     (set-element-kids! el all)
     (set-element-appended! el '())
     all]))
(define (set-element-children! el kids) (set-element-kids! el kids) (set-element-appended! el '()))

(define (element-ancestors el) (let loop ([p (element-parent el)]) (if p (cons p (loop (element-parent p))) '())))
(define (element-root el) (let loop ([e el]) (if (element-parent e) (loop (element-parent e)) e)))
;; In tree order, without el; one cons per element.
(define (element-descendants el)
  (let walk ([kids (element-children el)] [after '()])
    (for/foldr ([acc after]) ([k (in-list kids)])
      (cons k (walk (element-children k) acc)))))
;; Of table, whose keys are elements, the entries (cons element value) of el and of what is in el; el #f: all of them. A frame asks
;; for each element that moves, so what it costs must not grow with a table that every row of a list is in (rally #448):
;; a small table is gone through, and in a large one the elements of el are looked up.
(define (entries-within table el)
  (define (entry e) (let ([v (hash-ref table e none)]) (if (eq? v none) '() (list (cons e v)))))
  (cond
    [(hash-empty? table) '()]
    [(not el) (hash->list table)]
    [(null? (element-children el)) (entry el)]
    [(< (hash-count table) 64)
     (filter (lambda (e+v) (or (eq? (car e+v) el) (memq el (element-ancestors (car e+v))))) (hash->list table))]
    [else (append* (entry el) (map entry (element-descendants el)))]))
(define (element-absolute-bounds el)
  (define b (element-bounds el))
  (let climb ([a (element-parent el)] [x (rect-x b)] [y (rect-y b)])
    (if a
        (let ([ab (element-bounds a)]) (climb (element-parent a) (+ x (rect-x ab)) (+ y (rect-y ab))))
        (rect x y (rect-w b) (rect-h b)))))

(define all-kinds '(measure paint style accessibility))
