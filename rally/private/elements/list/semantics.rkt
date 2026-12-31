#lang racket/base
;; What assistive technology is told of the rows.
(require racket/list (only-in racket/string string-join) "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/item-source.rkt"
         (only-in "../../tree/action.rkt" action-with off-because-why off-because-offer)
         (only-in "../../mechanisms/accessibility.rkt" vnode) "state.rkt" "kind.rkt" "rows.rkt" "geometry.rkt" "selection.rkt" "headings.rkt" (only-in "scroll.rkt" list-view-scroll-to!)
         "row-views.rkt")
(provide a11y-rows)

(define child-role (hasheq 'list 'list-item 'tree 'tree-item 'menu 'menu-item 'tab-list 'tab
                           'list-box 'list-box-option 'table 'row))

;; i -> how many of the rows up to it are no separators; at the number of rows, how many are not in all. Read once.
(define (ordinals el)
  (define st (state el))
  (unless (list-state-ordinals st)
    (set-list-state-ordinals! st (for/fold ([acc '()] [n 0] #:result (list->vector (reverse (cons n acc)))) ([i (in-range (n-rows el))])
                                   (define next (if (sep? el i) n (add1 n)))
                                   (values (cons next acc) next))))
  (define v (list-state-ordinals st))
  (lambda (i) (vector-ref v i)))

;; What the columns after the first show, which a row's name does not say; #f without columns.
(define (further-cells el s it)
  (define said (if (columns el) (filter (lambda (c) (and (string? c) (not (string=? c "")))) (source-cells s it)) '()))
  (and (pair? said) (string-join said ", ")))

;; The step that a row which is off offers, as an action of its node: in a menu, which closes first, as its explanation does
(define (offer-of el why)
  (define offer (and why (off-because-offer why)))
  (define close! (element-datum el 'before-offer void))
  (if offer (list (action-with offer #:run (lambda () (close!) (offer)))) '()))

;; What a table's row shows in each column.
(define (cell-nodes el i texts row)
  (define key (source-row-key (rows-ref (list-view-rows el) i)))
  (define w (rect-w (element-bounds el)))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (for/list ([c (in-list texts)] [span (in-list (if (columns el) (column-spans el w) (list (cons 0 w))))] [j (in-naturals)])
    (vnode (list 'cell key j) 'cell (and (string? c) c) #:row-index i #:column-index j
           #:bounds (rect (if rtl? (- w (car span) (cdr span)) (car span)) (rect-y row) (cdr span) (rect-h row)))))

(define (a11y-rows el)
  (define rs (list-view-rows el)) (define s (src el)) (define role (list-view-role el))
  (define tree? (eq? role 'tree))
  (define sel (selected-index el))
  (define w (rect-w (element-bounds el)))
  (define in-view (shown-rects el))
  (define-values (before after) (beside-rects el in-view))
  (define beside (for/hasheqv ([s (in-sequences before after)]) (values (car s) #t)))
  (define shown (filter-not (lambda (s) (sep? el (car s))) (append before in-view after)))
  ;; which one of the rows that are no separators each is, and how many those are
  (define ordinal (if (and (source-has-separators? s) (not tree?)) (ordinals el) add1))
  (define count (cond [tree? #f] [(source-has-separators? s) (ordinal (rows-count rs))] [else (rows-count rs)]))
  (append
   (heading-nodes el)
   (let ([nothing (said-of-none el)]) (if nothing (list (vnode '(nothing) 'label nothing #:bounds (rect 0 (rows-top el) w (row-h el)))) '()))
   (for/list ([p (in-list shown)])
    (define i (car p)) (define rr (cdr p))
    (define table? (eq? role 'table))
    (define r (rows-ref rs i)) (define it (source-row-item r))
    (define on? (source-enabled? s it))
    (define why (and (not on?) (source-off-because s it)))
    (define-values (pos size)
      (cond
        [tree?
         (define p (rows-parent-index rs i))
         (define sibs (if p (source-children s (source-row-item (rows-ref rs p))) (source-roots s)))
         (values (add1 (or (for/first ([x (in-list sibs)] [j (in-naturals)] #:when (equal? (source-key s x) (source-row-key r))) j) 0))
                 (length sibs))]
        [else (values (ordinal i) count)]))
    (define check (source-checked s it))
    (define popup (source-popup s it))   ; a menu's row that opens a submenu
    (vnode (source-row-key r)
           (if (and check (eq? role 'menu)) 'menu-item-checkbox (hash-ref child-role role 'list-item))
           (source-label s it)
           #:bounds (if (and (horizontal? el) (eq? (property el 'direction) 'rtl))
                        (rect (- w (rect-x rr) (rect-w rr)) (rect-y rr) (rect-w rr) (rect-h rr))
                        rr)
           #:states (append (if (selected-row? el i (source-row-key r) sel) '(selected) '()) (if on? '() '(disabled))
                            (case check [(on) '(checked)] [(off) '(checkbox-role)] [(mixed) '(mixed)] [else '()])
                            (if (source-current? s it) '(current) '())
                            (case (source-row-kind r) [(expanded) '(expanded)] [(collapsed) '(collapsed)] [else '()])
                            (case popup [(open) '(has-popup expanded)] [(closed) '(has-popup collapsed)] [else '()]))
           #:out-of-view? (hash-ref beside i #f)
           #:actions (cond
                       [(not on?) (offer-of el why)]
                       [else
                        (define key (source-row-key r))
                        (define (idx) (rows-index (list-view-rows el) key))
                        (define basic (hasheq 'select (lambda (arg) (let ([j (idx)]) (when j (select-index! el j #:choose (if (many? el) 'toggle 'only)))))
                                          'press (lambda (arg) (activate! el (idx)))))
                        (define a (if (measured? el) basic (hash-set basic 'scroll-into-view (lambda (arg) (list-view-scroll-to! el key)))))
                        (case (source-row-kind r)
                          [(collapsed) (hash-set a 'expand (lambda (arg) (list-view-expand! el key #t)))]
                          [(expanded) (hash-set a 'collapse (lambda (arg) (list-view-expand! el key #f)))]
                          ;; to open its menu is to activate it
                          [else (if (eq? popup 'closed) (hash-set a 'expand (hash-ref a 'press)) a)])])
           #:element (row-view-of el (source-row-key r))
           #:description (let ([cells (further-cells el s it)] [said (and why (off-because-why why))]) (if (and cells said) (string-append said ". " cells) (or said cells)))
           #:presents (source-presents s it) #:text (lambda () (row-line el it))
           #:shortcut (source-detail s it)
           #:level (and tree? (add1 (source-row-depth r))) #:position pos #:set-size size
           #:row-index (and (or tree? table?) i)   ; among all rows, where its position is among its siblings
           #:children (if table? (cell-nodes el i (cons (source-label s it) (source-cells s it)) rr) '())))))
