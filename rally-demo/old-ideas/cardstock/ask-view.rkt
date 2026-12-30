#lang racket/base
;; Cards with blanks, on the screen: question cards beside each other, what was found in their blanks, and all answers in a table below.
;; What is asked is in a signal of the program's, so it is there again when one comes back. Nothing here changes a card.
(require racket/contract/base racket/list racket/match racket/string "../../../rally/main.rkt" "../../../rally/grid.rkt" (only-in "../../../rally-kit/private/parts.rkt" ground)
         "../base/things.rkt" "model.rkt" "asking.rkt")
(provide (contract-out [ask-view (-> signal? signal? (-> string?) #:on-keep (-> question? string? any) #:on-forget (-> id/c any) element?)]))

(define most-columns 14)

(define (ask-view state asked today #:on-keep keep! #:on-forget forget!)
  (define (now) (signal-peek state))
  (define q (signal-map (lambda (s q) (still-asked s q)) state asked))
  (define (change! f) (with-transaction (signal-set! asked (f (still-asked (now) (signal-peek asked)))) (signal-set! at 0)))
  (define answers (signal-map (lambda (s q) (find-answers s q (today))) state q))
  (define at (signal 0))
  ;; the answer that stands in the blanks: a hash of a question card's id to a card's
  (define shown (signal-map (lambda (a i) (define rows (found-rows a)) (and (pair? rows) (list-ref rows (min i (sub1 (length rows)))))) answers at))
  (define (go! by) (define n (length (found-rows (signal-peek answers)))) (when (> n 0) (signal-update! at (lambda (i) (modulo (+ (min i (sub1 n)) by) n)))))
  (define (kind-name s id) (define t (store-thing s id)) (if t (name-of t) ""))
  (define (field-name s id) (define t (store-thing s id)) (if t (name-of t) ""))
  (define (place-name s q place) (define w (findf (lambda (w) (= (car place) (wanted-id w))) (question-cards q))) (if w (format "~a of ~a" (field-name s (cdr place)) (kind-name s (wanted-sort w))) ""))

  (define (question-card id)
    (define (mine q) (findf (lambda (w) (= id (wanted-id w))) (question-cards q)))
    (define w0 (mine (signal-peek q)))
    (define sort (wanted-sort w0))
    (define none? (signal-map (lambda (q) (define w (mine q)) (and w (wanted-none? w))) q))
    (column #:width 270 #:gap 10 #:padding 14 #:align 'stretch #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 8)
            (row #:gap 8 #:align 'center
                 (text (signal-map (lambda (s) (kind-name s sort)) state) #:style-class 'subtitle #:grow 1)
                 (icon-button 'dismiss #:name (format "Take away the card ~a" (kind-name (now) sort)) #:action (lambda () (change! (lambda (q) (without-card q id))))))
            (signal-view (signal-map (lambda (s) (if (store-thing s sort) (map (lambda (f) (cons (thing-id f) (part-type f))) (reading-order (fields-of s sort))) '())) state)
                         (lambda (fields) (column #:gap 10 #:align 'stretch (for/list ([f (in-list fields)]) (blank id (car f) (cdr f) mine none?)))))
            (checkbox "There is no such card" #:checked? none? #:on-change (lambda (v) (change! (lambda (q) (set-none q id v)))))))
  (define (blank id f type mine none?)
    (define place (cons id f))
    (define name (signal-map (lambda (s) (field-name s f)) state))
    (define given (signal-map (lambda (q) (define w (mine q)) (if w (hash-ref (wanted-given w) f "") "")) q))
    (define filled
      (signal-map (lambda (s row none?) (define card (and row (not none?) (hash-ref row id #f))) (define t (store-thing s f))
                    (if (and card t (store-thing s card)) (let-values ([(words _) (shown-text s card t (today))]) (string-replace words "\n" " ")) ""))
                  state shown none?))
    ;; the other places that hold this blank, whichever of the two says so
    (define link (signal-map (lambda (q) (define l (findf (lambda (l) (or (equal? place (car l)) (equal? place (cdr l)))) (question-links q))) (and l (if (equal? place (car l)) (cdr l) (car l)))) q))
    (define others (signal-map (lambda (s q) (if (equal? type "long") '() (map (lambda (p) (cons p (place-name s q p))) (places-for s q place)))) state q))
    (define sharing? (signal #f))
    (define trouble (signal-map (lambda (s t) (define p (store-thing s f)) (or (and p (given-trouble s p t (today))) "")) state given))
    (column #:gap 3 #:align 'stretch
            (row #:gap 4 #:align 'center
                 (text name #:style-class 'secondary #:grow 1)
                 (icon-button 'link #:name (signal-map (lambda (n) (format "Share the blank ~a" n)) name) #:tooltip "The same as on another card" #:control-height 20 #:min-width 20 #:padding-x 2
                              #:visible? (signal-map pair? others) #:action (lambda () (signal-update! sharing? not))))
            (text-field given #:name name #:placeholder filled #:on-change (lambda (t) (change! (lambda (q) (write-given q id f t)))))
            (text trouble #:style-class 'error #:wrap? #t #:visible? (signal-map (lambda (t) (not (string=? "" t))) trouble))
            ;; shown where a blank is shared, or is about to be
            (signal-view (signal-map (lambda (os l open?) (if (or l open?) os '())) others link sharing?)
                         (lambda (os)
                           (if (null? os) (text "" #:height 0)
                               (choice (cons #f (map car os)) #:name (signal-map (lambda (n) (format "~a is the same as" n)) name) #:font 'caption
                                       #:label (lambda (p) (if p (format "= ~a" (cdr (or (assoc p os) (cons p "")))) "a blank of its own")) #:selected link
                                       #:on-change (lambda (p) (change! (lambda (q) (link-place (without-links-of q place) place p))))))))))
  (define (without-links-of q place) (struct-copy question q [links (filter (lambda (l) (not (or (equal? place (car l)) (equal? place (cdr l))))) (question-links q))]))

  ;; ---- all answers ----
  (define columns                                          ; (question card's id . field's id) and a heading; a blank that is shared stands once
    (signal-map (lambda (s q)
                  (define cards (filter (lambda (w) (not (wanted-none? w))) (question-cards q)))
                  (define all (for*/list ([w (in-list cards)] [f (in-list (reading-order (fields-of s (wanted-sort w))))] #:unless (equal? "long" (part-type f))
                                          #:unless (for/or ([l (in-list (question-links q))]) (define p (cons (wanted-id w) (thing-id f))) (define o (cond [(equal? p (car l)) (cdr l)] [(equal? p (cdr l)) (car l)] [else #f])) (and o (< (car o) (car p)))))
                                (list (wanted-id w) (thing-id f) (if (null? (cdr cards)) (name-of f) (format "~a: ~a" (kind-name s (wanted-sort w)) (name-of f))))))
                  (if (> (length all) most-columns) (take all most-columns) all))
                state q))
  (define rows (signal-map (lambda (a) (list->vector (found-rows a))) answers))
  (define (cell r c) (match-define (list id f _) (list-ref (signal-peek columns) c)) (define card (hash-ref (vector-ref (signal-peek rows) r) id #f)) (define t (store-thing (now) f))
    (if (and card t (store-thing (now) card)) (let-values ([(words _) (shown-text (now) card t (today))]) words) ""))
  (define table
    (grid-view #:name "Answers" #:grow 1 #:column-width 150
               #:source (grid-source #:rows (lambda () (vector-length (signal-ref rows))) #:columns (lambda () (length (signal-ref columns))) #:cell cell #:column-label (lambda (c) (third (list-ref (signal-peek columns) c)))
                                     #:presents (lambda (r c) (store-thing (signal-ref state) (hash-ref (vector-ref (signal-ref rows) r) (first (list-ref (signal-ref columns) c)) #f)))
                                     #:align (lambda (_r c) (define t (store-thing (now) (second (list-ref (signal-peek columns) c)))) (if (and t (equal? "number" (part-type t))) 'end 'start))
                                     #:revision (signal-map list rows columns state))
               #:selection (signal-map (lambda (i a) (cell-selection (min i (max 0 (sub1 (length (found-rows a))))) 0)) at answers)
               #:on-select (lambda (selection) (signal-set! at (grid-selection-row selection)))))
  (define said
    (signal-map (lambda (q a i)
                  (define n (length (found-rows a)))
                  (cond [(null? (question-cards q)) ""] [(found-fault a) => values] [(= n 0) "No card fits."] [(found-more? a) (format "~a of more than ~a answers" (add1 (min i (sub1 n))) n)] [else (format "~a of ~a" (add1 (min i (sub1 n))) (if (= n 1) "1 answer" (format "~a answers" n)))]))
                q answers at))
  (define any? (signal-map (lambda (q) (pair? (question-cards q))) q))
  (define many? (signal-map (lambda (a) (> (length (found-rows a)) 1)) answers))
  (define words (signal-map (lambda (s q) (question-words s q)) state q))
  (define kept (signal-map (lambda (s) (map (lambda (t) (cons (thing-id t) (name-of-kept t))) (kept-questions s))) state))
  (define (name-of-kept t) (thing-field t 'name))
  (define this-kept (signal-map (lambda (k w) (define p (findf (lambda (p) (string=? w (cdr p))) k)) (and p (car p))) kept words))
  (column #:grow 1 #:padding 12 #:gap 10 #:align 'stretch
          (row #:gap 8 #:align 'center
               (text "Ask with a card of" #:style-class 'secondary)
               (signal-view (signal-map (lambda (s) (for/list ([t (in-list (sorts s))] [_ (in-range 6)]) (cons (thing-id t) (name-of t)))) state)
                            (lambda (ks) (row #:gap 6 (for/list ([k (in-list ks)]) (button (cdr k) #:name (format "Ask with a card of ~a" (cdr k)) #:enabled? (signal-map (lambda (q) (if (< (length (question-cards q)) 6) #t (off-because "Six cards are enough for one question"))) q) #:action (lambda () (change! (lambda (q) (ask-for (now) q (car k))))))))))
               (row #:grow 1)
               (signal-view kept (lambda (ks) (if (null? ks) (text "") (choice (cons #f (map car ks)) #:name "Kept questions" #:width 220 #:label (lambda (id) (if id (cdr (assoc id ks)) "Kept questions")) #:selected this-kept
                                                                            #:on-change (lambda (id) (define t (and id (store-thing (now) id))) (when t (change! (lambda (_) (thing->question (now) t)))))))))
               (button (signal-map (lambda (k) (if k "Forget This" "Keep This")) this-kept) #:enabled? (signal-map (lambda (a?) (if a? #t (off-because "Nothing is asked yet"))) any?)
                       #:action (lambda () (define k (signal-peek this-kept)) (if k (forget! k) (keep! (signal-peek q) (signal-peek words)))))
               (button "Start Again" #:enabled? any? #:action (lambda () (change! (lambda (_) no-question)))))
          (text "Take a card and fill in what you know: a word, > 100, < today, not Done, empty. Leave the rest blank, and the cards that fit fill it. With a second card you ask about both at once." #:style-class 'secondary #:wrap? #t #:visible? (signal-map not any?))
          (text words #:wrap? #t #:font 'body-strong #:visible? any? #:live 'polite)
          (scroll-area #:grow 3 #:name "Question" #:scroll 'both #:visible? any?
                       (row (keyed-view (signal-map (lambda (q) (map (lambda (w) (cons (wanted-id w) (wanted-sort w))) (question-cards q))) q) #:key values #:orientation 'horizontal #:gap 12 (lambda (k) (question-card (car k))))))
          (row #:gap 8 #:align 'center #:visible? any?
               (icon-button 'chevron-left #:name "Previous answer" #:enabled? many? #:action (lambda () (go! -1)))
               (icon-button 'chevron-right #:name "Next answer" #:enabled? many? #:action (lambda () (go! 1)))
               (text said #:live 'polite #:grow 1 #:foreground (signal-map (lambda (a) (if (found-fault a) 'error 'text)) answers)))
          (column #:grow 2 #:align 'stretch #:visible? (signal-map (lambda (a) (pair? (found-rows a))) answers) table)))
