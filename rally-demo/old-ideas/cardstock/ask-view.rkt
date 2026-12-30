#lang rally
;; Cards with blanks, on the screen: question cards beside each other, what was found in their blanks, and all answers in a table below.
;; What is asked is state of the program's, so it is there again when one comes back. Nothing here changes a card.
(require racket/match rally/grid (only-in rally-kit/private/parts ground) "../base/things.rkt" "model.rkt" "asking.rkt")
(provide ask-view)

(define most-columns 14)
(define (thing-name s id) (define t (store-thing s id)) (if t (name-of t) ""))
(define (place-name s q place) (define w (findf (lambda (w) (= (car place) (wanted-id w))) (question-cards q))) (if w (format "~a of ~a" (thing-name s (cdr place)) (thing-name s (wanted-sort w))) ""))
(define (without-links-of q place) (struct-copy question q [links (filter (lambda (l) (not (or (equal? place (car l)) (equal? place (cdr l))))) (question-links q))]))
;; The other place that shares a blank with this one, or #f
(define (linked q place) (for/or ([l (in-list (question-links q))]) (cond [(equal? place (car l)) (cdr l)] [(equal? place (cdr l)) (car l)] [else #f])))

;; stack: the cards. asked: a state with the question. today: a procedure. keep! gets a question and its words, forget! the id of a kept one
(part (ask-view stack asked today #:on-keep keep! #:on-forget forget!)
  (state at 0)
  (derived q (still-asked stack asked))
  (define (change! f) (with-transaction (set! asked (f q)) (set! at 0)))
  (derived answers (find-answers stack q (today)))
  (derived rows (list->vector (found-rows answers)))
  (derived n (vector-length rows))
  (derived here (min at (max 0 (sub1 n))))
  (derived shown (and (> n 0) (vector-ref rows here)))         ; the answer that stands in the blanks: a hash of a question card's id to a card's
  (define (go! by) (when (> n 0) (set! at (modulo (+ here by) n))))

  (part (question-card w)
    (define id (snapshot (wanted-id w)))
    (derived sort (wanted-sort w))
    (derived fields (if (store-thing stack sort) (map (lambda (f) (cons (thing-id f) (part-type f))) (reading-order (fields-of stack sort))) '()))
    (column #:width 270 #:gap 10 #:padding 14 #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 8)
      (row #:gap 8 #:align 'center
        (text (thing-name stack sort) #:style-class 'subtitle #:grow 1)
        (icon-button 'dismiss #:name (format "Take away the card ~a" (thing-name stack sort)) #:action (lambda () (change! (lambda (q) (without-card q id))))))
      (each ([f fields]) #:key (values f) #:gap 10 (blank w (car f) (cdr f)))
      (checkbox "There is no such card" #:checked? (wanted-none? w) #:on-change (lambda (v) (change! (lambda (q) (set-none q id v)))))))
  (part (blank w f type)
    (define id (snapshot (wanted-id w)))
    (define place (snapshot (cons id f)))
    (derived field (store-thing stack f))
    (derived name (name-of field))
    (derived given (hash-ref (wanted-given w) f ""))
    (derived filled
      (let ([card (and shown (not (wanted-none? w)) (hash-ref shown id #f))])
        (if (and card (store-thing stack card)) (let-values ([(words _) (shown-text stack card field (today))]) (string-replace words "\n" " ")) "")))
    (derived link (linked q place))
    (derived others (if (equal? type "long") '() (map (lambda (p) (cons p (place-name stack q p))) (places-for stack q place))))
    (state sharing? #f)
    (derived trouble (given-trouble stack field given (today)))
    (column #:gap 3
      (row #:gap 4 #:align 'center
        (text name #:style-class 'secondary #:grow 1)
        (icon-button 'link #:name (format "Share the blank ~a" name) #:tooltip "The same as on another card" #:control-height 20 #:min-width 20 #:padding-x 2
                     #:visible? (pair? others) #:action (lambda () (set! sharing? (not sharing?)))))
      (text-field given #:name name #:placeholder filled #:on-change (lambda (t) (change! (lambda (q) (write-given q id f t)))))
      (when trouble (text trouble #:style-class 'error #:wrap? #t))
      ;; shown where a blank is shared, or is about to be
      (when (and (or link sharing?) (pair? others))
        (choice (cons #f (map car others)) #:name (format "~a is the same as" name) #:font 'caption
                #:label (lambda (p) (if p (format "= ~a" (cdr (or (assoc p others) (cons p "")))) "a blank of its own")) #:selected link
                #:on-change (lambda (p) (change! (lambda (q) (link-place (without-links-of q place) place p))))))))

  ;; ---- all answers ----
  (derived columns                                         ; (list question card's id, field's id, heading); a blank that is shared stands once
    (let* ([cards (filter (lambda (w) (not (wanted-none? w))) (question-cards q))]
           [all (for*/list ([w (in-list cards)] [f (in-list (reading-order (fields-of stack (wanted-sort w))))] #:unless (equal? "long" (part-type f))
                            #:unless (let ([o (linked q (cons (wanted-id w) (thing-id f)))]) (and o (< (car o) (wanted-id w)))))
                  (list (wanted-id w) (thing-id f) (if (null? (cdr cards)) (name-of f) (format "~a: ~a" (thing-name stack (wanted-sort w)) (name-of f)))))])
      (if (> (length all) most-columns) (take all most-columns) all)))
  (define (card-at r c) (hash-ref (vector-ref rows r) (first (list-ref columns c)) #f))
  (define (cell r c)
    (define-values (card field) (values (card-at r c) (store-thing stack (second (list-ref columns c)))))
    (if (and card field (store-thing stack card)) (let-values ([(words _) (shown-text stack card field (today))]) words) ""))
  (define (amounts? c) (define t (store-thing stack (second (list-ref columns c)))) (and t (equal? "number" (part-type t))))
  (define table
    (grid-view #:name "Answers" #:grow 1 #:column-width 150
               #:source (grid-source #:rows (lambda () n) #:columns (lambda () (length columns)) #:cell cell #:column-label (lambda (c) (third (list-ref columns c)))
                                     #:presents (lambda (r c) (store-thing stack (card-at r c)))
                                     #:align (lambda (_r c) (if (amounts? c) 'end 'start))
                                     #:revision (signal-of (list rows columns stack)))
               #:selection (cell-selection here 0)
               #:on-select (lambda (selection) (set! at (grid-selection-row selection)))))
  (derived any? (pair? (question-cards q)))
  (derived many? (> n 1))
  (derived words (question-words stack q))
  (derived kept-ones (map (lambda (t) (cons (thing-id t) (thing-field t 'name))) (kept-questions stack)))
  (derived this-kept (let ([p (findf (lambda (p) (string=? words (cdr p))) kept-ones)]) (and p (car p))))
  (define (ask-kept! id) (define t (and id (store-thing stack id))) (when t (change! (lambda (_) (thing->question stack t)))))
  (column #:grow 1 #:padding 12 #:gap 10
    (row #:gap 8 #:align 'center
      (text "Ask with a card of" #:style-class 'secondary)
      (each ([k (for/list ([t (in-list (sorts stack))] [_ (in-range 6)]) (cons (thing-id t) (name-of t)))]) #:key (car k) #:orientation 'horizontal #:gap 6
        (button (cdr k) #:name (format "Ask with a card of ~a" (cdr k)) #:enabled? (if (< (length (question-cards q)) 6) #t (off-because "Six cards are enough for one question"))
                #:action (lambda () (change! (lambda (q) (ask-for stack q (car k)))))))
      (row #:grow 1)
      (when (pair? kept-ones)
        (choice (cons #f (map car kept-ones)) #:name "Kept questions" #:width 220 #:label (lambda (id) (if id (cdr (assoc id kept-ones)) "Kept questions")) #:selected this-kept #:on-change ask-kept!))
      (button (if this-kept "Forget This" "Keep This") #:enabled? (if any? #t (off-because "Nothing is asked yet"))
              #:action (lambda () (if this-kept (forget! this-kept) (keep! q words))))
      (button "Start Again" #:enabled? any? #:action (lambda () (change! (lambda (_) no-question)))))
    (unless any? (text "Take a card and fill in what you know: a word, > 100, < today, not Done, empty. Leave the rest blank, and the cards that fit fill it. With a second card you ask about both at once." #:style-class 'secondary #:wrap? #t))
    (text words #:wrap? #t #:font 'body-strong #:visible? any? #:live 'polite)
    (scroll-area #:grow 3 #:name "Question" #:scroll 'both #:visible? any?
      (row (each ([w (question-cards q)]) #:key (cons (wanted-id w) (wanted-sort w)) #:orientation 'horizontal #:gap 12 (question-card w))))
    (row #:gap 8 #:align 'center #:visible? any?
      (icon-button 'chevron-left #:name "Previous answer" #:enabled? many? #:action (lambda () (go! -1)))
      (icon-button 'chevron-right #:name "Next answer" #:enabled? many? #:action (lambda () (go! 1)))
      (text (cond [(not any?) ""] [(found-fault answers) => values] [(= n 0) "No card fits."] [(found-more? answers) (format "~a of more than ~a answers" (add1 here) n)] [else (format "~a of ~a" (add1 here) (if (= n 1) "1 answer" (format "~a answers" n)))])
            #:live 'polite #:grow 1 #:foreground (if (found-fault answers) 'error 'text)))
    (column #:grow 2 #:visible? (> n 0) table)))
