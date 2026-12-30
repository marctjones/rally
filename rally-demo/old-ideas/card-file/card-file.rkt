#lang rally
;; Card File: people, matters, licenses and notes on cards, after HyperCard, Lotus Agenda and the first wikis.
;;
;;   racket rally-demo/old-ideas/card-file/card-file.rkt [file]          without a file it opens a sample of invented cards
;;
;; - A card's name in a note is a link, which both cards know. It keeps its card when that gets another name.
;; - A line written at the foot files itself, under cards and days, and each filing can be asked why it is there.
;; - Every change is a step with its author, and any step can be taken back by itself. What a rule guesses or a helper thinks is proposed
;;   and has no weight before somebody says yes.
;; - A card has buttons, whose scripts one can read and change: that is what Look Inside shows.
;;
;; The model is in model.rkt and store.rkt, and knows nothing of this window. It is one immutable value in one state, `cards`. The store has its own steps, since an
;; undo is a step here too and has an author, so the cards are `state` and not `kept`. The whole program is in the language for interfaces (docs/LANGUAGE.md).
(require racket/contract/base racket/match racket/runtime-path compiler/find-exe (only-in racket/file make-temporary-directory delete-directory/files)
         (only-in rally/objects need recognizer hint-line) rally/forms rally/documents rally/door
         (only-in rally/element property theme-color) (only-in rally/draw fill-rounded-rect! stroke-rounded-rect!) (only-in rally/editor text-view? text-view-selection) rally-kit/badge rally-kit/empty-state
         "store.rkt" "file.rkt" "days.rkt" "filing.rkt" "script.rkt" "model.rkt" "sample.rkt" "tools.rkt")
(provide (contract-out [struct card-file ([window window?] [state signal?] [here signal?] [go! procedure?] [ask-helper! (-> any)] [helping? signal?])]
                       [open-card-file (->* () ((or/c #f path-string?) #:today (-> day/c) #:store (or/c #f store?)) card-file?)]))
(define-runtime-path helper-program "helper.rkt")

;; helping?: a signal of whether the helper is at work
(struct card-file (window state here go! ask-helper! helping?))
(define (open-card-file [path #f] #:today [today today] #:store [given #f])
  (define opened #f)
  (cards-window path today given #:tell (lambda parts (set! opened (apply card-file parts))))
  opened)

;; ---- looks ------------------------------------------------------------------------------------------

(define ((ground fill [line #f] #:radius [radius 8]) el g w h)
  (define (color name) (theme-color (property el 'theme) name))
  (when fill (fill-rounded-rect! g (color fill) 0 0 w h radius))
  (when line (stroke-rounded-rect! g (color line) 1 0.5 0.5 (- w 1) (- h 1) radius)))
(define (kind-icon k) (case k [(person) 'person] [(matter) 'folder] [(license) 'tag] [(note) 'document] [(day) 'calendar] [else 'document]))
(define (ago seconds)
  (define minutes (quotient (max 0 (- (current-seconds) seconds)) 60))
  (cond [(= minutes 0) "now"] [(< minutes 60) (format "~a min" minutes)] [(< minutes 1440) (format "~a h" (quotient minutes 60))] [else (format "~a d" (quotient minutes 1440))]))
(part (heading words) (text words #:style-class 'subtitle))
(part (author-badge who) (badge who #:kind (if (member who (list "you" rules-author)) 'neutral 'accent)))

;; Who asked for what is being done now: the person, or a client of the door by the name that it gives.
(define (who) (define a (current-author)) (if (author? a) (author-name a) "you"))
(define (proposed? f) (eq? 'proposed (fact-state f)))
(define (blank? words) (string=? "" (string-trim words)))

;; A place is (list 'card id) or (list 'day day): what the middle of the window shows.
(define (there? place s) (match place [(list 'card id) (store-thing s id)] [(list 'day _) #t] [_ #f]))
(define (first-place s) (define ts (or (for/first ([k (in-list '(matter person license note))] #:when (pair? (store-things s k))) (store-things s k)) '())) (and (pair? ts) (list 'card (thing-id (car ts)))))

;; ---- the window -------------------------------------------------------------------------------------

(window (cards-window path today given #:tell tell!) #:document file #:width 1180 #:height 780
        #:on-open (lambda ()
                    (when path (document-open! file path))
                    (tell! this-window (signal-of cards) (signal-of here) go! ask-helper! (signal-of helping?)))
        #:menus (menu-bar (bar-menu "&File" (document-menu file))
                          (bar-menu "&Edit" undo redo menu-separator (edit-menu #:commands '(cut copy paste select-all)))
                          (bar-menu "&Card" new-cards from-selection menu-separator open-card write-about delete-card menu-separator look-inside)
                          (bar-menu "&Go" go-back go-forth next-card menu-separator write-new helper))
  (state cards #:from (signal (or given (sample-store (today))) #:equal? eq?))
  (state here (first-place (snapshot cards)))
  (state back '())
  (state forth '())
  (state said "Write a line below, or click a name with Command or Ctrl held.")
  (state inside? #f)                               ; whether the scripts of the buttons show
  (state asked #f)                                 ; the fact whose reason shows
  (state typed "")
  (state query "")
  (state chosen-step #f)
  (state helping? #f)
  (define epoch 0)                                 ; typing on one card is one step, until one goes elsewhere or saves
  (define (new-step!) (set! epoch (add1 epoch)))
  (define (say! f . args) (set! said (apply format f args)))

  ;; ---- changing and going about
  ;; The card that goes must not hold the focus: a text that has it raises when it is taken out of the window (rally #715).
  (define (leave-card!) (focus! places this-window))
  (define (change! f)
    (define s (f cards))
    (define stays? (there? here s))
    (unless stays? (leave-card!))
    (with-transaction
      (set! cards s)
      (unless stays? (set! here (or (findf (lambda (p) (there? p s)) back) (first-place s))))))
  (define (go! place #:keep? [keep? #t])
    (unless (equal? place here)
      (new-step!)
      (leave-card!)
      (with-transaction
        (when keep? (set! back (cons here back)) (set! forth '()))
        (set! asked #f)
        (set! here place))))
  (define (go-back!)
    (define places (filter (lambda (p) (there? p cards)) back))
    (when (pair? places) (with-transaction (set! back (cdr places)) (set! forth (cons here forth)) (go! (car places) #:keep? #f))))
  (define (go-forth!)
    (define places (filter (lambda (p) (there? p cards)) forth))
    (when (pair? places) (with-transaction (set! forth (cdr places)) (set! back (cons here back)) (go! (car places) #:keep? #f))))
  (define (show-card! id) (go! (list 'card id)))
  (define (go-next!)
    (define ids (map thing-id (store-things cards card-kinds)))
    (define rest (match here [(list 'card id) (or (member id ids) '())] [_ '()]))
    (when (pair? ids) (show-card! (if (and (pair? rest) (pair? (cdr rest))) (cadr rest) (car ids)))))
  (define (write! words)
    (unless (blank? words)
      (define id #f)
      (change! (lambda (s) (define-values (s* new) (write-line s (string-trim words) (today))) (set! id new) s*))
      (set! typed "")
      (define facts (store-facts cards #:from id))
      (define open (count proposed? facts))
      (if (null? facts)
          (say! "Written. It names no card and no day, so it is under Lines.")
          (say! "Filed under ~a.~a" (string-join (for/list ([f facts]) (object-text cards (fact-object f))) "; ") (case open [(0) ""] [(1) " One of them is a guess: say yes or no at the right."] [else (format " ~a of them are guesses: say yes or no at the right." open)])))))
  (define (answer! f yes?)
    (when (store-fact cards (fact-id f))
      (change! (lambda (s) (answer s (fact-id f) yes?)))))

  ;; ---- commands on things: in a name's menu, wherever it shows
  (define card-kind
    (kind 'card (lambda (v) (and (thing? v) (memq (thing-kind v) card-kinds) #t)) #:label card-name #:key thing-id #:find (lambda (id _) (store-thing cards id))))
  (command (open-card [t card-kind "Which card?"]) "Go to Card" #:help "Shows a card." #:press '(meta click)
    (show-card! (thing-id t)))
  (command (write-about [t card-kind "About which card?"]) "Write a Line about It" #:help "Begins a line with the card's name."
    (set! typed (string-append typed (if (string=? typed "") "" " ") (card-name t) " "))
    (focus! entry))
  (command (delete-card [t card-kind "Delete which card?"]) "Delete Card" #:help "Deletes a card with its links. Undo brings all of it back."
    (change! (lambda (s) (remove-card s (thing-id t))))
    (say! "~a is deleted, with its links. Undo brings all of it back." (card-name t)))

  ;; ---- the card ----
  (define form #f) (define note #f)                ; those of the card that shows
  (define (add! k [name #f])
    (define id #f)
    (new-step!)
    (change! (lambda (s) (define-values (s* new) (add-card s k (or name (format "New ~a" (string-downcase (kind-name k)))))) (set! id new) s*))
    (show-card! id)
    (define field (record-form-control form 'name))
    (unless name (focus! field this-window) (text-field-select-all! field)))
  (define (selected-words)
    (define-values (a b) (if (and note (text-view? note)) (text-view-selection note) (values 0 0)))
    (if (= a b) #f (let ([w (string-trim (substring (text-area-text note) (min a b) (max a b)))]) (and (<= 2 (string-length w) 60) (not (regexp-match? #rx"\n" w)) w))))
  (define (add-from-selection!)
    (define w (selected-words))
    (if w (begin (add! 'note w) (say! "“~a” is a card now, and a link wherever it was written." w)) (say! "Select a few words in the note first. They become the name of a new card.")))

  ;; The name is taken when the field is left: half a name would be looked for everywhere.
  (define (name-entry)
    (form-entry (lambda (value label report problem)
                  (text-field value #:name label #:on-problem problem #:validate (lambda (s) (and (blank? s) "A card needs a name"))
                              #:on-change report #:on-leave (lambda () (change! link-again))))
                'beside))
  (define (field-of f)
    (form-field (cdr f) (lambda (t) (thing-field t (car f))) (lambda (t v) (cons (car f) v))
                (case (car f)
                  [(name also) (name-entry)]
                  [(status) (choice-entry '("" "Open" "Waiting" "Closed") #:label (lambda (v) (if (equal? v "") "None" v)))]
                  [else (text-entry)])
                #:key (car f)))
  (define (card-face id)
    (define blank (snapshot (store-thing cards id)))
    (derived t (or (store-thing cards id) blank))
    (define k (thing-kind blank))
    ;; the form gives (cons field value): one field changed
    (set! form (record-form (map field-of (if (eq? k 'note) (list (car (kind-fields k))) (kind-fields k))) t #:name "Card"
                            #:on-change (lambda (new) (change! (lambda (s) (set-card s id (car new) (cdr new) #:group (list epoch id (car new))))))))
    ;; the names in the note, as the store has them linked: a word goes to its card also when that is called something else now
    (derived linked
      (for*/hash ([f (in-list (store-facts cards #:from id #:relation 'mentions))] [t (in-value (fact-target cards f))] #:when t [p (in-list (fact-places f))]) (values (passage-words p) t)))
    (set! note
          (text-area (thing-field t 'note) #:name "Note" #:lines 'all #:min-height 84
                     #:recognizers (if (hash-empty? linked) '() (let ([h linked]) (list (recognizer (sort (hash-keys h) string<?) (lambda (w) (hash-ref h w #f)) #:name card-name))))
                     #:on-change (lambda (new) (change! (lambda (s) (set-card s id 'note new #:group (list epoch id 'note)))))
                     #:on-undo (lambda (which) (if (eq? which 'undo) (undo!) (redo!)))))
    (column #:gap 14
      (column #:gap 12 #:padding 18 #:backdrop (ground 'surface 'stroke)
        (row #:gap 8 #:align 'center
          (icon (kind-icon k) #:size 20)
          (text (kind-name k) #:style-class 'secondary)
          (text "" #:grow 1)
          (each ([b (buttons-on cards id)]) #:key (thing-id b) #:orientation 'horizontal #:gap 6
            (button (thing-text b) #:action (lambda () (press! b id)))))
        form
        note
        (reveal #:open? inside? #:gap 10
          (each ([b (buttons-on cards id)]) #:key (thing-id b) #:gap 10 (button-inside b))
          (row (button "New Button on This Card" #:action (lambda () (change! (lambda (s) (add-button s id))))))))
      (lines-part (lines-about cards id) "No line is about this card yet.")
      (when (pair? (links-of cards id))
        (column #:gap 4
          (heading "Goes with")
          (each ([l (links-of cards id)]) #:key (link-key l) (link-row l))))))
  (define (press! b id)
    (define-values (s message to) (press-button cards (thing-id b) id (today)))
    (new-step!)
    (change! (lambda (_) s))
    (when message (say! "~a" message))
    (for ([a (in-list to)])
      (match a
        [(list 'card name) (define t (find-card cards name)) (if t (show-card! (thing-id t)) (say! "There is no card “~a”." name))]
        [(list 'day words) (define d (days-in words (today))) (if (pair? d) (go! (list 'day (second (car d)))) (say! "“~a” is no day." words))]
        [(list 'go 'back) (go-back!)]
        [(list 'go 'next) (go-next!)])))
  ;; what a button is made of, to be read and changed
  (part (button-inside b)
    (define (set f) (lambda (v) (change! (lambda (s) (set-card s (thing-id b) f v #:group (list epoch (thing-id b) f))))))
    (derived on (string->symbol (thing-field b 'on)))
    (derived script (parse-script (thing-field b 'script)))
    (column #:gap 6 #:padding 10 #:backdrop (ground 'window 'stroke #:radius 6)
      (row #:gap 8 #:align 'center
        (icon 'code #:size 16)
        (text-field (thing-field b 'title) #:name "Button" #:width 180 #:on-change (set 'title))
        (text (if (memq on card-kinds) (format "On every ~a card" (string-downcase (kind-name on))) "On this card only") #:style-class 'secondary #:grow 1)
        (icon-button 'delete #:name "Delete button" #:action (lambda () (change! (lambda (s) (store-change s "Delete a button" (lambda (s) (remove-entry s (thing-id b)))))))))
      (text-area (thing-field b 'script) #:name "Script" #:lines 'all #:on-change (set 'script) #:recognizers '())
      (when (problem? script) (text (format "Line ~a: ~a" (problem-line script) (problem-what script)) #:style-class 'error #:wrap? #t))))

  ;; ---- lines: each with the fact that puts it there, or #f, as (cons fact line)
  (derived line-facts (for/hash ([g (in-list (group-by fact-subject (store-facts cards)))]) (values (fact-subject (car g)) g)))     ; for all the rows at once
  (define (line-key p) (cons (and (car p) (fact-id (car p))) (thing-id (cdr p))))
  (part (lines-part pairs none)
    (column #:gap 4
      (heading "Lines")
      (when (null? pairs) (text none #:style-class 'secondary))
      (each ([p pairs]) #:key (line-key p) #:gap 2 (line-row p))))
  (define (toggle-reason! which) (set! asked (if (equal? asked which) #f which)))
  (part (yes-no f) (row #:gap 6 (button "Yes" #:style-class 'accent #:action (lambda () (answer! f #t))) (button "No" #:action (lambda () (answer! f #f)))))
  (part (reason f)
    (row #:gap 8 #:align 'center #:padding 6 #:backdrop (ground 'control #:radius 6)
      (text (fact-why f) #:style-class 'secondary #:wrap? #t #:grow 1) (author-badge (fact-author f))
      (if (proposed? f) (yes-no f) (button "It doesn't belong here" #:style-class 'subtle #:action (lambda () (answer! f #f))))))
  (part (line-row p)
    (derived f (car p))
    (derived line (cdr p))
    (derived others (filter (lambda (g) (not (and f (equal? (fact-id g) (fact-id f))))) (hash-ref line-facts (thing-id line) '())))
    (column #:gap 2
      (row #:gap 6 #:align 'center
        (checkbox (thing-text line) #:checked? (thing-field line 'done #f) #:grow 1 #:on-change (lambda (on?) (change! (lambda (s) (set-done s (thing-id line) on?)))))
        (when f (icon-button 'question-circle #:name "Why is this here?" #:action (lambda () (toggle-reason! (fact-id f))))))
      (when (pair? others)
        (wrap-row #:gap 2 (text "" #:width 22)
          (for/list ([o (in-list others)])
            (define words (object-text cards (fact-object o)))
            (button (string-append words (if (proposed? o) " ?" "")) #:style-class 'subtle #:presents (or (fact-target cards o) words) #:action (lambda () (define to (fact-object o)) (if (ref? to) (show-card! (ref-id to)) (go! (list 'day to))))))))
      (when f (reveal #:open? (or (proposed? f) (equal? asked (fact-id f))) (reason f)))))
  ;; l: (list fact card way)
  (define (link-key l) (list (fact-id (first l)) (third l)))
  (part (link-row l)
    (derived f (first l))
    (derived t (second l))
    (column #:gap 2
      (row #:gap 6 #:align 'center
        (icon (kind-icon (thing-kind t)) #:size 16)
        (button (string-append (card-name t) (if (proposed? f) " ?" "")) #:style-class 'subtle #:presents t #:action (lambda () (show-card! (thing-id t))))
        (text (cond [(eq? 'see (fact-relation f)) "put together"] [(eq? (third l) 'from) "named in this note"] [else "names this card"]) #:style-class 'secondary #:grow 1)
        (icon-button 'question-circle #:name (format "Why does ~a go with this?" (card-name t)) #:action (lambda () (toggle-reason! (link-key l)))))
      (reveal #:open? (or (proposed? f) (equal? asked (link-key l))) (reason f))))
  (part (day-face day)
    (column #:gap 14
      (row #:gap 10 #:padding 18 #:align 'center #:backdrop (ground 'surface 'stroke) (icon 'calendar #:size 24) (text (day-text day) #:style-class 'heading))
      (lines-part (lines-when cards day) "Nothing is filed under this day.")))

  ;; ---- the parts of the window
  ;; the tree at the left: groups as (list 'group key words places), and places as (list 'card id words how-many-lines). A group has its
  ;; places in it, so that it is another one when they changed
  (derived groups
    (let ()
      (define s cards)
      (define (found name) (has-the-words? query name))
      (define (days) (for/list ([d (in-list (days-used s))] #:when (found (day-text d))) (list 'day d (day-short d) (length (lines-when s d)))))
      (define (cards-of k) (for/list ([t (in-list (sort (store-things s k) string-ci<? #:key card-name))] #:when (found (string-append (card-name t) " " (thing-field t 'also)))) (list 'card (thing-id t) (card-name t) (length (lines-about s (thing-id t))))))
      (filter (lambda (g) (pair? (fourth g)))
              (append (for/list ([k (in-list card-kinds)]) (list 'group k (kind-names k) (cards-of k)))
                      (list (list 'group 'day "Days" (days))
                            (list 'group 'line "All" (list (list 'lines 'all "Lines" (length (store-things s 'line))))))))))
  (state open-groups (for/hash ([k (in-list (append card-kinds '(day line)))]) (values (list 'group k) #t)))
  (define (place-key x) (take x 2))
  (define places
    (tree groups (lambda (x) (if (eq? 'group (car x)) (fourth x) '()))
          #:name "Cards and days" #:grow 1 #:item-key place-key #:label third
          #:icon (lambda (x) (case (car x) [(group) #f] [(day) 'calendar] [(lines) 'text-bullet-list] [else (define t (store-thing cards (second x))) (and t (kind-icon (thing-kind t)))]))
          #:detail (lambda (x) (define n (fourth x)) (and (exact-positive-integer? n) (format "~a" n)))
          #:expanded open-groups #:on-expand (lambda (k open?) (set! open-groups (hash-set open-groups k open?)))
          #:selected here #:on-select (lambda (x) (unless (eq? 'group (car x)) (go! (place-key x))))))
  (define (face place)
    (set!-values (form note) (values #f #f))
    (scroll-area #:grow 1 #:name "Card" #:key place        ; another card starts at its top
      (column #:padding 16
        (match place
          [(list 'card id) (card-face id)]
          [(list 'day d) (day-face d)]
          [(list 'lines _) (lines-part (for/list ([l (in-list (store-things cards 'line))]) (cons #f l)) "No line is written yet.")]
          [_ (empty-state "No cards yet" #:icon 'document #:message "Make the first one with New.")]))))
  (define entry
    (text-field typed #:name "Line" #:grow 1 #:placeholder "Call Dana Tuesday about the Apache notice" #:on-enter (lambda (_) (write! typed))))
  ;; where the line would go, while it is written
  (derived would (if (blank? typed) '() (for/list ([g (in-list (file-words cards typed (today)))]) (list (object-text cards (guess-object g)) (eq? 'proposed (guess-state g)) (guess-why g)))))
  (define foot
    (column #:gap 6 #:padding 12 #:backdrop (ground 'surface #:radius 0)
      (row #:gap 8 #:align 'center (icon 'edit #:size 18) entry (button "Write" #:style-class 'accent #:enabled? (if (blank? typed) (off-because "Write a line first") #t) #:action (lambda () (write! typed))))
      (row #:gap 6 #:align 'center #:min-height 20
        (text (cond [(blank? typed) "A line files itself under the cards and days that it names."] [(null? would) "It names no card and no day yet."] [else "Goes under"]) #:style-class 'secondary)
        (each ([g would]) #:key g #:orientation 'horizontal #:gap 6
          (badge (string-append (first g) (if (second g) " ?" "")) #:kind (if (second g) 'caution 'success) #:tooltip (third g))))))
  (derived waiting (proposals cards))
  (derived back-to (if chosen-step (store-take-back cards chosen-step #:author "you") "Choose a step first."))
  (define side
    (column #:width 310 #:padding 12 #:gap 8
      (row #:gap 8 #:align 'center (heading "To confirm") (when (pair? waiting) (badge (length waiting) #:kind 'accent)))
      (if (null? waiting)
          (text "Nothing is waiting. What the rules guess and what a helper proposes shows here." #:style-class 'secondary #:wrap? #t)
          (scroll-area #:grow 1 #:name "To confirm"
            (each ([f waiting]) #:key (fact-id f) #:gap 8
              (column #:gap 6 #:padding 10 #:backdrop (ground 'surface 'stroke #:radius 6)
                (text (fact-sentence cards f) #:wrap? #t)
                (text (fact-why f) #:style-class 'secondary #:wrap? #t)
                (row #:gap 8 #:align 'center (author-badge (fact-author f)) (text "" #:grow 1) (yes-no f))))))
      (heading "Steps")
      (list-view #:grow 1 #:name "Steps" #:empty "Nothing happened yet" #:row-height 44 #:selected chosen-step #:on-select (lambda (x) (set! chosen-step (step-id x)))
                 #:source (let ([s cards]) (list-source (store-steps s) #:key step-id #:label step-label #:dimmed? (lambda (x) (not (step-standing? s x)))))
                 #:row (lambda (x _selected?)
                         (column #:gap 2 #:padding 4
                           (text (step-label x))
                           (row #:gap 6 #:align 'center (author-badge (step-author x)) (text (ago (step-time x)) #:style-class 'caption)))))
      (button "Take Back This Step" #:enabled? (if (string? back-to) (off-because back-to) #t)
              #:action (lambda () (define s back-to) (when (store? s) (new-step!) (change! (lambda (_) s)))))))

  ;; ---- the helper: a program of its own, which comes in by a door that is there for it alone, and only while it works
  (define (read-cards _input _caller)
    (define s cards)
    (hasheq 'cards (for/list ([t (in-list (store-things s card-kinds))])
                     (hasheq 'id (thing-id t) 'kind (symbol->string (thing-kind t)) 'name (card-name t) 'note (thing-field t 'note)
                             'links (remove-duplicates (for*/list ([l (in-list (links-of s (thing-id t)))] #:when (and (eq? 'from (third l)) (eq? 'confirmed (fact-state (car l))))) (thing-id (second l))))))
            'lines (for/list ([t (in-list (store-things s 'line))])
                     (hasheq 'id (thing-id t) 'text (thing-text t) 'done (thing-field t 'done #f)
                             'about (for/list ([f (in-list (store-facts s #:from (thing-id t) #:relation 'about #:states '(confirmed)))]) (ref-id (fact-object f)))))))
  (define (take-suggestion input _caller)
    (define (get k) (hash-ref input k))
    (define r (suggest cards (get 'from) (string->symbol (get 'relation)) (get 'to) (get 'why) (who)))
    (cond [(string? r) r] [else (change! (lambda (_) r)) "The person will be asked."]))
  (define (ask-helper!)
    (unless helping?
      (define before (length waiting))
      (define folder (make-temporary-directory "card-file-~a"))
      (define door (open-door (list this-window) #:name door-name #:directory folder #:without left-out
                              #:operations (list (door-operation read-cards-tool read-cards) (door-operation suggest-tool take-suggestion))))
      (define (run)
        (define-values (p out in _err) (subprocess #f #f (current-error-port) (find-exe) helper-program (path->string folder)))
        (close-output-port in)
        (subprocess-wait p)
        (close-input-port out)
        (subprocess-status p))
      (define (finished code)
        (door-close! door)
        (delete-directory/files folder #:must-exist? #f)
        (set! helping? #f)
        (define n (- (length waiting) before))
        (cond [(not (eqv? 0 code)) (say! "The helper stopped with an error.")]
              [(> n 0) (say! "The helper proposes ~a thing~a. Nothing of it counts before you say yes." n (if (= n 1) "" "s"))]
              [else (say! "The helper found nothing new.")]))
      (set! helping? #t)
      (say! "The helper is reading the cards…")
      (in-background run #:done finished)
      (void)))

  ;; ---- what a person can do in the window
  (define (undo!) (new-step!) (change! store-undo))
  (define (redo!) (new-step!) (change! store-redo))
  (define undo (action 'undo "&Undo" #:icon 'arrow-undo #:keys '((meta #\z)) #:run undo! #:enabled? (if (store-next-undo cards) #t (off-because "Nothing was changed yet"))))
  (define redo (action 'redo "&Redo" #:icon 'arrow-redo #:keys '((meta shift #\z)) #:run redo! #:enabled? (if (store-next-redo cards) #t (off-because "Nothing was taken back just now"))))
  (define go-back (action 'back "&Back" #:icon 'arrow-left #:keys '((meta #\[)) #:enabled? (pair? back) #:run go-back!))
  (define go-forth (action 'forward "&Forward" #:icon 'arrow-right #:keys '((meta #\])) #:enabled? (pair? forth) #:run go-forth!))
  (define next-card (action 'next "&Next Card" #:keys '((meta alt right)) #:run go-next!))
  (define new-cards (for/list ([k (in-list card-kinds)]) (action (string->symbol (format "new-~a" k)) (format "New ~a" (kind-name k)) #:icon (kind-icon k) #:run (lambda () (add! k)))))
  (define from-selection (action 'from-selection "New Card from &Selection" #:icon 'document-add #:keys '((meta shift #\n)) #:run add-from-selection!))
  (define look-inside (action 'look-inside "Look &Inside" #:icon 'code #:keys '((meta alt #\i)) #:checked? inside? #:run (lambda () (set! inside? (not inside?)))))
  (define helper (action 'helper "Ask the &Helper" #:icon 'chat #:enabled? (if helping? (off-because "The helper is reading the cards") #t) #:run ask-helper!))
  (define write-new (action 'write "&Write a Line" #:keys '((meta #\l)) #:run (lambda () (focus! entry))))
  (define file
    (document (signal-of cards) #:new empty-store #:read read-store #:write write-store! #:same? store-same? #:file-name "Cards.json"
              #:show! (lambda (s) (new-step!) (with-transaction (set! cards s) (set! back '()) (set! forth '()) (set! here (first-place s))))
              #:on-saved (lambda (_) (new-step!))))
  (column
    (toolbar #:name "Cards" go-back go-forth 'separator (submenu "New" (append new-cards (list from-selection))) undo redo 'separator look-inside (button #:action helper))
    (split-pane #:grow 1 #:position 240 #:min 160 #:max 340
      (column #:padding 8 #:gap 8 (text-field query #:name "Find" #:placeholder "Find a card or a day") places)
      (row (column #:grow 1 (face here) foot) side))
    (row #:padding 6 #:gap 12 (text said #:live 'polite #:grow 1 #:style-class 'secondary) (hint-line #:width 330))))

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "card-file" #:args ([file #f]) file))
  (set-app-name! "Card File")
  (void (call-now (lambda () (open-card-file path))))
  (wait-for-windows))
