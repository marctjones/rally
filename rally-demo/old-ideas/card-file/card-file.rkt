#lang racket/base
;; Card File: people, matters, licenses and notes on cards, after HyperCard, Lotus Agenda and the first wikis.
;;
;;   racket rally-demo/old-ideas/card-file/card-file.rkt [file]          without a file it opens a sample of invented cards
;;
;; - A card's name in a note is a link, which both cards know. It keeps its card when that gets another name.
;; - A line written at the foot files itself, under cards and days, and each filing can be asked why it is there.
;; - Every change is a step with its author, and any step can be taken back by itself. What a rule guesses or a helper thinks is proposed
;;   and has no weight before somebody says yes.
;; - Shared, the cards can be read by other programs on this computer, over Gopher (../gopher), until sharing is turned off.
;; - A card has buttons, whose scripts one can read and change: that is what Look Inside shows.
;;
;; The model is in model.rkt and ../base, and knows nothing of this window. It is one immutable value in one signal.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/file racket/list racket/match racket/string racket/runtime-path compiler/find-exe
         (except-in "../../../rally/main.rkt" step-number) (only-in "../../../rally/objects.rkt" command kind need recognizer hint-line) "../../../rally/forms.rkt" "../../../rally/documents.rkt" "../../../rally/door.rkt"
         (only-in "../../../rally/element.rkt" property theme-color) (only-in "../../../rally/draw.rkt" fill-rounded-rect! stroke-rounded-rect!) (only-in "../../../rally/editor.rkt" text-view? text-view-selection) "../../../rally-kit/badge.rkt" "../../../rally-kit/empty-state.rkt"
         "../base/store.rkt" "../base/file.rkt" "days.rkt" "filing.rkt" "script.rkt" "model.rkt" "sample.rkt" "tools.rkt" (except-in "../gopher/protocol.rkt" menu document search info address) "../gopher/cards.rkt")
(provide (contract-out [struct card-file ([window window?] [state signal?] [here signal?] [go! procedure?] [ask-helper! (-> any)] [helping? signal?] [server signal?])]
                       [open-card-file (->* () ((or/c #f path-string?) #:today (-> day/c) #:store (or/c #f store?)) card-file?)]))
(define-runtime-path helper-program "helper.rkt")

;; helping?: a signal of whether the helper is at work; server: a signal of the server that shares the cards, or #f
(struct card-file (window state here go! ask-helper! helping? server))

;; ---- looks ------------------------------------------------------------------------------------------

(define ((ground fill [line #f] #:radius [radius 8]) el g w h)
  (define (color name) (theme-color (property el 'theme) name))
  (when fill (fill-rounded-rect! g (color fill) 0 0 w h radius))
  (when line (stroke-rounded-rect! g (color line) 1 0.5 0.5 (- w 1) (- h 1) radius)))
(define (kind-icon k) (case k [(person) 'person] [(matter) 'folder] [(license) 'tag] [(note) 'document] [(day) 'calendar] [else 'document]))
(define (heading words) (text words #:style-class 'subtitle))
(define (author-badge who) (badge who #:kind (cond [(member who (list "you" rules-author)) 'neutral] [else 'accent])))
(define (ago seconds)
  (define minutes (quotient (max 0 (- (current-seconds) seconds)) 60))
  (cond [(= minutes 0) "now"] [(< minutes 60) (format "~a min" minutes)] [(< minutes 1440) (format "~a h" (quotient minutes 60))] [else (format "~a d" (quotient minutes 1440))]))

;; Who asked for what is being done now: the person, or a client of the door by the name that it gives.
(define (who) (define a (current-author)) (if (author? a) (author-name a) "you"))

;; ---- the window -------------------------------------------------------------------------------------

;; A place is (list 'card id) or (list 'day day): what the middle of the window shows.
(define (open-card-file [path #f] #:today [today today] #:store [given #f])
  (define first-store (or given (sample-store (today))))
  (define state (signal first-store #:equal? eq?))
  (define (now) (signal-peek state))
  (define (first-place s) (define ts (or (for/first ([k (in-list '(matter person license note))] #:when (pair? (store-things s k))) (store-things s k)) '())) (and (pair? ts) (list 'card (thing-id (car ts)))))
  (define here (signal (first-place first-store)))
  (define-values (back forth) (values (signal '()) (signal '())))
  (define said (signal "Write a line below, or click a name with Command or Ctrl held."))
  (define inside? (signal #f))                     ; whether the scripts of the buttons show
  (define asked (signal #f))                       ; the fact whose reason shows
  (define typed (signal ""))
  (define epoch 0)                                 ; typing on one card is one step, until one goes elsewhere or saves
  (define (new-step!) (set! epoch (add1 epoch)))
  (define (say! f . args) (signal-set! said (apply format f args)))

  ;; ---- changing and going about
  (define (there? place s) (match place [(list 'card id) (store-thing s id)] [(list 'day _) #t] [_ #f]))
  ;; The card that goes must not hold the focus: a text that has it raises when it is taken out of the window (rally #715).
  (define (leave-card!) (focus! places window))
  (define (change! f)
    (define s (f (now)))
    (unless (there? (signal-peek here) s) (leave-card!))
    (with-transaction
      (signal-set! state s)
      (unless (there? (signal-peek here) s) (signal-set! here (or (findf (lambda (p) (there? p s)) (signal-peek back)) (first-place s))))))
  (define (go! place #:keep? [keep? #t])
    (unless (equal? place (signal-peek here))
      (new-step!)
      (leave-card!)
      (with-transaction
        (when keep? (signal-update! back (lambda (b) (cons (signal-peek here) b))) (signal-set! forth '()))
        (signal-set! asked #f)
        (signal-set! here place))))
  (define ((step-through! from to))
    (define places (filter (lambda (p) (there? p (now))) (signal-peek from)))
    (when (pair? places)
      (define old (signal-peek here))
      (with-transaction (signal-set! from (cdr places)) (signal-update! to (lambda (l) (cons old l))) (go! (car places) #:keep? #f))))
  (define (show-card! id) (go! (list 'card id)))
  (define (go-next!)
    (define ids (map thing-id (store-things (now) card-kinds)))
    (define rest (match (signal-peek here) [(list 'card id) (or (member id ids) '())] [_ '()]))
    (when (pair? ids) (show-card! (if (and (pair? rest) (pair? (cdr rest))) (cadr rest) (car ids)))))
  (define (write! words)
    (define line (string-trim words))
    (unless (string=? line "")
      (define id #f)
      (change! (lambda (s) (define-values (s* new) (write-line s line (today))) (set! id new) s*))
      (signal-set! typed "")
      (define facts (store-facts (now) #:from id))
      (define open (count (lambda (f) (eq? 'proposed (fact-state f))) facts))
      (if (null? facts)
          (say! "Written. It names no card and no day, so it is under Lines.")
          (say! "Filed under ~a.~a" (string-join (for/list ([f facts]) (object-text (now) (fact-object f))) "; ") (case open [(0) ""] [(1) " One of them is a guess: say yes or no at the right."] [else (format " ~a of them are guesses: say yes or no at the right." open)])))))
  (define (answer! f yes?)
    (when (store-fact (now) (fact-id f))
      (change! (lambda (s) (answer s (fact-id f) yes?)))))

  ;; ---- commands on things: in a name's menu, wherever it shows
  (define card-kind
    (kind 'card (lambda (v) (and (thing? v) (memq (thing-kind v) card-kinds) #t)) #:label card-name #:key thing-id #:find (lambda (id _) (store-thing (now) id))))
  (define commands
    (list (command 'open-card "Go to Card" #:help "Shows a card." #:takes (list (need card-kind "Which card?")) #:press '(meta click) #:run (lambda (t) (show-card! (thing-id t))))
          (command 'write-about "Write a Line about It" #:help "Begins a line with the card's name." #:takes (list (need card-kind "About which card?"))
                   #:run (lambda (t) (signal-update! typed (lambda (s) (string-append s (if (string=? s "") "" " ") (card-name t) " "))) (focus! entry)))
          (command 'delete-card "Delete Card" #:help "Deletes a card with its links. Undo brings all of it back." #:takes (list (need card-kind "Delete which card?"))
                   #:run (lambda (t) (change! (lambda (s) (remove-card s (thing-id t)))) (say! "~a is deleted, with its links. Undo brings all of it back." (card-name t))))))

  ;; ---- the card ----
  (define form #f) (define note #f)
  (define (add! k [name #f])
    (define id #f)
    (new-step!)
    (change! (lambda (s) (define-values (s* new) (add-card s k (or name (format "New ~a" (string-downcase (kind-name k)))))) (set! id new) s*))
    (show-card! id)
    (define field (record-form-control form 'name))
    (unless name (focus! field window) (text-field-select-all! field)))
  (define (selected-words)
    (define-values (a b) (if (and note (text-view? note)) (text-view-selection note) (values 0 0)))
    (if (= a b) #f (let ([w (string-trim (substring (text-area-text note) (min a b) (max a b)))]) (and (<= 2 (string-length w) 60) (not (regexp-match? #rx"\n" w)) w))))
  (define (add-from-selection!)
    (define w (selected-words))
    (if w (begin (add! 'note w) (say! "“~a” is a card now, and a link wherever it was written." w)) (say! "Select a few words in the note first. They become the name of a new card.")))

  ;; The name is taken when the field is left: half a name would be looked for everywhere.
  (define (name-entry)
    (form-entry (lambda (value label report problem)
                  (text-field value #:name label #:on-problem problem #:validate (lambda (s) (and (string=? "" (string-trim s)) "A card needs a name"))
                              #:on-change report #:on-leave (lambda () (change! link-again))))
                'beside))
  (define (card-face id)
    (define t (signal-map (lambda (s) (or (store-thing s id) blank)) state))
    (define blank (store-thing (now) id))
    (define k (thing-kind blank))
    (define (field-of f) (form-field (cdr f) (lambda (t) (thing-field t (car f))) (lambda (t v) (cons (car f) v))
                                     (case (car f)
                                       [(name also) (name-entry)]
                                       [(status) (choice-entry '("" "Open" "Waiting" "Closed") #:label (lambda (v) (if (equal? v "") "None" v)))]
                                       [else (text-entry)])
                                     #:key (car f)))
    ;; the form gives (cons field value): one field changed
    (set! form (record-form (map field-of (if (eq? k 'note) (list (car (kind-fields k))) (kind-fields k))) t #:name "Card"
                            #:on-change (lambda (new) (change! (lambda (s) (set-card s id (car new) (cdr new) #:group (list epoch id (car new))))))))
    ;; the names in the note, as the store has them linked: a word goes to its card also when that is called something else now
    (define linked
      (signal-map (lambda (s) (for*/hash ([f (in-list (store-facts s #:from id #:relation 'mentions))] [t (in-value (fact-target s f))] #:when t [p (in-list (fact-places f))]) (values (passage-words p) t))) state))
    (define finders (signal-map (lambda (h) (if (hash-empty? h) '() (list (recognizer (sort (hash-keys h) string<?) (lambda (w) (hash-ref h w #f)) #:name card-name)))) linked))
    (set! note
          (text-area (signal-map (lambda (t) (thing-field t 'note)) t) #:name "Note" #:lines 'all #:min-height 84 #:recognizers finders
                     #:on-change (lambda (new) (change! (lambda (s) (set-card s id 'note new #:group (list epoch id 'note)))))
                     #:on-undo (lambda (which) (if (eq? which 'undo) (undo!) (redo!)))))
    (column #:gap 14
            (column #:gap 12 #:padding 18 #:backdrop (ground 'surface 'stroke)
                    (row #:gap 8 #:align 'center
                         (icon (kind-icon k) #:size 20)
                         (text (kind-name k) #:style-class 'secondary)
                         (text "" #:grow 1)
                         (checkbox "Private" #:checked? (signal-map (lambda (t) (eq? #t (thing-field t 'private #f))) t) #:tooltip "A private card is left out when the cards are shared, with the lines about it."
                                   #:on-change (lambda (on?) (change! (lambda (s) (set-card s id 'private on?)))))
                         (keyed-view (signal-map (lambda (s) (buttons-on s id)) state) #:key values #:orientation 'horizontal #:gap 6
                                     (lambda (b) (button (thing-text b) #:action (lambda () (press! b id))))))
                    form
                    note
                    (reveal #:open? inside? #:gap 10
                            (keyed-view (signal-map (lambda (s) (map thing-id (buttons-on s id))) state) #:key values #:gap 10 button-inside)
                            (row (button "New Button on This Card" #:action (lambda () (change! (lambda (s) (add-button s id))))))))
            (lines-part (signal-map (lambda (s) (line-rows s (lines-about s id))) state) "No line is about this card yet.")
            (column #:gap 4 #:visible? (signal-map (lambda (s) (pair? (links-of s id))) state)
                    (heading "Goes with")
                    (keyed-view (signal-map (lambda (s) (for/list ([l (in-list (links-of s id))]) (cons l (object-text s (ref (fact-subject (car l))))))) state) #:key values link-row))))
  (define (press! b id)
    (define-values (s message to) (press-button (now) (thing-id b) id (today)))
    (new-step!)
    (change! (lambda (_) s))
    (when message (say! "~a" message))
    (for ([a (in-list to)])
      (match a
        [(list 'card name) (define t (find-card (now) name)) (if t (show-card! (thing-id t)) (say! "There is no card “~a”." name))]
        [(list 'day words) (define d (days-in words (today))) (if (pair? d) (go! (list 'day (second (car d)))) (say! "“~a” is no day." words))]
        [(list 'go 'back) ((step-through! back forth))]
        [(list 'go 'next) (go-next!)])))
  ;; what a button is made of, to be read and changed
  (define (button-inside b)
    (define t (signal-map (lambda (s) (store-thing s b)) state))
    (define (get f) (signal-map (lambda (t) (if t (thing-field t f) "")) t))
    (define (set f) (lambda (v) (change! (lambda (s) (set-card s b f v #:group (list epoch b f))))))
    (column #:gap 6 #:padding 10 #:backdrop (ground 'window 'stroke #:radius 6)
            (row #:gap 8 #:align 'center
                 (icon 'code #:size 16)
                 (text-field (get 'title) #:name "Button" #:width 180 #:on-change (set 'title))
                 (text (signal-map (lambda (on) (if (memq (string->symbol on) card-kinds) (format "On every ~a card" (string-downcase (kind-name (string->symbol on)))) "On this card only")) (get 'on)) #:style-class 'secondary #:grow 1)
                 (icon-button 'delete #:name "Delete button" #:action (lambda () (change! (lambda (s) (store-change s "Delete a button" (lambda (s) (remove-entry s b))))))))
            (text-area (get 'script) #:name "Script" #:lines 'all #:on-change (set 'script) #:recognizers '())
            (text (signal-map (lambda (script) (define p (parse-script script)) (if (problem? p) (format "Line ~a: ~a" (problem-line p) (problem-what p)) "")) (get 'script))
                  #:style-class 'error #:wrap? #t #:visible? (signal-map (lambda (script) (problem? (parse-script script))) (get 'script)))))

  ;; ---- lines ----
  ;; what a row needs, as data, so that a row is made again just when something in it changed: (list fact line others), others the (cons fact its words)
  (define (line-rows s pairs)
    (for/list ([p (in-list pairs)])
      (match-define (cons f line) p)
      (list f line (for/list ([g (in-list (store-facts s #:from (thing-id line)))] #:unless (and f (equal? (fact-id g) (fact-id f)))) (cons g (object-text s (fact-object g)))))))
  (define (lines-part rows none)
    (column #:gap 4
            (heading "Lines")
            (text none #:style-class 'secondary #:visible? (signal-map null? rows))
            (keyed-view rows #:key values #:gap 2 line-row)))
  (define (reason f)
    (row #:gap 8 #:align 'center #:padding 6 #:backdrop (ground 'control #:radius 6)
         (text (fact-why f) #:style-class 'secondary #:wrap? #t #:grow 1) (author-badge (fact-author f))
         (if (eq? 'proposed (fact-state f)) (yes-no f) (button "It doesn't belong here" #:style-class 'subtle #:action (lambda () (answer! f #f))))))
  (define (yes-no f) (row #:gap 6 (button "Yes" #:style-class 'accent #:action (lambda () (answer! f #t))) (button "No" #:action (lambda () (answer! f #f)))))
  (define (go-to-object! o) (if (ref? o) (show-card! (ref-id o)) (go! (list 'day o))))
  (define (line-row r)
    (match-define (list f line others) r)
    (define why? (signal-map (lambda (a) (and f (equal? a (fact-id f)))) asked))
    (column #:gap 2
            (row #:gap 6 #:align 'center
                 (checkbox (thing-text line) #:checked? (thing-field line 'done #f) #:grow 1 #:on-change (lambda (on?) (change! (lambda (s) (set-done s (thing-id line) on?)))))
                 (and f (icon-button 'question-circle #:name "Why is this here?" #:action (lambda () (signal-update! asked (lambda (a) (if (equal? a (fact-id f)) #f (fact-id f))))))))
            (and (pair? others)
                 (wrap-row #:gap 2 (text "" #:width 22)
                           (for/list ([o (in-list others)])
                             (button (string-append (cdr o) (if (eq? 'proposed (fact-state (car o))) " ?" "")) #:style-class 'subtle #:presents (or (fact-target (now) (car o)) (cdr o)) #:action (lambda () (go-to-object! (fact-object (car o))))))))
            (and f (reveal #:open? (if (eq? 'proposed (fact-state f)) #t why?) (reason f)))))
  (define (link-row p)
    (match-define (cons (list f t way) _) p)
    (define why? (signal-map (lambda (a) (equal? a (list (fact-id f) way))) asked))
    (column #:gap 2
            (row #:gap 6 #:align 'center
                 (icon (kind-icon (thing-kind t)) #:size 16)
                 (button (string-append (card-name t) (if (eq? 'proposed (fact-state f)) " ?" "")) #:style-class 'subtle #:presents t #:action (lambda () (show-card! (thing-id t))))
                 (text (cond [(eq? 'see (fact-relation f)) "put together"] [(eq? way 'from) "named in this note"] [else "names this card"]) #:style-class 'secondary #:grow 1)
                 (icon-button 'question-circle #:name (format "Why does ~a go with this?" (card-name t))
                              #:action (lambda () (define me (list (fact-id f) way)) (signal-update! asked (lambda (a) (if (equal? a me) #f me))))))
            (reveal #:open? (if (eq? 'proposed (fact-state f)) #t why?) (reason f))))
  (define (day-face day)
    (column #:gap 14
            (row #:gap 10 #:padding 18 #:align 'center #:backdrop (ground 'surface 'stroke) (icon 'calendar #:size 24) (text (day-text day) #:style-class 'heading))
            (lines-part (signal-map (lambda (s) (line-rows s (lines-when s day))) state) "Nothing is filed under this day.")))
  (define all-lines-face
    (lambda () (lines-part (signal-map (lambda (s) (line-rows s (for/list ([l (in-list (store-things s 'line))]) (cons #f l)))) state) "No line is written yet.")))

  ;; ---- the parts of the window
  (define query (signal ""))
  ;; the tree at the left: groups as (list 'group key words places), and places as (list 'card id words how-many-lines). A group has its
  ;; places in it, so that it is another one when they changed
  (define groups
    (signal-map
     (lambda (s q)
       (define (found name) (has-the-words? q name))
       (define (days) (for/list ([d (in-list (days-used s))] #:when (found (day-text d))) (list 'day d (day-short d) (length (lines-when s d)))))
       (define (cards k) (for/list ([t (in-list (sort (store-things s k) string-ci<? #:key card-name))] #:when (found (string-append (card-name t) " " (thing-field t 'also)))) (list 'card (thing-id t) (card-name t) (length (lines-about s (thing-id t))))))
       (filter (lambda (g) (pair? (fourth g)))
               (append (for/list ([k (in-list card-kinds)]) (list 'group k (kind-names k) (cards k)))
                       (list (list 'group 'day "Days" (days))
                             (list 'group 'line "All" (list (list 'lines 'all "Lines" (length (store-things s 'line)))))))))
     state query))
  (define open-groups (signal (for/hash ([k (in-list (append card-kinds '(day line)))]) (values (list 'group k) #t))))
  (define (place-key x) (take x 2))
  (define places
    (tree groups (lambda (x) (if (eq? 'group (car x)) (fourth x) '()))
          #:name "Cards and days" #:grow 1 #:item-key place-key #:label third
          #:icon (lambda (x) (case (car x) [(group) #f] [(day) 'calendar] [(lines) 'text-bullet-list] [else (define t (store-thing (now) (second x))) (and t (kind-icon (thing-kind t)))]))
          #:detail (lambda (x) (define n (fourth x)) (and (exact-positive-integer? n) (format "~a" n)))
          #:expanded open-groups #:on-expand (lambda (k open?) (signal-update! open-groups (lambda (h) (hash-set h k open?))))
          #:selected here #:on-select (lambda (x) (unless (eq? 'group (car x)) (go! (place-key x))))))
  (define middle
    (signal-view here #:grow 1
                 (lambda (place)
                   (set!-values (form note) (values #f #f))
                   (scroll-area #:grow 1 #:name "Card"
                                (column #:padding 16
                                        (match place
                                          [(list 'card id) (card-face id)]
                                          [(list 'day d) (day-face d)]
                                          [(list 'lines _) (all-lines-face)]
                                          [_ (empty-state "No cards yet" #:icon 'document #:message "Make the first one with New.")]))))))
  (define entry
    (text-field typed #:name "Line" #:grow 1 #:placeholder "Call Dana Tuesday about the Apache notice"
                #:on-change (lambda (s) (signal-set! typed s)) #:on-enter (lambda (_) (write! (signal-peek typed)))))
  ;; where the line would go, while it is written
  (define would (signal-map (lambda (s words) (if (string=? "" (string-trim words)) '() (for/list ([g (in-list (file-words s words (today)))]) (list (object-text s (guess-object g)) (guess-state g) (guess-why g))))) state typed))
  (define foot
    (column #:gap 6 #:padding 12 #:backdrop (ground 'surface #:radius 0)
            (row #:gap 8 #:align 'center (icon 'edit #:size 18) entry (button "Write" #:style-class 'accent #:enabled? (signal-map (lambda (w) (or (pair? (string-split w)) (off-because "Write a line first"))) typed) #:action (lambda () (write! (signal-peek typed)))))
            (row #:gap 6 #:align 'center #:min-height 20
                 (text (signal-map (lambda (w words) (cond [(string=? "" (string-trim words)) "A line files itself under the cards and days that it names."] [(null? w) "It names no card and no day yet."] [else "Goes under"])) would typed) #:style-class 'secondary)
                 (keyed-view would #:key values #:orientation 'horizontal #:gap 6
                             (lambda (g) (badge (string-append (first g) (if (eq? 'proposed (second g)) " ?" "")) #:kind (if (eq? 'proposed (second g)) 'caution 'success) #:tooltip (third g)))))))
  (define waiting (signal-map (lambda (s) (for/list ([f (in-list (proposals s))]) (cons f (fact-sentence s f)))) state))
  (define chosen-step (signal #f))
  (define back-to (computed (lambda () (define id (signal-ref chosen-step)) (define s (signal-ref state)) (if id (store-take-back s id #:author "you") "Choose a step first."))))
  (define side
    (column #:width 310 #:padding 12 #:gap 8
            (row #:gap 8 #:align 'center (heading "To confirm") (badge (signal-map length waiting) #:kind 'accent #:visible? (signal-map pair? waiting)))
            (text "Nothing is waiting. What the rules guess and what a helper proposes shows here." #:style-class 'secondary #:wrap? #t #:visible? (signal-map null? waiting))
            (scroll-area #:grow 1 #:name "To confirm" #:visible? (signal-map pair? waiting)
                         (keyed-view waiting #:gap 8 #:key values
                                     (lambda (p)
                                       (define f (car p))
                                       (column #:gap 6 #:padding 10 #:backdrop (ground 'surface 'stroke #:radius 6)
                                               (text (cdr p) #:wrap? #t)
                                               (text (fact-why f) #:style-class 'secondary #:wrap? #t)
                                               (row #:gap 8 #:align 'center (author-badge (fact-author f)) (text "" #:grow 1) (yes-no f))))))
            (heading "Steps")
            (list-view #:grow 1 #:name "Steps" #:empty "Nothing happened yet" #:row-height 44 #:selected chosen-step #:on-select (lambda (x) (signal-set! chosen-step (step-id x)))
                       #:source (signal-map (lambda (s) (list-source (store-steps s) #:key step-id #:label step-label #:dimmed? (lambda (x) (not (step-standing? s x))))) state)
                       #:row (lambda (x _selected?)
                               (column #:gap 2 #:padding 4
                                       (text (step-label x))
                                       (row #:gap 6 #:align 'center (author-badge (step-author x)) (text (ago (step-time x)) #:style-class 'caption)))))
            (button "Take Back This Step" #:enabled? (signal-map (lambda (b) (if (string? b) (off-because b) #t)) back-to)
                    #:action (lambda () (define s (signal-peek back-to)) (when (store? s) (new-step!) (change! (lambda (_) s)))))))

  ;; ---- the helper: a program of its own, which comes in by a door that is there for it alone, and only while it works
  (define helping? (signal #f))
  (define (read-cards _input _caller)
    (define s (now))
    (hasheq 'cards (for/list ([t (in-list (store-things s card-kinds))])
                     (hasheq 'id (thing-id t) 'kind (symbol->string (thing-kind t)) 'name (card-name t) 'note (thing-field t 'note)
                             'links (remove-duplicates (for*/list ([l (in-list (links-of s (thing-id t)))] #:when (and (eq? 'from (third l)) (eq? 'confirmed (fact-state (car l))))) (thing-id (second l))))))
            'lines (for/list ([t (in-list (store-things s 'line))])
                     (hasheq 'id (thing-id t) 'text (thing-text t) 'done (thing-field t 'done #f)
                             'about (for/list ([f (in-list (store-facts s #:from (thing-id t) #:relation 'about #:states '(confirmed)))]) (ref-id (fact-object f)))))))
  (define (take-suggestion input _caller)
    (define (get k) (hash-ref input k))
    (define r (suggest (now) (get 'from) (string->symbol (get 'relation)) (get 'to) (get 'why) (who)))
    (cond [(string? r) r] [else (change! (lambda (_) r)) "The person will be asked."]))
  (define (ask-helper!)
    (unless (signal-peek helping?)
      (define before (length (proposals (now))))
      (define folder (make-temporary-directory "card-file-~a"))
      (define door (open-door (list window) #:name door-name #:directory folder #:without left-out
                              #:operations (list (door-operation read-cards-tool read-cards) (door-operation suggest-tool take-suggestion))))
      (define finished (signal #f))
      (signal-observe! finished
        (lambda (code)
          (door-close! door)
          (delete-directory/files folder #:must-exist? #f)
          (signal-set! helping? #f)
          (define n (- (length (proposals (now))) before))
          (cond [(not (eqv? 0 code)) (say! "The helper stopped with an error.")]
                [(> n 0) (say! "The helper proposes ~a thing~a. Nothing of it counts before you say yes." n (if (= n 1) "" "s"))]
                [else (say! "The helper found nothing new.")])))
      (signal-set! helping? #t)
      (say! "The helper is reading the cards…")
      (thread (lambda ()
                (define-values (p out in _err) (subprocess #f #f (current-error-port) (find-exe) helper-program (path->string folder)))
                (close-output-port in)
                (subprocess-wait p)
                (close-input-port out)
                (signal-post! finished (subprocess-status p))))
      (void)))

  ;; ---- sharing: other programs on this computer read the cards as they are at that moment, and change nothing
  (define server (signal #f))
  (define shared (now))                            ; the store for the server's threads, which may not read a signal
  (signal-observe! state (lambda (s) (set! shared s)))
  (define (share!)
    (define (answer selector query) ((cards-answer shared) selector query))
    (define old (signal-peek server))
    (cond [old (server-close! old) (signal-set! server #f) (say! "The cards are no longer shared.")]
          [else
           (define new (with-handlers ([exn:fail:network? (lambda (_) (serve answer))]) (serve answer #:port cards-port)))   ; another port where that one is taken
           (signal-set! server new)
           (say! "Any program on this computer can read the cards that are not private, at gopher://127.0.0.1:~a/, and change nothing." (server-port new))]))

  ;; ---- what a person can do in the window
  (define (undo!) (new-step!) (change! store-undo))
  (define (redo!) (new-step!) (change! store-redo))
  (define undo (action 'undo "&Undo" #:icon 'arrow-undo #:keys '((meta #\z)) #:run undo!
                       #:enabled? (signal-map (lambda (s) (if (store-next-undo s) #t (off-because "Nothing was changed yet"))) state)))
  (define redo (action 'redo "&Redo" #:icon 'arrow-redo #:keys '((meta shift #\z)) #:run redo!
                       #:enabled? (signal-map (lambda (s) (if (store-next-redo s) #t (off-because "Nothing was taken back just now"))) state)))
  (define go-back (action 'back "&Back" #:icon 'arrow-left #:keys '((meta #\[)) #:enabled? (signal-map pair? back) #:run (step-through! back forth)))
  (define go-forth (action 'forward "&Forward" #:icon 'arrow-right #:keys '((meta #\])) #:enabled? (signal-map pair? forth) #:run (step-through! forth back)))
  (define next-card (action 'next "&Next Card" #:keys '((meta alt right)) #:run go-next!))
  (define new-cards (for/list ([k (in-list card-kinds)]) (action (string->symbol (format "new-~a" k)) (format "New ~a" (kind-name k)) #:icon (kind-icon k) #:run (lambda () (add! k)))))
  (define from-selection (action 'from-selection "New Card from &Selection" #:icon 'document-add #:keys '((meta shift #\n)) #:run add-from-selection!))
  (define look-inside (action 'look-inside "Look &Inside" #:icon 'code #:keys '((meta alt #\i)) #:checked? inside? #:run (lambda () (signal-update! inside? not))))
  (define helper (action 'helper "Ask the &Helper" #:icon 'chat #:enabled? (signal-map (lambda (h) (if h (off-because "The helper is reading the cards") #t)) helping?) #:run ask-helper!))
  (define share (action 'share "&Share on This Computer" #:icon 'globe #:checked? (signal-map (lambda (s) (and s #t)) server) #:run share!))
  (define write-new (action 'write "&Write a Line" #:keys '((meta #\l)) #:run (lambda () (focus! entry))))
  (define file
    (document state #:new empty-store #:read read-store #:write write-store! #:same? store-same? #:file-name "Cards.json"
              #:show! (lambda (s) (new-step!) (with-transaction (signal-set! state s) (signal-set! back '()) (signal-set! forth '()) (signal-set! here (first-place s))))
              #:on-saved (lambda (_) (new-step!))))
  (define window
    (open-document-window file
      (column #:commands commands
              (toolbar #:name "Cards" go-back go-forth 'separator (submenu "New" (append new-cards (list from-selection))) undo redo 'separator look-inside (button #:action helper) 'separator share)
              (split-pane #:grow 1 #:position 240 #:min 160 #:max 340
                          (column #:padding 8 #:gap 8 (text-field query #:name "Find" #:placeholder "Find a card or a day" #:on-change (lambda (s) (signal-set! query s))) places)
                          (row (column #:grow 1 middle foot) side))
              (row #:padding 6 #:gap 12 (text said #:live 'polite #:grow 1 #:style-class 'secondary) (hint-line #:width 330)))
      #:width 1180 #:height 780))
  (set-menu-bar!
   (menu-bar (bar-menu "&File" (document-menu file))
             (bar-menu "&Edit" undo redo menu-separator (edit-menu #:commands '(cut copy paste select-all)))
             (bar-menu "&Card" new-cards from-selection menu-separator commands menu-separator look-inside)
             (bar-menu "&Go" go-back go-forth next-card menu-separator write-new helper menu-separator share)))
  (when path (document-open! file path))
  (card-file window state here go! ask-helper! helping? server))

(module+ main
  (require racket/cmdline)
  (define path (command-line #:program "card-file" #:args ([file #f]) file))
  (set-app-name! "Card File")
  (void (call-now (lambda () (open-card-file path))))
  (wait-for-windows))
