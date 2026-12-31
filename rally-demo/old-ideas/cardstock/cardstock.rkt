#lang rally
;; Cardstock: a HyperCard for now. You start with an empty card, draw on it, and use it, in one window.
;;
;;   racket rally-demo/old-ideas/cardstock/cardstock.rkt [file]       --sample opens a cut list for a small workshop
;;
;; - Build is a switch. The card in front of you is the same one, and so is what is typed on it.
;; - A button or a card has a script, a few lines that can be read (script.rkt). Whatever it does is one step, which Undo takes back.
;; - The cards are records: the same ones show as a card, a table or a calendar.
;; - The desk takes slips that are no kind of card yet. Lined up, those that are alike can become a table, and slips dropped on it its cards.
;; - A question is a card too: fill in what you know, and the cards that fit fill its blanks (ask-view.rkt).
;; - A script reaches no file and no address before the person has said yes to that one.
;; - An assistant proposes single parts and lines, which show on the card and count only once they are accepted.
;; - A card fits a narrow window and large letters, and is read in the order in which its parts stand.
;; - A stack is one JSON file with every step and its author, so two copies of it can be brought together.
;;
;; The model is in model.rkt, script.rkt and run.rkt, and knows nothing of this window. It is one immutable value, `stack`, which the window keeps with undo and
;; in a file. What can be done to a card, a part or a proposal is a `command`, which is in the menu of that thing wherever it shows.
;; The whole program is in the language for interfaces (docs/LANGUAGE.md).
(require racket/contract/base racket/match racket/runtime-path "../base/run-apart.rkt" (only-in racket/file make-temporary-directory delete-directory/files)
         rally/work (only-in rally/objects hint-line) rally/documents rally/door (only-in rally/door-client door-directory) rally/grid (only-in rally/element root-focused element-root element-absolute-bounds rect-w rect-h)
         (only-in rally/editor text-view?) rally-kit/badge rally-kit/segmented (only-in rally-kit/private/parts ground)
         "../base/things.rkt" "../base/copies.rkt" (only-in "../base/formula.rkt" date->days days->date) "script.rkt" "model.rkt" "piles.rkt" "facts.rkt" "run.rkt" "board.rkt" "desk.rkt" "asking.rkt" "ask-view.rkt" "outside.rkt" "tools.rkt" "sample.rkt"
         (only-in "../card-file/days.rkt" [today today-now] day-text))
(provide (contract-out [struct cardstock ([window window?] [state signal?] [here signal?] [build? signal?] [band signal?] [helping? signal?] [file document?] [go! procedure?] [door signal?] [seen-as signal?])]
                       [open-cardstock (->* () ((or/c #f path-string?) #:stack things? #:show (or/c 'card 'desk 'ask) #:today (-> string?) #:doors path-string?) cardstock?)]))
(define-runtime-path helper-program "helper.rkt")
(define-runtime-path assistant-program "assistant.rkt")
(module started-apart racket/base (require (only-in "helper.rkt") (only-in "assistant.rkt")))   ; never run: it has them compiled with this program

(struct cardstock (window state here build? band helping? file go! door seen-as))
(define (open-cardstock [path #f] #:stack [given #f] #:show [first-seen 'card] #:today [today today-now]
                        #:doors [doors (door-directory)])          ; the folder where an assistant finds the door
  (define opened #f)
  (stack-window path (lambda () (begin0 (or given (new-stack)) (set! given #f))) first-seen today doors #:tell (lambda parts (set! opened (apply cardstock parts))))
  opened)

;; What stands under the toolbar until it is dealt with
(struct says (words))
(struct fails (words part))                         ; part: the id of what the script belongs to, or #f
(struct waits (job answers want))                   ; a script that asks (asks) or wants something outside (wants)
(struct fetches (job))
;; A script to run: on a card, for a part or a sort. again?: whether going to a card runs that card's script
(struct job (card acts label part again?))

(define (called-author a) (define n (if (author? a) (author-name a) "you")) (substring n 0 (min 40 (string-length n))))
(define (ago seconds)
  (define minutes (quotient (max 0 (- (current-seconds) seconds)) 60))
  (cond [(= minutes 0) "now"] [(< minutes 60) (format "~a min" minutes)] [(< minutes 1440) (format "~a h" (quotient minutes 60))] [else (format "~a d" (quotient minutes 1440))]))
(define what-names (hash "field" "Field" "button" "Button" "words" "Words" "line" "Line" "box" "Frame" "oval" "Oval" "ink" "Drawing" "script" "Script"))
(define tools '((#f "Choose") ("field" "Field") ("button" "Button") ("words" "Words") ("line" "Line") ("box" "Frame") ("oval" "Oval") ("ink" "Pencil")))
(define type-words (append '(("text" . "Text") ("long" . "Several lines")) types))
(define (two n) (if (< n 10) (format "0~a" n) (format "~a" n)))

(part (author-badge name) (badge name #:kind (if (equal? name "you") 'neutral 'accent)))
(part (secondary words) (text words #:style-class 'secondary #:wrap? #t))
(part (wrong-text words) (text (or words "") #:style-class 'error #:wrap? #t #:visible? (and words #t)))     ; words, or #f
(define (labelled name control) (column #:gap 4 (text name #:style-class 'secondary) control))
(define (ok-or-off wrong) (if wrong (off-because wrong) #t))

;; ---- the file ---------------------------------------------------------------------------------------

(define (read-stack-file path) (read-work path #:check stack-fault))
(define (read-stack path) (define w (read-stack-file path)) (values (work-value w) (work->steps-data w)))
(define (write-stack v path steps) (write-things! v path steps))

(define (first-card s) (for*/first ([t (in-list (sorts s))] [c (in-list (cards-of s (thing-id t)))]) (thing-id c)))
(define (tray-name s t) (define k (store-thing s (thing-field t 'sort))) (if k (name-of k) "a table"))
(define (tray-of s card) (define t (card-sort s card)) (and t (findf (lambda (r) (equal? (thing-id t) (thing-field r 'sort))) (trays s))))
(define (box-of t) (list (thing-field t 'left) (thing-field t 'top) slip-width (slip-height (thing-field t 'text))))
(define (shown-parts s id) (reading-order (parts-of s id)))
(define (ghosts-on s id) (define t (card-sort s id)) (if t (filter (lambda (p) (and (equal? (thing-id t) (thing-field p 'on)) (not (equal? "script" (part-what p))))) (proposals s)) '()))

;; ---- the window -------------------------------------------------------------------------------------

;; A step can't be taken back when a card or a part would be left without what it belongs to (stack-fault), and a file with such a one is refused
(window (stack-window path first-stack first-seen today doors #:tell tell!) "Cardstock" #:width 1180 #:height 820
        #:files '(("Stacks" ("json"))) #:file-name "Stack.json" #:read read-stack #:write write-stack #:keep-steps? #t #:check stack-fault
        #:on-load another-stack!
        #:on-close (lambda () (when standing-door (door-close! standing-door)))
        #:on-open (lambda ()
                    (cond [path (document-open! this-document path)]
                          [(and here (eq? 'card first-seen)) (opened! here)])
                    (tell! this-window (signal-of this-work) (signal-of here) (signal-of build?) (signal-of band) (signal-of helping?) this-document go! (signal-of standing-door) (signal-of seen-as)))
        #:menus (menu-bar (bar-menu "&File" (document-entries this-document) menu-separator bring-in without-steps)
                          (bar-menu "&Edit" undo redo menu-separator (edit-entries #:commands '(cut copy paste select-all)))
                          (bar-menu "&Card" new-one delete-one menu-separator previous next go-back menu-separator build show-steps)
                          (bar-menu "&Help" say-or-do let-in))
  (kept stack (first-stack))
  (state here (first-card (snapshot stack)))
  (state back '())
  (state build? #f)
  (state tool #f)
  (state chosen #f)                                 ; the part or proposal that is chosen while building
  (state seen-as (snapshot first-seen))
  (state given '())                                 ; the slips that an assistant may read, and no other
  (state asked no-question)                         ; the cards with blanks
  (state lifted '())                                ; what is chosen on the desk: ids
  (state writing #f)                                ; the slip that is being written on
  (state planned #f)                                ; the slips that may become a table, while one looks at that: (cons ids heading)
  (state clashes '())                               ; what two copies both changed waits here until one chooses, and no longer than the stack is open
  (state side 'settings)
  (state band #f)
  (state said "")
  (state typed "")
  (state request "")
  (state helping? #f)
  (state standing-door #f)
  (define allowed (make-hash))                      ; what scripts may do while this stack is open: (cons 'write "a.txt") or (cons 'fetch host)
  (define changed '())                              ; fields that were typed in and not yet left: (cons card field's id)
  (define (new-step!) (set! this-work (work-pause this-work)))       ; typing in one field is one step, until one goes elsewhere or saves
  (define (say! f . args) (set! said (apply format f args)))

  ;; ---- changing and going about
  ;; A text of several lines that has the focus raises when it is taken out of the window (rally #715)
  (define (leave-text!) (when (text-view? (root-focused (window-root this-window))) (focus! (if (and desk-shown (element-root desk-shown)) desk-shown entry) this-window)))
  (define (change! label f #:group [group #f] #:author [author (current-author)])
    (define s (f stack))
    (put! s (lambda () (step label #:group group #:author author (set! stack s)))))
  (define (put! s set-it!)
    (define before stack)
    (define gone? (not (and here (store-thing s here))))
    (when gone? (leave-text!))
    (with-transaction
      (set-it!)
      ;; what is shown of a table that could be made holds only for the words that it was worked out from
      (when (and planned (for/or ([id (in-list (car planned))]) (not (equal? (store-value s id 'text) (store-value before id 'text))))) (set! planned #f))
      (when gone? (set! here (or (findf (lambda (id) (store-thing s id)) back) (first-card s))))
      (unless (and chosen (store-thing s chosen)) (set! chosen #f))))
  ;; Another file, or a new one: nothing that belonged to the last one stays, above all not what was allowed to scripts and assistants
  (define (another-stack!)
    (leave-text!)
    (hash-clear! allowed)
    (set! changed '())
    (set! clashes '()) (set! given '()) (set! asked no-question) (set! lifted '()) (set! writing #f) (set! planned #f)
    (set! back '()) (set! chosen #f) (set! band #f) (set! build? #f) (set! seen-as 'card)
    (set! here (first-card stack))
    (when here (opened! here)))
  (define (go! id #:run? [run? #t] #:keep? [keep? #t])
    (unless (equal? id here)
      (settle!)
      (new-step!)
      (leave-text!)
      (with-transaction
        (when keep? (set! back (cons here (take back (min 50 (length back))))))
        (when (says? band) (set! band #f))
        (set! chosen #f)
        (set! here id))
      (when run? (opened! id))))
  (define (go-to! where #:run? [run? #t])
    (define kind (and here (card-sort stack here)))
    (define ids (if kind (map thing-id (cards-of stack (thing-id kind))) '()))
    (define at (index-of ids here))
    (define (to i) (when (pair? ids) (go! (list-ref ids (modulo i (length ids))) #:run? run?)))
    (case where
      [(next) (to (add1 (or at -1)))] [(previous) (to (sub1 (or at 1)))] [(first) (to 0)] [(last) (to -1)]
      [(back) (define places (filter (lambda (id) (store-thing stack id)) back))
              (when (pair? places) (set! back (cdr places)) (go! (car places) #:run? run? #:keep? #f))]
      [else (when (store-thing stack where) (go! where #:run? run?))]))
  (define (new-card!)
    (define t (or (and here (card-sort stack here)) (first (sorts stack))))
    (settle!)
    (new-card-of! t))
  (define (new-card-of! t)
    (define-values (s id) (add-card stack (thing-id t)))
    (change! (format "New card: ~a" (name-of t)) (lambda (_) s))
    (go! id))

  ;; ---- what can be done to a thing: in its menu wherever it shows, on its keys, and behind the buttons that are here for it
  (define (kind-of name label) (kind name (lambda (v) (and (thing? v) (eq? name (thing-kind v)))) #:label label #:key thing-id #:find (lambda (id _) (store-thing stack id))))
  (define card-kind (kind-of 'card (lambda (c) (card-title stack (thing-id c)))))
  (define part-kind (kind-of 'part called))
  (define proposal-kind (kind-of 'proposal (lambda (p) (proposal-name stack p))))
  (define slip-kind (kind-of 'slip called))
  (define tray-kind (kind-of 'tray (lambda (t) (tray-name stack t))))
  (command (open-card [c card-kind "Go to which card?"]) "Go to Card" #:press '(meta click)
    (settle!) (set! seen-as 'card) (go! (thing-id c)))
  (command (delete-card [c card-kind "Delete which card?"]) "Delete Card"
    (leave-text!)
    (change! (format "Delete the card ~a" (card-title stack (thing-id c))) (lambda (s) (remove-card s (thing-id c)))))
  (command (change-part [p part-kind "Change which part?"]) "Change This Part"
    (show-part! (thing-id p)))
  (command (part-on-all [p part-kind "Put which part on every card?"]) "Put on Every Card" #:enabled? (if (card-sort stack (thing-field p 'on)) #t (off-because "It is on every card of its kind"))
    (set-of! (thing-id p) 'on (thing-id (card-sort stack (thing-field p 'on)))))
  (command (delete-part [p part-kind "Delete which part?"]) "Delete Part"
    (leave-text!)
    (change! (format "Delete ~a" (called p)) (lambda (s) (remove-part s (thing-id p)))))
  ;; Accepted, a proposal is a step of the one who made it: the list of steps says whose idea it was
  (command (accept-proposal [p proposal-kind "Accept which proposal?"]) "Accept" #:enabled? (ok-or-off (proposal-trouble stack p))
    (leave-text!)
    (change! (format "Accepted: ~a" (proposal-name stack p)) #:author (author 'client (thing-field p 'by)) (lambda (s) (accept s (thing-id p)))))
  (command (refuse-proposal [p proposal-kind "Refuse which proposal?"]) "Refuse"
    (leave-text!)
    (change! (format "Refused: ~a" (proposal-name stack p)) (lambda (s) (refuse s (thing-id p)))))
  (define (slip? id) (define t (store-thing stack id)) (and t (eq? 'slip (thing-kind t))))
  (define (these t) (define ids (filter slip? lifted)) (if (member (thing-id t) ids) ids (list (thing-id t))))
  (command (write-slip [t slip-kind "Write on which slip?"]) "Write on Slip"
    (write-on! (thing-id t)))
  (command (read-slips [t slip-kind "Read which slip?"]) "Read What It Says"
           #:enabled? (cond [helping? (off-because "The helper is at work")] [(ormap (lambda (k) (pair? (fields-of stack (thing-id k)))) (sorts stack)) #t] [else (off-because "No kind of card has a field yet")])
    (give-to-read! (these t)))
  (command (table-of [t slip-kind "Make a table of which slips?"]) "Make a Table of These…"
           #:enabled? (if (pair? (cdr (these t))) #t (off-because "Choose more slips first: hold Shift and click them, or drag round them"))
    (plan! (these t)))
  (command (delete-slip [t slip-kind "Delete which slip?"]) "Delete Slip"
    (remove-from-desk! (these t)))
  (command (open-tray [t tray-kind "Open which table?"]) "Open Table"
    (show-table! t))
  (command (put-away [t tray-kind "Take which table off the desk?"]) "Take Table off the Desk"
    (remove-from-desk! (list (thing-id t))))
  (command (back-to-slip [c card-kind "Which card?"]) "Make It a Slip Again" #:enabled? (if (tray-of stack (thing-id c)) #t (off-because "Its table is not on the desk"))
    (define t (tray-of stack (thing-id c)))
    (define-values (w _) (tray-size (tray-face stack t)))
    (loosen! (thing-id c) (+ w 24 (thing-field t 'left)) (thing-field t 'top)))
  (command (card-came-from [c card-kind "Which card?"]) "Where Is This From?" #:enabled? (if (pair? (card-sources stack (thing-id c))) #t (off-because "Nothing on it was read from a slip"))
    (set! band (says (string-join (card-sources stack (thing-id c)) "\n"))))

  ;; ---- the desk: what was thrown on it, and what lies together
  (define desk-shown #f)
  (define (tray-face s t)
    (define fields (reading-order (fields-of s (thing-field t 'sort))))
    (tray-shape (thing-id t) (tray-name s t) (for/list ([f (in-list fields)]) (cons (name-of f) (and (member (part-type f) '("number" "formula")) #t)))
                (for/list ([c (in-list (cards-of s (thing-field t 'sort)))] [i (in-naturals)])
                  (cons (thing-id c) (if (< i 12) (for/list ([f (in-list fields)]) (let-values ([(words _) (shown-text s (thing-id c) f (today))]) words)) (map (lambda (_) "") fields))))
                (thing-field t 'left) (thing-field t 'top)))
  (define (select! ids) (unless (equal? ids lifted) (stop-writing!) (new-step!) (set! lifted ids)))
  (define (stop-writing!)
    (define id writing)
    (when id
      (leave-text!)
      (set! writing #f)
      (define t (store-thing stack id))
      (when (and t (string=? "" (string-trim (thing-field t 'text)))) (change! "Delete an empty slip" (lambda (s) (remove-thing s id))))))
  (define (write-on! id) (stop-writing!) (set! lifted (list id)) (new-step!) (set! writing id))
  (define (throw! t #:left [x #f] #:top [y #f])
    (define-values (s id) (put-slip stack t x y))
    (change! (if (string=? "" t) "New slip" (format "New slip: ~a" (called (thing "new" 'slip (hasheq 'text t))))) (lambda (_) s))
    id)
  (define (throw-lines! t)
    (define lines (filter (lambda (l) (not (string=? "" l))) (map string-trim (string-split (or t "") "\n"))))
    (cond [(null? lines) (say! "There is no text on the clipboard.")]
          [(> (length lines) 200) (say! "That is ~a lines, and 200 at a time are enough for a desk." (length lines))]
          [else (new-step!) (change! (if (null? (cdr lines)) "Paste a slip" (format "Paste ~a slips" (length lines))) (lambda (s) (for/fold ([s s]) ([l (in-list lines)]) (define-values (s* _) (put-slip s l)) s*)))]))
  (define (remove-from-desk! ids)
    (define there (filter values (map (lambda (id) (store-thing stack id)) ids)))
    (when (pair? there)
      (stop-writing!)
      (set! lifted '())
      (change! (match there [(list t) (case (thing-kind t) [(card) (format "Delete the card ~a" (card-title stack (thing-id t)))] [(tray) (format "Take the table ~a off the desk" (tray-name stack t))] [else (format "Delete the slip ~a" (called t))])] [_ (format "Delete ~a things" (length there))])
               (lambda (s) (for/fold ([s s]) ([t (in-list there)]) (if (eq? 'card (thing-kind t)) (remove-card s (thing-id t)) (remove-thing s (thing-id t))))))))
  (define (file! ids tray)
    (define name (tray-name stack (store-thing stack tray)))
    (define why #f)
    (new-step!)
    (change! (if (null? (cdr ids)) (format "Put ~a with ~a" (called (store-thing stack (first ids))) name) (format "Put ~a slips with ~a" (length ids) name))
             (lambda (s) (for/fold ([s s]) ([id (in-list ids)]) (define r (file-slip s id tray)) (cond [(string? r) (set! why r) s] [else r]))))
    (cond [why (set! band (fails why #f))] [(fails? band) (set! band #f)])
    (set! lifted '()))
  (define (loosen! card x y)
    (define r (take-off stack card x y))
    (cond [(string? r) (set! band (fails r #f))]
          [else (leave-text!) (change! (format "Make ~a a slip again" (card-title stack card)) (lambda (_) (car r))) (set! lifted (list (cdr r)))]))
  (define (show-table! t)
    (define cards (cards-of stack (thing-field t 'sort)))
    (cond [(null? cards) (say! "This table has no card yet.")] [else (stop-writing!) (go! (thing-id (first cards)) #:run? #f) (set! seen-as 'table)]))
  (define (plan! ids [heading #f]) (stop-writing!) (with-transaction (set! lifted ids) (set! planned (cons ids heading)) (set! side 'suggestions)))
  ;; As near as it can be to where the slips lay, without covering anything
  (define (settled-tray s id)
    (define t (store-thing s id))
    (define (size-of t) (tray-size (tray-face s t)))
    (define-values (w h) (size-of t))
    (define taken (append (map box-of (slips s)) (for/list ([o (in-list (trays s))] #:unless (equal? id (thing-id o))) (define-values (ow oh) (size-of o)) (list (thing-field o 'left) (thing-field o 'top) ow oh))))
    (define (free? x y) (for/and ([b (in-list taken)]) (match-define (list bx by bw bh) b) (or (<= (+ x w 12) bx) (<= (+ bx bw 12) x) (<= (+ y h 12) by) (<= (+ by bh 12) y))))
    (define-values (x y) (values (thing-field t 'left) (thing-field t 'top)))
    (define places (for*/list ([dy (in-range -720 1440 24)] [dx (in-range -720 1440 24)] #:when (and (>= (+ x dx) 8) (>= (+ y dy) 8) (free? (+ x dx) (+ y dy)))) (cons dx dy)))
    (cond [(or (free? x y) (null? places)) s]
          [else (define to (argmin (lambda (p) (+ (abs (car p)) (abs (cdr p)))) places)) (move-things s (list id) (car to) (cdr to))]))
  (derived sort-here (let ([t (or (and here (card-sort stack here)) (let ([ts (sorts stack)]) (and (pair? ts) (first ts))))]) (and t (thing-id t))))
  (part (slip-field id)
    (define area
      (text-area (thing-field (store-thing stack id) 'text) #:name "Slip" #:grow 1
                 #:on-change (lambda (v) (when (store-thing stack id) (change! "Write on a slip" #:group (list id 'text) (lambda (s) (set-slip s id v)))))
                 #:on-undo by-typing))
    (focus! area this-window)
    area)
  (part (desk-view)
    (derived piles
      (if writing '() (for/list ([p (in-list (notice stack box-of))]) (cons p (pile-shape (append (if (plan-heading p) (list (plan-heading p)) (list)) (plan-ids p)) (format "~a alike: make a table?" (length (plan-ids p))))))))
    (state draft "")
    (define (throw-draft! _) (define t (string-trim draft)) (unless (string=? "" t) (set! draft "") (new-step!) (throw! t)))
    (define table
      (desk #:slips (for/list ([t (in-list (slips stack))]) (slip-shape (thing-id t) (thing-field t 'text) (thing-field t 'left) (thing-field t 'top) (fact-marks stack (thing-id t))))
            #:trays (for/list ([t (in-list (trays stack))]) (tray-face stack t))
            #:piles (map cdr piles) #:selected lifted #:editing writing
            #:thing-of (lambda (id) (and (string? id) (store-thing stack id)))
            #:on-select select!
            #:on-move (lambda (ids dx dy) (change! (if (null? (cdr ids)) (format "Move ~a" (called (store-thing stack (first ids)))) (format "Move ~a slips" (length ids))) #:group (cons 'move ids) (lambda (s) (move-things s ids dx dy))))
            #:on-file file! #:on-take-off loosen!
            #:on-pile (lambda (ids) (define p (findf (lambda (p) (equal? ids (pile-shape-ids (cdr p)))) piles)) (when p (plan! (plan-ids (car p)) (plan-heading (car p)))))
            #:on-new (lambda (x y) (write-on! (throw! "" #:left x #:top y)))
            #:on-open (lambda (id) (define t (store-thing stack id)) (when t (case (thing-kind t) [(slip) (write-on! id)] [(tray) (show-table! t)] [else (open-card t)])))
            #:on-remove remove-from-desk!
            #:on-show (lambda (b)
                        (match-define (list x y w h) b)
                        (define seen (element-absolute-bounds area))
                        (define (toward at long from view) (cond [(< at from) (max 0 (- at 16))] [(> (+ at long) (+ from view)) (+ (- (+ at long) view) 32)] [else from]))
                        (scroll-area-scroll-to! area (toward y h (scroll-area-offset area) (rect-h seen)) (toward x w (scroll-area-offset-x area) (rect-w seen))))
            (let ([id writing]) (if id (slip-field id) (text "")))))
    (define area (scroll-area #:grow 1 #:name "Desk area" #:scroll 'both table))
    (set! desk-shown table)
    (derived kind-here (and sort-here (store-thing stack sort-here)))
    (column #:grow 1
      (row #:padding 8 #:gap 8 #:align 'center
        (text-field draft #:name "New slip" #:grow 1 #:placeholder "Anything, such as: Walnut board, 140 cm, $38. Return throws it on the desk." #:on-enter throw-draft!)
        (button "Paste as Slips" #:tooltip "A slip for each line" #:action (lambda () (request-clipboard-text throw-lines!)))
        (button "Make a Table…" #:enabled? (if (>= (length (filter slip? lifted)) 2) #t (off-because "Choose two slips or more: hold Shift and click them, or drag round them")) #:action (lambda () (plan! (filter slip? lifted))))
        (button (if kind-here (format "Lay Out the ~as" (name-of kind-here)) "Lay Out Cards") #:tooltip "Puts cards of this kind on the desk as a table"
                #:enabled? (cond [(not sort-here) (off-because "There is no kind of card")] [(null? (fields-of stack sort-here)) (off-because "These cards have no field yet")]
                                 [(findf (lambda (t) (equal? sort-here (thing-field t 'sort))) (trays stack)) (off-because "They are on the desk")] [else #t])
                #:action (lambda () (define id sort-here) (change! (format "Lay out the ~as" (name-of (store-thing stack id))) (lambda (s) (define-values (s* tray) (lay-tray s id)) (settled-tray s* tray))))))
      area))
  ;; What some slips would be as a table, to look at and to change before it is made
  (part (plan-view slips-and-heading)
    (define p0 (snapshot (plan-for stack (car slips-and-heading) (cdr slips-and-heading) box-of)))
    (state title (plan-name p0))
    (state names (for/hash ([c (in-list (plan-columns p0))]) (values (col-key c) (col-name c))))
    (define (named p) (struct-copy plan p [name title] [columns (map (lambda (c) (struct-copy col c [name (hash-ref names (col-key c) (col-name c))])) (plan-columns p))]))
    (derived trouble (plan-trouble stack (named p0)))
    (define (sample c) (define vs (remove-duplicates (filter-map (lambda (r) (define v (hash-ref r (col-key c) #f)) (and v (string-replace (if (boolean? v) "yes" (format "~a" v)) "\n" "; "))) (plan-rows p0)))) (string-join (if (> (length vs) 3) (append (take vs 3) '("…")) vs) ", "))
    (column #:gap 10 #:padding 10 #:backdrop (ground #:fill 'surface #:line 'accent #:radius 6)
      (text (format "~a slips as a table" (length (plan-ids p0))) #:font 'body-strong #:wrap? #t)
      (secondary (plan-why p0))
      (labelled "What one of them is" (text-field title #:name "What one of them is"))
      (for/list ([c (in-list (plan-columns p0))])
        (column #:gap 2
          (row #:gap 8 #:align 'center
            (text-field (hash-ref names (col-key c)) #:name (format "Column ~a" (col-name c)) #:grow 1 #:on-change (lambda (t) (set! names (hash-set names (col-key c) t))))
            (text (string-downcase (cdr (assoc (col-type c) type-words))) #:style-class 'secondary #:width 92))
          (secondary (if (eq? 'notes (col-key c)) (format "What fits nowhere else: ~a" (sample c)) (sample c)))))
      (wrong-text trouble)
      (row #:gap 8
        (button "Make the Table" #:style-class 'accent #:enabled? (ok-or-off trouble)
                #:action (lambda ()
                           (define p (named p0))
                           (define new #f)
                           (new-step!)
                           (change! (format "Make a table of ~a slips: ~a" (length (plan-ids p)) (plan-name p)) (lambda (s) (define-values (s* id) (make-table s p)) (set! new id) (settled-tray s* id)))
                           (with-transaction (set! planned #f) (set! lifted (list new)) (set! side 'settings))))
        (button "Leave Them" #:tooltip "It isn't asked again for these"
                #:action (lambda () (change! "Leave slips as they are" (lambda (s) (leave-apart s p0))) (with-transaction (set! planned #f) (set! side 'settings)))))))

  ;; ---- scripts
  (define (run! j [answers '()])
    (if (and (or (waits? band) (fetches? band)) (null? answers))
        (say! "Another script is waiting for you. Answer it first.")
        (match (run-script stack (job-card j) (job-acts j) (today) #:answers answers)
          [(stopped line words) (set! band (fails (format "~a, line ~a: ~a Nothing was changed." (job-label j) line words) (job-part j)))]
          [(? asks? q) (set! band (waits j answers q))]
          [(? wants? w)
           (cond [(and (not (file-path)) (memq (wants-kind w) '(read write))) (set! band (fails "Save the stack first. Its files go beside it." #f))]
                 [(hash-ref allowed (grant w) #f) (obtain! j answers w)]
                 [else (set! band (waits j answers w))])]
          [(done s words go saves)
           (define wrong (for/or ([p (in-list saves)]) (define r (write-text! (folder) (car p) (cdr p))) (and (failure? r) (failure-words r))))
           (new-step!)
           (change! (job-label j) (lambda (_) s))
           (when go (go-to! go #:run? (job-again? j)))
           (set! band (cond [wrong (fails wrong #f)] [(pair? words) (says (string-join words "\n"))] [else #f]))
           (when (pair? saves) (say! "Written: ~a." (string-join (map car saves) ", ")))])))
  (define (grant w) (cons (wants-kind w) (if (eq? 'fetch (wants-kind w)) (address-host (wants-target w)) (wants-target w))))
  (define (file-path) (signal-peek (document-path this-document)))
  (define (folder) (define-values (base _name _dir?) (split-path (path->complete-path (file-path)))) base)
  (define (answer! j answers q a) (set! band #f) (run! j (append answers (list (cons q a)))))
  (define (obtain! j answers w)
    (case (wants-kind w)
      [(write) (answer! j answers w #t)]
      [(read) (got! j answers w (read-text (folder) (wants-target w)))]
      [else
       (define b (fetches j))
       (set! band b)
       (in-background (lambda () (fetch-text (wants-target w))) #:done (lambda (r) (when (eq? b band) (set! band #f) (got! j answers w r))))
       (void)]))
  (define (got! j answers w r) (if (failure? r) (set! band (fails (format "~a: ~a Nothing was changed." (job-label j) (failure-words r)) (job-part j))) (answer! j answers w r)))

  (define (press! p)
    (settle!)
    (define r (read-script (thing-field p 'script) 'button))
    (cond [(trouble? r) (set! band (fails (format "~a, line ~a: ~a" (name-of p) (trouble-line r) (trouble-words r)) (thing-id p)))]
          [else (run! (job here (block-acts (first (script-blocks r))) (format "Button ~a" (name-of p)) (thing-id p) #t))]))
  ;; The blocks of a card's script for one event
  (define (happened! card event field again?)
    (define t (card-sort stack card))
    (define r (if t (read-script (thing-field t 'script) 'card) #f))
    (when (script? r)
      (define acts (append* (for/list ([b (in-list (script-blocks r))] #:when (and (eq? event (block-event b)) (or (not field) (string-ci=? field (block-field b))))) (block-acts b))))
      (when (pair? acts) (run! (job card acts (if field (format "When ~a changes" field) (format "When ~a opens" (card-title stack card))) (thing-id t) again?)))))
  (define (opened! id) (happened! id 'opened #f #f))
  ;; A field was changed for good: it was left, or something was chosen
  (define (settle!)
    (define all changed)
    (set! changed '())
    (for ([p (in-list all)]) (define f (store-thing stack (cdr p))) (when (and f (store-thing stack (car p))) (happened! (car p) 'changed (name-of f) #t))))
  (define (put-in! card f v #:whole? [whole? #f])
    (when (store-thing stack card) (change! (format "Change ~a" (name-of f)) #:group (and (not whole?) (list card (thing-id f))) (lambda (s) (set-value s card f v))))
    (unless (member (cons card (thing-id f)) changed) (set! changed (cons (cons card (thing-id f)) changed)))
    (when whole? (settle!)))
  (define (by-typing which) ((if (eq? which 'undo) undo redo)))

  ;; ---- the card in use ----
  ;; made anew when a part comes, goes or is of another sort; all else is followed by what is there: (list card build? parts ghosts), or #f
  (derived face
    (and here (store-thing stack here)
         (list here build? (if build? '() (map (lambda (p) (list (thing-id p) (part-what p) (part-type p))) (shown-parts stack here))) (if build? '() (map thing-id (ghosts-on stack here))))))
  (define (use-view card parts ghosts)
    (define ids (append (map first parts) ghosts))
    (card-board #:boxes (for/list ([i (in-list ids)]) (part-box (store-thing stack i)))
                #:flows (append (map (lambda (p) (case (second p) [("line" "box" "oval") 'no] [("ink") 'scaled] [else 'yes])) parts) (map (lambda (_) 'yes) ghosts))
      (append (for/list ([p (in-list parts)]) (part-in-use card (first p) (second p) (third p)))
              (for/list ([g (in-list ghosts)]) (define p (snapshot (store-thing stack g))) (ghost-view (name-of p) (thing-field p 'by) p)))))
  (part (part-in-use card id what type)
    (derived p (store-thing stack id))
    (derived name (name-of p))
    (derived value (stored (store-thing stack card) p))
    (derived words (if (string? value) value (format "~a" value)))
    (define (under control) (column #:gap 2 (text name #:style-class 'secondary #:height 18 #:presents p) control))
    (define (put-whole! v) (put-in! card p v #:whole? #t))
    (match what
      ["words" (text name #:wrap? #t #:presents p)]
      ["button" (button name #:align-self 'stretch #:presents p #:action (lambda () (press! p)))]
      ["field"
       (match type
         ["yes-no" (checkbox name #:presents p #:checked? (eq? value #t) #:on-change put-whole!)]
         ["choice" (under (choice (remove-duplicates (append '("") (thing-field p 'choices '()) (if (string? value) (list value) '()))) #:name name #:selected value #:label (lambda (v) (if (equal? v "") "None" v)) #:on-change put-whole!))]
         ["long" (under (text-area words #:name name #:grow 1 #:on-change (lambda (v) (put-in! card p v)) #:on-undo by-typing))]
         ["formula" (under (worked-out card id))]
         [_ (under (text-field words #:name name #:placeholder (if (equal? type "date") "2027-03-15" "") #:validate (lambda (t) (text-trouble p t))
                               #:on-change (lambda (t) (unless (text-trouble p t) (put-in! card p (text->value p t)))) #:on-leave settle!))])]
      [_ (drawing-view what (thing-field (snapshot p) 'ink '()))]))
  (part (worked-out card id)
    (derived out (let-values ([(t wrong?) (shown-text stack card (store-thing stack id) (today))]) (cons t wrong?)))
    (text (if (string=? "" (car out)) "–" (car out)) #:name (format "~a: ~a" (name-of (store-thing stack id)) (car out)) #:foreground (if (cdr out) 'error 'text)))

  ;; ---- the card while it is built ----
  (part (build-view id)
    (design-board #:name "The card, to build on" #:thing-of (lambda (p) (store-thing stack p))
                  #:shapes (append (for/list ([p (in-list (shown-parts stack id))])
                                     (shape (thing-id p) (part-what p) (part-type p) (name-of p) (if (equal? "field" (part-what p)) (let-values ([(t _) (shown-text stack id p (today))]) t) "") (part-box p) (thing-field p 'ink '()) #f))
                                   (for/list ([p (in-list (ghosts-on stack id))]) (shape (thing-id p) (part-what p) (part-type p) (name-of p) "" (part-box p) '() #t)))
                  #:selected chosen #:tool tool
                  #:on-select choose!
                  #:on-place (lambda (p box)
                               (define t (store-thing stack p))
                               (define label (if (equal? (cddr box) (cddr (part-box t))) "Move" "Size"))
                               (change! (format "~a ~a" label (called t)) #:group (list p label) (lambda (s) (place-part s p (first box) (second box) (third box) (fourth box)))))
                  #:on-draw (lambda (what box ink)
                              (match-define (list x y w h) box)
                              (define-values (uw uh) (usual-size what "text"))
                              (define small? (or (not w) (and (member what '("field" "button" "words")) (or (< w 40) (< h 24)))))
                              (define-values (s new)
                                (add-part stack (thing-id (card-sort stack id)) what (if small? (min x (- board-width uw)) x) y (if small? uw w) (if small? (if (equal? what "line") 8 uh) h) #:ink ink))
                              (new-step!)
                              (change! (format "New ~a" (string-downcase (hash-ref what-names what))) (lambda (_) s))
                              (unless (equal? what "ink") (set! tool #f))
                              (choose! new)
                              (when (member what '("field" "button" "words")) (name-it! new)))
                  #:on-remove (lambda (p) (delete-part (store-thing stack p)))
                  #:on-open name-it!))
  (define (choose! p)
    (unless (equal? p chosen) (new-step!))
    (with-transaction (set! chosen p) (set! side (if (and p (eq? 'proposal (thing-kind (store-thing stack p)))) 'suggestions 'settings))))
  ;; The side may be made anew after this, so a name that is to be typed over waits until its field is there.
  (define label-field #f)
  (define label-of #f)
  (define to-name #f)
  (define (type-over! f) (focus! f this-window) (text-field-select-all! f))
  (define (label-made! f id) (set! label-field f) (set! label-of id) ;; the field is still being made, and in no window yet
    (when (and f (equal? id to-name)) (set! to-name #f) (call-soon (lambda () (type-over! f)))))
  (define (name-it! id) (if (and label-field (equal? id label-of)) (type-over! label-field) (set! to-name id)))

  ;; ---- what is chosen, at the side ----
  (part (name-field id label)
    (derived t (store-thing stack id))
    (state draft #f)                                         ; the name is taken when the field is left: every script that uses it is changed then
    (define (take!)
      (define new draft)
      (set! draft #f)
      (when (and new (store-thing stack id) (not (string=? (string-trim new) (name-of t))) (not (name-trouble stack t new)))
        (change! (format "Rename ~a to ~a" (called t) (string-trim new)) (lambda (s) (give-name s id new)))))
    (define field (text-field (or draft (name-of t)) #:name label #:validate (lambda (n) (name-trouble stack t n)) #:on-change (lambda (n) (set! draft n)) #:on-enter (lambda (_) (take!)) #:on-leave take!))
    (label-made! field id)
    field)
  (define setting-names (hasheq 'script "the script" 'type "what it holds" 'choices "the list" 'formula "the formula" 'on "the cards" 'label "the name"))
  (define (set-of! id k v)
    (define t (store-thing stack id))
    (when t (change! (format "Change ~a of ~a" (hash-ref setting-names k) (called t)) #:group (list id k) (lambda (s) (set-part s id k v)))))
  (part (part-settings id what type)
    (derived p (store-thing stack id))
    (define ((set k) v) (set-of! id k v))
    (define named? (and (member (snapshot what) '("field" "button" "words")) #t))
    (unless named? (label-made! #f id))
    (derived kind-here (and here (card-sort stack here)))
    (column #:gap 12
      (text (hash-ref what-names what) #:style-class 'subtitle)
      (when named? (labelled (if (equal? what "words") "Words" "Name") (name-field id "Name")))
      (when (equal? what "field")
        (labelled "What it holds" (choice (map car types) #:name "What it holds" #:label (lambda (t) (cdr (assoc t types))) #:selected (thing-field p 'type "text") #:on-change (set 'type))))
      (when (equal? type "choice")
        (labelled "The list, a line for each" (text-area (string-join (thing-field p 'choices '()) "\n") #:name "The list" #:height 96 #:on-change (lambda (t) ((set 'choices) (string-split t "\n" #:trim? #f))))))
      (when (equal? type "formula") (labelled "Worked out from" (formula-field id)))
      (when (equal? what "button") (script-area id))
      (labelled "Where it is"
                (when kind-here
                  (choice (list (thing-id kind-here) here) #:name "Where it is" #:label (lambda (o) (if (equal? o here) "On this card only" (format "On every ~a" (name-of kind-here)))) #:selected (thing-field p 'on) #:on-change (set 'on))))
      (button "Delete" #:align-self 'start #:action (lambda () (delete-part p)))))
  (part (formula-field id)
    (derived value (thing-field (store-thing stack id) 'formula))
    (column #:gap 4
      (text-field value #:name "Worked out from" #:placeholder "Length * Width" #:on-change (lambda (v) (set-of! id 'formula v)))
      (wrong-text (and (not (string=? "" value)) (formula-trouble stack (store-thing stack id) value)))))
  (part (script-area id)
    (derived t (store-thing stack id))
    (derived wrong (script-trouble stack t))
    (column #:gap 4
      (text (if (eq? 'sort (thing-kind t)) "Script of these cards" "Script, when it is pressed") #:style-class 'secondary)
      (text-area (thing-field t 'script) #:name "Script" #:lines 'all #:min-height 110 #:on-change (lambda (v) (set-of! id 'script v)))
      (text (if wrong (format "Line ~a: ~a" (trouble-line wrong) (trouble-words wrong)) "") #:style-class 'error #:wrap? #t #:live 'polite #:visible? (and wrong #t))))
  (part (stack-settings id)
    (derived wrongs (for/list ([w (in-list (troubles stack))]) (list (thing-id (car w)) (name-of (car w)) (cdr w))))
    (derived reaches (for/list ([r (in-list (stack-reaches stack))]) (format "~a: ~a ~a" (name-of (first r)) (case (second r) [(write) "write the file"] [(read) "read the file"] [else "fetch"]) (third r))))
    (define (new-kind!)
      (define-values (s card) (add-sort stack))
      (change! "New kind of card" (lambda (_) s))
      (go! card)
      (name-it! (thing-id (card-sort stack card))))
    (column #:gap 12
      (text "This kind of card" #:style-class 'subtitle)
      (labelled "Name" (name-field id "Name of this kind of card"))
      (script-area id)
      (row #:gap 8
        (button "New Kind of Card" #:action new-kind!)
        (button "Delete This Kind" #:enabled? (if (null? (cdr (sorts stack))) (off-because "A stack keeps one kind of card") #t)
                #:action (lambda () (leave-text!) (change! (format "Delete the kind ~a and its cards" (name-of (store-thing stack id))) (lambda (s) (remove-sort s id))))))
      (when (pair? wrongs)
        (column #:gap 6
          (text "To put right" #:style-class 'subtitle)
          (each ([w wrongs]) #:key (values w) #:gap 6 (text (list (text-link (second w) (lambda () (show-part! (first w)))) (format ". ~a" (third w))) #:wrap? #t))))
      (when (pair? reaches)
        (column #:gap 6
          (text "What scripts here may ask you for" #:style-class 'subtitle)
          (each ([r reaches]) #:key (values r) #:gap 4 (secondary r))
          (secondary "They get nothing before you say yes.")))
      (secondary "Choose a tool and draw on the card. Click a part to change it.")))
  (define (show-part! id)
    (define t (store-thing stack id))
    (when t
      (leave-text!)
      (set! seen-as 'card)
      (set! build? #t)
      (define on (if (eq? 'sort (thing-kind t)) id (thing-field t 'on)))
      (define card (if (card-sort stack on) on (let ([cs (cards-of stack on)]) (and (pair? cs) (thing-id (first cs))))))
      (unless (or (not card) (equal? on here) (equal? on (let ([k (and here (card-sort stack here))]) (and k (thing-id k))))) (go! card #:run? #f))
      (choose! (if (eq? 'sort (thing-kind t)) #f id))))
  (derived set-here                                           ; what the settings are about; they are made anew when it is another
    (let ([t (and chosen (store-thing stack chosen))] [k (and here (card-sort stack here))])
      (cond [(not build?) #f] [(and t (eq? 'part (thing-kind t))) (list 'part chosen (part-what t) (part-type t))] [k (list 'sort (thing-id k))] [else #f])))
  (part (settings) (match set-here [(list 'part id what type) (part-settings id what type)] [(list 'sort id) (stack-settings id)] [_ #f]))

  ;; ---- what is proposed ----
  (part (suggestion p)
    (define id (snapshot (thing-id p)))
    (define what (snapshot (part-what p)))
    (define type (snapshot (part-type p)))
    (define target (snapshot (and (equal? what "script") (store-thing stack (thing-field p 'on)))))
    (define ((set k) v) (when (store-thing stack id) (change! "Edit a proposal" #:group (list id k) (lambda (s) (set-field s id k v)))))
    (derived trouble (proposal-trouble stack p))
    (column #:gap 8 #:padding 10 #:presents p #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 6)
      (row #:gap 8 #:align 'center (text (cond [target (format "Script for ~a" (name-of target))] [(equal? what "field") (format "New field: ~a" (string-downcase (cdr (assoc type types))))] [else (format "New ~a" (string-downcase (hash-ref what-names what)))]) #:font 'body-strong #:grow 1 #:wrap? #t) (author-badge (thing-field p 'by)))
      (unless target (text-field (thing-field p 'label) #:name "Proposed name" #:on-change (set 'label)))
      (unless (string=? "" (thing-field p 'old "")) (column #:gap 2 (secondary "In place of") (secondary (thing-field p 'old))))
      (when (or target (equal? what "button")) (text-area (thing-field p 'script) #:name "Proposed script" #:lines 'all #:on-change (set 'script)))
      (when (equal? "formula" type) (text-field (thing-field p 'formula) #:name "Proposed formula" #:on-change (set 'formula)))
      (when (equal? "choice" type) (secondary (string-join (thing-field p 'choices '()) ", ")))
      (secondary (thing-field p 'reason))
      (wrong-text trouble)
      (row #:gap 8
        (button "Accept" #:style-class 'accent #:enabled? (ok-or-off trouble) #:action (lambda () (accept-proposal p)))
        (button "Refuse" #:action (lambda () (refuse-proposal p))))))
  (define (value-words v) (cond [(eq? v 'absent) "nothing"] [(hash? v) "as it was changed"] [(boolean? v) (if v "yes" "no")] [(equal? v "") "empty"] [else (format "~a" v)]))
  (define (take-theirs s c)
    (match-define (list id field theirs) (list (clash-id c) (clash-field c) (clash-theirs c)))
    (without-loose (cond [(not field) (if (eq? theirs 'absent) (hash-remove s id) (hash-set s id theirs))]
                         [(not (store-thing s id)) s]
                         [(eq? theirs 'absent) (hash-update s id (lambda (e) (hash-remove e field)))]
                         [else (hash-update s id (lambda (e) (hash-set e field theirs)))])))
  (part (clash-view c)
    (define words (snapshot (clash-words stack (clash-id c) (clash-field c))))
    (define (settled!) (set! clashes (remq c clashes)))
    (column #:gap 8 #:padding 10 #:backdrop (ground #:fill 'surface #:line 'caution #:radius 6)
      (text words #:font 'body-strong #:wrap? #t)
      (when (clash-field c) (text (format "Here: ~a. In the other copy: ~a." (value-words (clash-ours c)) (value-words (clash-theirs c))) #:wrap? #t))
      (row #:gap 8
        (button "Keep This One" #:action settled!)
        (button "Take the Other" #:action (lambda ()
                                            (define after (take-theirs stack c))
                                            (define wrong (stack-fault after))
                                            (cond [wrong (say! "It can't be taken: ~a" wrong)]
                                                  [else (leave-text!) (settled!) (change! (format "Take the other: ~a" words) (lambda (_) after))]))))))
  ;; ---- what slips were read to say: for each slip its facts, one to accept at a time ----
  (derived waiting (proposals stack))
  (derived facts-waiting (waiting-facts stack))
  (part (facts-view slip)
    (column #:gap 10 #:padding 10 #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 6)
      (secondary (let ([t (store-thing stack slip)]) (if t (format "“~a”" (thing-field t 'text)) "")))
      (each ([t (waiting-facts stack slip)]) #:key (thing-id t) #:gap 12 (fact-view t))))
  (part (fact-view t)
    (define id (snapshot (thing-id t)))
    (define f (snapshot (store-thing stack (thing-field t 'on))))
    (define kind-name (snapshot (name-of (store-thing stack (thing-field f 'on)))))
    (derived trouble (fact-trouble stack t))
    (derived note (fact-note stack t))
    (define (done! what #:author [author (current-author)] change) (new-step!) (change! (format "~a: ~a" what (fact-name stack t)) #:author author change))
    (column #:gap 4
      (row #:gap 8 #:align 'center (text (format "~a of ~a" (name-of f) kind-name) #:font 'body-strong #:grow 1) (author-badge (thing-field t 'by)))
      (text-field (thing-field t 'value) #:name (format "Read for ~a" (name-of f)) #:on-change (lambda (v) (when (store-thing stack id) (change! "Edit a fact" #:group (list id 'value) (lambda (s) (set-field s id 'value v))))))
      (if note (text note #:foreground 'caution #:wrap? #t) (secondary (format "From “~a”" (thing-field t 'words))))
      (wrong-text trouble)
      (row #:gap 8
        (button "Accept" #:name (format "Accept ~a" (name-of f)) #:enabled? (ok-or-off trouble)
                #:action (lambda () (done! "Accepted" #:author (author 'client (thing-field t 'by)) (lambda (s) (define r (accept-fact s id)) (if (string? r) s r)))))
        (button "Refuse" #:name (format "Refuse ~a" (name-of f)) #:action (lambda () (done! "Refused" (lambda (s) (refuse-fact s id))))))))
  (part (suggestions)
    (column #:gap 10
      (unless planned (secondary "Say below what you need, such as “add a due date and warn me a week before”. What is proposed waits here. Change it, accept it or refuse it."))
      (let ([l planned]) (and l (plan-view l)))              ; another plan is another view
      (each ([slip (remove-duplicates (map (lambda (t) (thing-field t 'slip)) facts-waiting))]) #:key (values slip) #:gap 10 (facts-view slip))
      (each ([c clashes]) #:key (values c) #:gap 10 (clash-view c))
      (each ([p waiting]) #:key (thing-id p) #:gap 10 (suggestion p))
      (when (and (null? waiting) (null? clashes) (null? facts-waiting) (not planned)) (secondary "Nothing is waiting."))))

  ;; ---- what was done ----
  (state chosen-step #f)
  (derived back-off (if chosen-step (work-take-back-off this-work chosen-step) (off-because "Choose a step first")))
  (part (history)
    (column #:grow 1 #:gap 8
      (list-view #:grow 1 #:name "Steps" #:empty "Nothing happened yet" #:row-height 44 #:selected chosen-step #:on-select (lambda (x) (set! chosen-step (work-step-id x)))
                 #:source (list-source (work-steps this-work) #:key work-step-id #:label work-step-label)
                 #:row (lambda (x _selected?) (column #:gap 2 #:padding 4 (text (work-step-label x)) (row #:gap 6 #:align 'center (author-badge (called-author (work-step-author x))) (text (ago (work-step-time x)) #:style-class 'caption)))))
      (button "Take Back This Step" #:enabled? (or back-off #t)
              #:action (lambda () (define w (work-take-back this-work chosen-step)) (leave-text!) (put! (work-value w) (lambda () (set! this-work w)))))))

  ;; ---- the same cards as a table and as a calendar ----
  (part (table-view sort)
    (derived fields (if (store-thing stack sort) (reading-order (fields-of stack sort)) '()))
    (derived rows (list->vector (cards-of stack sort)))
    (define (card-at r) (thing-id (vector-ref rows r)))
    (define (field-at c) (list-ref fields c))
    (define (type-at c) (part-type (field-at c)))
    (define (edit! range t)
      (for* ([r (in-inclusive-range (grid-range-top range) (min (grid-range-bottom range) (sub1 (vector-length rows))))] [c (in-inclusive-range (grid-range-left range) (min (grid-range-right range) (sub1 (length fields))))])
        (unless (equal? "formula" (type-at c)) (put-in! (card-at r) (field-at c) (text->value (field-at c) t))))
      (settle!) (new-step!))
    (column #:grow 1 #:padding 16 #:gap 8
      (grid-view #:name "Table" #:grow 1
                 #:column-widths (snapshot (for/hash ([f (in-list fields)] [i (in-naturals)]) (values i (case (part-type f) [("long") 300] [("yes-no") 100] [else 140]))))
                 #:source (grid-source #:rows (lambda () (vector-length rows)) #:columns (lambda () (length fields))
                                       #:cell (lambda (r c) (let-values ([(t _) (shown-text stack (card-at r) (field-at c) (today))]) t))
                                       #:column-label (lambda (c) (name-of (field-at c))) #:presents (lambda (r _c) (vector-ref rows r)) #:align (lambda (_r c) (if (member (type-at c) '("number" "formula")) 'end 'start))
                                       #:revision (signal-of (list rows fields stack)))
                 #:choices (lambda (_r c) (case (type-at c) [("yes-no") '("Yes" "No")] [("choice") (thing-field (field-at c) 'choices '())] [else #f]))
                 #:check-edit (lambda (_r c t) (if (equal? "formula" (type-at c)) "This is worked out" (text-trouble (field-at c) t)))
                 #:on-edit (lambda (e) (edit! (cell-edit-range e) (cell-edit-text e)))
                 #:on-clear (lambda (selection) (edit! (grid-selection-range selection) ""))
                 #:on-select (lambda (selection) (define r (grid-selection-row selection)) (when (< r (vector-length rows)) (define id (card-at r)) (unless (equal? id here) (settle!) (set! here id)))))
      (secondary "Each row is a card. What you type here is on the card, and the other way round.")))
  (state month (substring (today) 0 7))
  (define (move-month! by) (define n (+ (* 12 (string->number (substring month 0 4))) (sub1 (string->number (substring month 5 7))) by)) (set! month (format "~a-~a" (quotient n 12) (two (add1 (remainder n 12))))))
  (part (calendar-view sort)
    (derived dates (filter (lambda (f) (equal? "date" (part-type f))) (if (store-thing stack sort) (fields-of stack sort) '())))
    (derived by-day                                          ; a day -> a list of (list card title field)
      (for*/fold ([h (hash)]) ([c (in-list (reverse (cards-of stack sort)))] [f (in-list dates)] #:when (string-prefix? (format "~a" (stored c f)) month))
        (hash-update h (stored c f) (lambda (l) (cons (list (thing-id c) (card-title stack (thing-id c)) (name-of f)) l)) '())))
    (column #:grow 1 #:padding 16 #:gap 10
      (row #:gap 8 #:align 'center
        (icon-button 'chevron-left #:name "Previous month" #:action (lambda () (move-month! -1)))
        (text (match (string-split (day-text (string-append month "-01")) " ") [(list _ _ name year) (format "~a ~a" name year)]) #:style-class 'subtitle #:width 160 #:align 'center #:live 'polite)
        (icon-button 'chevron-right #:name "Next month" #:action (lambda () (move-month! 1))))
      (if (null? dates)
          (secondary "These cards have no field that holds a date. Draw one, or ask for it below.")
          (let ([m month]) (month-view m by-day)))))
  (part (month-view month by-day)
    (define first-day (snapshot (date->days (string-append month "-01"))))
    (define blanks (modulo (+ 3 first-day) 7))               ; 0 is Sunday
    (define n (snapshot (for/last ([i (in-range 28 32)] #:when (string-prefix? (days->date (+ first-day i -1)) month)) i)))
    (define weeks (ceiling (/ (+ blanks n) 7)))
    (grid #:columns (for/list ([_ 7]) (fr 1)) #:rows (cons auto (for/list ([_ weeks]) (fr 1))) #:row-gap 4 #:column-gap 4 #:grow 1
      (for/list ([w '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat")] [i (in-naturals)]) (text w #:style-class 'secondary #:grid-row 0 #:grid-column i))
      (for/list ([i (in-range n)])
        (define day (days->date (+ first-day i)))
        (define today? (equal? day (today)))
        (column #:grid-row (add1 (quotient (+ blanks i) 7)) #:grid-column (remainder (+ blanks i) 7) #:gap 2 #:padding 6 #:clip-children? #t
                #:backdrop (ground #:fill 'surface #:line (if today? 'accent 'stroke) #:radius 4)
          (text (number->string (add1 i)) #:font (if today? 'body-strong 'caption))
          (each ([c (hash-ref by-day day '())]) #:key (values c) #:gap 2
            (button (second c) #:name (format "~a, ~a ~a" (second c) (third c) (day-text day)) #:style-class 'subtle #:font 'caption #:presents (store-thing stack (first c)) #:padding-x 4 #:min-width 0 #:action (lambda () (set! seen-as 'card) (go! (first c)))))))))

  ;; ---- the parts of the window
  (derived table-here (and sort-here (cons sort-here (map (lambda (f) (cons (thing-id f) (part-type f))) (fields-of stack sort-here)))))      ; another set of columns is another table
  (part (middle)
    (case seen-as
      [(table) (let ([t table-here]) (and t (table-view (car t))))]
      [(desk) (desk-view)]
      [(ask) (ask-view stack asked today #:on-keep (lambda (q words) (change! "Keep a question" (lambda (s) (keep-question s words q)))) #:on-forget (lambda (id) (change! "Forget a question" (lambda (s) (remove-thing s id)))))]
      [(calendar) (let ([id sort-here]) (and id (calendar-view id)))]
      [else
       (match face
         [(list id b? parts ghosts)
          (scroll-area #:grow 1 #:name "Card" #:key (list id b?)
            (column #:padding 16 #:gap 12
              (if b? (build-view id) (use-view id parts ghosts))
              (and (not b?) (null? parts) (null? ghosts)
                   (secondary "This card is empty. Turn on Build and draw on it, or say below what you need."))))]
         [_ (column #:padding 24 #:gap 12 (text "No card is left.") (row (button "New Card" #:action new-card!)))])]))
  (define palette
    (reveal #:open? (and build? (eq? seen-as 'card))
      (row #:padding 8 #:gap 8 #:align 'center
        (text "Draw" #:style-class 'secondary)
        (segmented (map first tools) #:name "Tool" #:label (lambda (t) (second (assoc t tools))) #:selected tool #:on-change (lambda (t) (set! tool t)))
        (text (cond [(not tool) "Drag a part to move it, or its corners to size it."] [(equal? tool "ink") "Draw with the pencil. Each stroke is a part."] [else "Press on the card where it goes, or drag its size."]) #:style-class 'secondary #:grow 1))))
  ;; While a card is used, the side shows what is proposed or what was done when one asks for it, and else leaves its room to the card.
  (derived how-many (+ (length waiting) (length facts-waiting)))
  (define side-panel
    (column #:width 330 #:padding 12 #:gap 10 #:visible? (or build? (not (eq? side 'settings)))
      (row #:gap 8 #:align 'center
        (let ([n how-many] [b? build?])                       ; it is made with its choices and their labels
          (segmented (if b? '(settings suggestions steps) '(suggestions steps)) #:name "Side" #:grow 1 #:selected side #:on-change (lambda (v) (leave-text!) (set! side v))
                     #:label (lambda (v) (case v [(settings) "Settings"] [(suggestions) (if (= n 0) "Proposed" (format "Proposed (~a)" n))] [else "Steps"]))))
        (icon-button 'dismiss #:name "Close the side" #:visible? (not build?) #:action (lambda () (leave-text!) (set! side 'settings))))
      (case side
        [(steps) (history)]
        [(suggestions) (scroll-area #:grow 1 #:name "Proposed" (column #:padding 2 (suggestions)))]
        [else (scroll-area #:grow 1 #:name "Settings" (column #:padding 2 (settings)))])))

  ;; ---- what a script says and asks, under the toolbar
  (define (bar kind . parts) (row #:gap 10 #:padding 10 #:align 'center #:live 'polite #:backdrop (ground #:fill 'surface #:line kind #:radius 6) (icon (case kind [(error) 'error-circle] [(caution) 'warning] [else 'info]) #:foreground kind) parts))
  (define (dismiss) (icon-button 'dismiss #:name "Close this" #:action (lambda () (set! band #f))))
  (define (never-mind words) (button words #:action (lambda () (set! band #f) (say! "Nothing was changed."))))
  (define (big words) (text words #:wrap? #t #:grow 1))
  (part (question-bar j answers q)
    (state answer "")
    (define (ok) (answer! j answers q answer))
    (define field (text-field answer #:name (asks-question q) #:width 220 #:on-enter (lambda (_) (ok))))
    (focus! field this-window)
    (bar 'accent (big (asks-question q)) field (button "OK" #:style-class 'accent #:action ok) (never-mind "Cancel")))
  (define (permission-bar j answers w)
    (define target (wants-target w))
    (define fetch? (eq? 'fetch (wants-kind w)))
    (define words
      (case (wants-kind w)
        [(write) (format "~a wants to write the file ~a.~a" (job-label j) (path->string (build-path (folder) target)) (if (file-exists? (build-path (folder) target)) " It takes the place of the one that is there." ""))]
        [(read) (format "~a wants to read the file ~a." (job-label j) (path->string (build-path (folder) target)))]
        [else (format "~a wants to fetch ~a. Whoever runs ~a sees that address, with all that is in it." (job-label j) target (address-host target))]))
    (define ((allow! always?)) (when always? (hash-set! allowed (grant w) #t)) (set! band #f) (obtain! j answers w))
    (bar 'caution (big words) (button "Allow Once" #:action (allow! #f)) (button (if fetch? (format "Allow ~a until I Close" (address-host target)) "Allow This File until I Close") #:action (allow! #t)) (never-mind "No")))
  (part (band-view)
    (match band
      [(says words) (bar 'accent (big words) (dismiss))]
      [(fails words part) (bar 'error (big words) (and part (button "Show the Script" #:action (lambda () (set! band #f) (show-part! part)))) (dismiss))]
      [(waits j answers (? asks? q)) (question-bar j answers q)]
      [(waits j answers (? wants? w)) (permission-bar j answers w)]
      [(fetches j) (bar 'accent (text (format "~a is fetching…" (job-label j)) #:grow 1) (never-mind "Stop"))]
      [_ #f]))

  ;; ---- one line for both: a line of script runs at once, and anything else is asked of the helper
  (derived meant
    (let* ([words (string-trim typed)] [r (read-script words 'button)])
      (cond [(string=? "" words) '(none "Type a line of script, such as: show today. Or say what you need.")]
            [(script? r)
             (define w (and here (card-sort stack here) (script-trouble stack (thing "line" 'part (hasheq 'what "button" 'on here 'script words)))))
             (if w (list 'wrong (trouble-words w)) '(run "Return runs this on the card."))]
            [(regexp-match? #px"^(?i:set|let|if|for each|new|go|show|save|read file|fetch|delete this|stop)\\b" words) (list 'wrong (trouble-words r))]
            [else '(ask "Return asks for this. You will see what is proposed, and nothing changes before you accept it.")])))
  (define (enter!)
    (define words (string-trim typed))
    (case (first meant)
      [(run) (define r (read-script words 'button))
             (settle!)
             (set! typed "")
             (if here (run! (job here (block-acts (first (script-blocks r))) (format "“~a”" words) #f #t)) (say! "There is no card to run this on."))]
      [(ask) (set! request words) (ask-helper!)]
      [else (void)]))
  (define entry (text-field typed #:name "Say or do" #:grow 1 #:placeholder "Add a due date and warn me a week before" #:on-enter (lambda (_) (enter!))))
  (define foot
    (column #:gap 6 #:padding 12 #:backdrop (ground #:fill 'surface #:radius 0)
      (row #:gap 8 #:align 'center entry
        (button (if (eq? 'ask (first meant)) "Ask" "Run") #:style-class 'accent #:action enter!
                #:enabled? (cond [helping? (off-because "The helper is at work")] [(memq (first meant) '(run ask)) #t] [else (off-because (second meant))])))
      (text (second meant) #:foreground (if (eq? 'wrong (first meant)) 'error 'text-2) #:wrap? #t)))

  ;; ---- assistants: programs of their own, which come in by a door and can only read and propose
  (define (read-stack _input _caller) (hash-set* (stack->jsexpr stack request) 'today (today) 'slips (slips->jsexpr stack given)))
  (define (proposed! label s) (change! label (lambda (_) s)) (unless build? (set! side 'suggestions)))
  (define (take-fact input _caller)
    (define slip (hash-ref input 'slip))
    (define r (cond [(not (member slip given)) "The person gave you no such slip to read."] [(>= (length facts-waiting) 200) "Too much is waiting already. The person has to answer first."]
                    [else (propose-fact stack slip (hash-ref input 'field) (hash-ref input 'value) (hash-ref input 'words) #:author (called-author (current-author)))]))
    (cond [(string? r) r] [else (proposed! "Propose a fact" r) "proposed"]))
  (define (give-to-read! ids)
    (stop-writing!)
    (set! given (remove-duplicates (append given ids)))
    (cond [standing-door (say! "Your assistant can read ~a now. Tell it to look at Cardstock's slips." (if (null? (cdr ids)) "this slip" (format "these ~a slips" (length ids))))]
          [else (set! request "") (ask-helper!)]))
  (define most-waiting 40)
  (define ((take-proposal label f) input _caller)
    (define before (map thing-id waiting))
    (define r (if (>= (length waiting) most-waiting) "Too much is waiting already. The person has to answer first." (f stack (lambda (k [none ""]) (hash-ref input k none)) (called-author (current-author)))))
    (cond [(string? r) r] [else (proposed! label r)
                                (define new (findf (lambda (p) (not (member (thing-id p) before))) waiting))
                                (define wrong (and new (proposal-trouble stack new)))
                                (if wrong (format "proposed, but it can't be accepted as things are: ~a" wrong) "proposed")]))
  (define operations
    (list (door-operation read-tool read-stack) (door-operation fact-tool take-fact)
          (door-operation part-tool (take-proposal "Propose a part" (lambda (s get by) (propose-part s (get 'on) (get 'what) (get 'name) (get 'why) #:author by #:type (get 'type "text") #:choices (get 'choices '()) #:formula (get 'formula) #:script (get 'script)))))
          (door-operation script-tool (take-proposal "Propose a script" (lambda (s get by) (propose-script s (get 'on) (get 'old) (get 'new) (get 'why) #:author by))))))
  (define (open-to-assistants directory) (open-door (list this-window) #:name door-name #:directory directory #:operations operations))
  (define (ask-helper!)
    (cond
      [helping? (void)]
      [standing-door (set! typed "") (say! "Your assistant can read this now. Tell it to look at Cardstock.")]
      [else
       (define before how-many)
       (define folder (make-temporary-directory "cardstock-~a"))
       (define door (open-to-assistants folder))
       (define (run) (run-apart helper-program (path->string folder)))
       (define (finished code)
         (door-close! door)
         (delete-directory/files folder #:must-exist? #f)
         (set! helping? #f)
         (define n (- how-many before))
         (cond [(not (eqv? 0 code)) (say! "The helper stopped with an error.")]
               [(> n 0) (set! typed "") (set! side 'suggestions) (say! "~a for you at the right." (if (= n 1) "One proposal waits" (format "~a proposals wait" n)))]
               [else (say! (if (string=? "" request) "The built-in helper found nothing here that it knows. A real assistant can come in with Let an Assistant In." "The built-in helper knows only a few sentences, and not this one. A real assistant can come in with Let an Assistant In."))]))
       (set! helping? #t)
       (say! "The helper is reading the stack…")
       (in-background run #:done finished)
       (void)]))
  (define let-in
    (action 'let-in "&Let an Assistant In" #:icon 'chat #:checked? (and standing-door #t)
            #:run (lambda ()
                    (cond [standing-door (door-close! standing-door) (set! standing-door #f) (say! "No assistant can read this now.")]
                          [else (set! standing-door (open-to-assistants doors))
                                (set! band (says (format "An assistant on this computer can now read this stack, all of it, and propose. It can change nothing. For Claude Code, once: claude mcp add cardstock -- racket ~a" (path->string assistant-program))))]))))

  ;; ---- what a person can do in the window
  (define (step-by-step! f) (leave-text!) (set! changed '()) (define w (f this-work)) (put! (work-value w) (lambda () (set! this-work w))))
  (define undo (action-with (work-undo-action (signal-of this-work) #:move step-by-step!) #:icon 'arrow-undo #:edit 'undo))
  (define redo (action-with (work-redo-action (signal-of this-work) #:move step-by-step!) #:icon 'arrow-redo #:edit 'redo))
  (define (flip!) (settle!) (stop-writing!) (leave-text!) (with-transaction (set! chosen #f) (set! tool #f) (when (null? waiting) (set! side 'settings)) (set! seen-as 'card) (set! build? (not build?))))
  (define (see-as! v) (settle!) (stop-writing!) (leave-text!) (unless (eq? v 'desk) (set! planned #f)) (unless (eq? v 'card) (set! build? #f)) (when (says? band) (set! band #f)) (set! seen-as v))
  (define build (action 'build "&Build" #:icon 'edit #:keys '((meta #\b)) #:checked? build? #:run flip!))
  (define show-steps (action 'steps "&Steps" #:icon 'clock #:checked? (eq? side 'steps) #:run (lambda () (leave-text!) (set! side (if (eq? side 'steps) 'settings 'steps)))))
  (define previous (action 'previous "&Previous Card" #:icon 'chevron-left #:keys '((meta alt left)) #:run (lambda () (go-to! 'previous))))
  (define next (action 'next "&Next Card" #:icon 'chevron-right #:keys '((meta alt right)) #:run (lambda () (go-to! 'next))))
  (define go-back (action 'back "&Back" #:keys '((meta #\[)) #:enabled? (pair? back) #:run (lambda () (go-to! 'back))))
  (define new-one (action 'new-card "New &Card" #:icon 'add #:keys '((meta shift #\n)) #:run new-card!))
  (define delete-one (action 'delete-this-card "&Delete Card" #:enabled? (and here #t) #:run (lambda () (delete-card (store-thing stack here)))))
  (define say-or-do (action 'say "&Say or Do" #:keys '((meta #\l)) #:run (lambda () (focus! entry this-window))))
  (define bring-in
    (action 'bring-in "Bring In Another &Copy…"
            #:run (lambda () (choose-file this-window 'open #:filters '(("Stacks" ("json"))) (lambda (paths) (when paths (bring-in! (first paths))))))))
  (define (bring-in! path)
    (define other (with-handlers ([exn:fail? exn-message]) (read-stack-file path)))
    (cond
      [(string? other) (set! band (fails other #f))]
      [(not (for/or ([id (in-hash-keys (work-value other))]) (hash-has-key? stack id))) (set! band (fails "This is another stack, and no copy of this one." #f))]
      [else
       (settle!) (leave-text!)
       (define-values (s n both) (bring-together this-work other))
       (hash-clear! allowed)                         ; what came in was not here when something was allowed
       (define-values (_base name _dir?) (split-path path))
       (change! (format "Bring in ~a" name) (lambda (_) (without-loose s)))
       (set! clashes both)
       (when (pair? both) (set! side 'suggestions))
       (set! band (says (format "~a in the other copy.~a" (if (= n 1) "One step was new" (format "~a steps were new" n))
                                (if (null? both) "" " Both copies changed the same thing in different ways. What is here stays unless you take the other, at the right."))))]))
  (define without-steps (action 'without-steps "Save a Copy Without History…" #:run (lambda () (document-save-copy! this-document #:content work-forget-steps))))
  (derived where-we-are
    (let ([t (and here (card-sort stack here))])
      (if t (let ([ids (map thing-id (cards-of stack (thing-id t)))]) (format "~a ~a of ~a" (name-of t) (add1 (or (index-of ids here) 0)) (length ids))) "")))
  (derived kinds (map (lambda (t) (cons (thing-id t) (name-of t))) (sorts stack)))
  (column
    (toolbar #:name "Stack" previous next new-one 'separator undo redo 'separator show-steps let-in)
    (row #:padding 8 #:gap 12 #:align 'center
      (segmented '(#f #t) #:name "Use or build" #:label (lambda (b?) (if b? "Build" "Use")) #:selected build? #:on-change (lambda (b?) (unless (eq? b? build?) (flip!))))
      (segmented '(desk card table calendar ask) #:name "Show as" #:label (lambda (v) (string-titlecase (symbol->string v))) #:selected seen-as #:on-change see-as!)
      (when (> (length kinds) 1)
        (choice (map car kinds) #:name "Kind of card" #:label (lambda (id) (cdr (assoc id kinds))) #:selected sort-here
                #:on-change (lambda (id) (define cs (cards-of stack id)) (if (pair? cs) (go! (thing-id (first cs))) (new-card-of! (store-thing stack id))))))
      (text where-we-are #:style-class 'secondary #:grow 1))
    palette
    (row #:grow 1
      (column #:grow 1 (column #:padding 8 #:visible? (and band #t) (band-view)) (middle) foot)
      side-panel)
    (row #:padding 6 #:gap 12 (text said #:live 'polite #:grow 1 #:style-class 'secondary) (hint-line #:width 260))))

(module+ main
  (require racket/cmdline)
  (define sample? #f)
  (define desk? #f)
  (define ask? #f)
  (define path (command-line #:program "cardstock" #:once-each [("--sample") "Open a cut list for a small workshop" (set! sample? #t)] [("--desk") "Open a desk with slips on it" (set! desk? #t)] [("--ask") "Open a shop's customers and repairs, to ask about them" (set! ask? #t)] #:args ([file #f]) file))
  (set-app-name! "Cardstock")
  (void (call-now (lambda () (cond [ask? (open-cardstock path #:stack (sample-shop (today-now)) #:show 'ask)] [desk? (open-cardstock path #:stack (sample-desk) #:show 'desk)] [sample? (open-cardstock path #:stack (sample-stack (today-now)))] [else (open-cardstock path)]))))
  (wait-for-windows))
