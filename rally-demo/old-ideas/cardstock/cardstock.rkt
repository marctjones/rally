#lang racket/base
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
;; The model is in model.rkt, script.rkt and run.rkt, and knows nothing of this window. It is one immutable value, and Rally's `work` keeps the
;; steps that led to it. What can be done to a card, a part or a proposal is a `command`, which is in the menu of that thing wherever it shows.
(module configure-runtime racket/base (require "../../../rally/startup.rkt"))   ; before the rest is read
(require racket/contract/base racket/file racket/list racket/match racket/runtime-path racket/string compiler/find-exe
         "../../../rally/main.rkt" "../../../rally/work.rkt" (only-in "../../../rally/objects.rkt" command command-run-on kind need hint-line) "../../../rally/documents.rkt" "../../../rally/door.rkt" (only-in "../../../rally/door-client.rkt" door-directory) "../../../rally/grid.rkt" (only-in "../../../rally/element.rkt" root-focused element-root element-absolute-bounds rect-w rect-h)
         (only-in "../../../rally/editor.rkt" text-view?) "../../../rally-kit/badge.rkt" "../../../rally-kit/segmented.rkt" (only-in "../../../rally-kit/private/parts.rkt" ground)
         "../base/things.rkt" "../base/copies.rkt" (only-in "../base/formula.rkt" date->days days->date) "script.rkt" "model.rkt" "piles.rkt" "facts.rkt" "run.rkt" "board.rkt" "desk.rkt" "asking.rkt" "ask-view.rkt" "outside.rkt" "tools.rkt" "sample.rkt"
         (only-in "../card-file/days.rkt" [today today-now] day-text))
(provide (contract-out [struct cardstock ([window window?] [state signal?] [here signal?] [build? signal?] [band signal?] [helping? signal?] [file document?] [go! procedure?] [door signal?] [seen-as signal?])]
                       [open-cardstock (->* () ((or/c #f path-string?) #:stack things? #:show (or/c 'card 'desk 'ask) #:today (-> string?)) cardstock?)]))
(define-runtime-path helper-program "helper.rkt")
(define-runtime-path assistant-program "assistant.rkt")

(struct cardstock (window state here build? band helping? file go! door seen-as))

;; What stands under the toolbar until it is dealt with
(struct says (words))
(struct fails (words part))                         ; part: the id of what the script belongs to, or #f
(struct waits (job answers want))                   ; a script that asks (asks) or wants something outside (wants)
(struct fetches (job))
;; A script to run: on a card, for a part or a sort. again?: whether going to a card runs that card's script
(struct job (card acts label part again?))

(define (called-author a) (define n (if (author? a) (author-name a) "you")) (substring n 0 (min 40 (string-length n))))
(define (author-badge name) (badge name #:kind (if (equal? name "you") 'neutral 'accent)))
(define (ago seconds)
  (define minutes (quotient (max 0 (- (current-seconds) seconds)) 60))
  (cond [(= minutes 0) "now"] [(< minutes 60) (format "~a min" minutes)] [(< minutes 1440) (format "~a h" (quotient minutes 60))] [else (format "~a d" (quotient minutes 1440))]))
(define what-names (hash "field" "Field" "button" "Button" "words" "Words" "line" "Line" "box" "Frame" "oval" "Oval" "ink" "Drawing" "script" "Script"))
(define tools '((#f "Choose") ("field" "Field") ("button" "Button") ("words" "Words") ("line" "Line") ("box" "Frame") ("oval" "Oval") ("ink" "Pencil")))
(define (secondary words) (text words #:style-class 'secondary #:wrap? #t))
(define (labelled name control) (column #:gap 4 #:align 'stretch (text name #:style-class 'secondary) control))

(define (open-cardstock [path #f] #:stack [first-stack (new-stack)] #:show [first-seen 'card] #:today [today today-now])
  (define all (signal (new-work first-stack) #:equal? eq?))          ; the stack with its steps
  (define state (signal-map work-value all #:equal? eq?))
  (define (now) (signal-peek state))
  (define (first-card s) (for*/first ([t (in-list (sorts s))] [c (in-list (cards-of s (thing-id t)))]) (thing-id c)))
  (define here (signal (first-card first-stack)))
  (define back (signal '()))
  (define build? (signal #f))
  (define tool (signal #f))
  (define chosen (signal #f))                       ; the part or proposal that is chosen while building
  (define seen-as (signal first-seen))
  (define given (signal '()))                       ; the slips that an assistant may read, and no other
  (define asked (signal no-question))               ; the cards with blanks
  (define lifted (signal '()))                      ; what is chosen on the desk: ids
  (define writing (signal #f))                      ; the slip that is being written on
  (define planned (signal #f))                      ; the slips that may become a table, while one looks at that: (cons ids heading)
  (define side (signal 'settings))
  (define band (signal #f))
  (define said (signal ""))
  (define typed (signal ""))
  (define request (signal ""))
  (define helping? (signal #f))
  (define standing-door (signal #f))
  (define (new-step!) (signal-update! all work-pause))               ; typing in one field is one step, until one goes elsewhere or saves
  (define (say! f . args) (signal-set! said (apply format f args)))
  (define allowed (make-hash))                      ; what scripts may do while this stack is open: (cons 'write "a.txt") or (cons 'fetch host)
  (define changed '())                              ; fields that were typed in and not yet left: (cons card field's id)

  ;; ---- changing and going about
  ;; A text of several lines that has the focus raises when it is taken out of the window (rally #715)
  (define (leave-text!) (when (text-view? (root-focused (window-root window))) (focus! (if (and desk-shown (element-root desk-shown)) desk-shown entry) window)))
  (define (change! label f #:group [group #f] #:author [author (current-author)]) (put-work! (work-change (signal-peek all) label f #:group group #:author author)))
  (define (put-work! w)
    (define s (work-value w))
    (define before (now))
    (define gone? (not (and (signal-peek here) (store-thing s (signal-peek here)))))
    (when gone? (leave-text!))
    (with-transaction
      (signal-set! all w)
      ;; what is shown of a table that could be made holds only for the words that it was worked out from
      (when (and (signal-peek planned) (for/or ([id (in-list (car (signal-peek planned)))]) (not (equal? (store-value s id 'text) (store-value before id 'text))))) (signal-set! planned #f))
      (when gone? (signal-set! here (or (findf (lambda (id) (store-thing s id)) (signal-peek back)) (first-card s))))
      (unless (and (signal-peek chosen) (store-thing s (signal-peek chosen))) (signal-set! chosen #f))))
  (define (go! id #:run? [run? #t] #:keep? [keep? #t])
    (unless (equal? id (signal-peek here))
      (settle!)
      (new-step!)
      (leave-text!)
      (with-transaction
        (when keep? (signal-update! back (lambda (b) (cons (signal-peek here) (take b (min 50 (length b)))))))
        (when (says? (signal-peek band)) (signal-set! band #f))
        (signal-set! chosen #f)
        (signal-set! here id))
      (when run? (opened! id))))
  (define (cards-here) (define t (and (signal-peek here) (card-sort (now) (signal-peek here)))) (if t (map thing-id (cards-of (now) (thing-id t))) '()))
  (define (go-to! where #:run? [run? #t])
    (define ids (cards-here))
    (define at (index-of ids (signal-peek here)))
    (define (to i) (when (pair? ids) (go! (list-ref ids (modulo i (length ids))) #:run? run?)))
    (case where
      [(next) (to (add1 (or at -1)))] [(previous) (to (sub1 (or at 1)))] [(first) (to 0)] [(last) (to -1)]
      [(back) (define places (filter (lambda (id) (store-thing (now) id)) (signal-peek back)))
              (when (pair? places) (signal-set! back (cdr places)) (go! (car places) #:run? run? #:keep? #f))]
      [else (when (store-thing (now) where) (go! where #:run? run?))]))
  (define (new-card!)
    (define t (or (and (signal-peek here) (card-sort (now) (signal-peek here))) (first (sorts (now)))))
    (settle!)
    (new-card-of! t))
  (define (new-card-of! t)
    (define-values (s id) (add-card (now) (thing-id t)))
    (change! (format "New card: ~a" (name-of t)) (lambda (_) s))
    (go! id))

  ;; ---- what can be done to a thing: in its menu wherever it shows, on its keys, and behind the buttons that are here for it
  (define (thing-of kind) (lambda (v) (and (thing? v) (eq? kind (thing-kind v)))))
  (define (kind-of name label) (kind name (thing-of name) #:label label #:key thing-id #:find (lambda (id _) (store-thing (now) id))))
  (define card-kind (kind-of 'card (lambda (c) (card-title (now) (thing-id c)))))
  (define part-kind (kind-of 'part called))
  (define proposal-kind (kind-of 'proposal (lambda (p) (proposal-name (now) p))))
  (define (do! c id) (command-run-on c window (list (store-thing (now) id))))
  (define open-card (command 'open-card "Go to Card" #:takes (list (need card-kind "Go to which card?")) #:press '(meta click) #:run (lambda (c) (settle!) (signal-set! seen-as 'card) (go! (thing-id c)))))
  (define delete-card (command 'delete-card "Delete Card" #:takes (list (need card-kind "Delete which card?"))
                               #:run (lambda (c) (leave-text!) (change! (format "Delete the card ~a" (card-title (now) (thing-id c))) (lambda (s) (remove-card s (thing-id c)))))))
  (define change-part (command 'change-part "Change This Part" #:takes (list (need part-kind "Change which part?")) #:run (lambda (p) (show-part! (thing-id p)))))
  (define part-on-all (command 'part-on-all "Put on Every Card" #:takes (list (need part-kind "Put which part on every card?"))
                               #:enabled? (lambda (p) (if (card-sort (now) (thing-field p 'on)) #t (off-because "It is on every card of its kind")))
                               #:run (lambda (p) (set-of! (thing-id p) 'on (thing-id (card-sort (now) (thing-field p 'on)))))))
  (define delete-part (command 'delete-part "Delete Part" #:takes (list (need part-kind "Delete which part?"))
                               #:run (lambda (p) (leave-text!) (change! (format "Delete ~a" (called p)) (lambda (s) (remove-part s (thing-id p)))))))
  ;; Accepted, a proposal is a step of the one who made it: the list of steps says whose idea it was
  (define accept-proposal (command 'accept-proposal "Accept" #:takes (list (need proposal-kind "Accept which proposal?"))
                                   #:enabled? (lambda (p) (define wrong (proposal-trouble (now) p)) (if wrong (off-because wrong) #t))
                                   #:run (lambda (p) (leave-text!) (change! (format "Accepted: ~a" (proposal-name (now) p)) #:author (author 'client (thing-field p 'by)) (lambda (s) (accept s (thing-id p)))))))
  (define refuse-proposal (command 'refuse-proposal "Refuse" #:takes (list (need proposal-kind "Refuse which proposal?"))
                                   #:run (lambda (p) (leave-text!) (change! (format "Refused: ~a" (proposal-name (now) p)) (lambda (s) (refuse s (thing-id p)))))))
  (define slip-kind (kind-of 'slip called))
  (define tray-kind (kind-of 'tray (lambda (t) (tray-name (now) t))))
  (define (tray-name s t) (define k (store-thing s (thing-field t 'sort))) (if k (name-of k) "a table"))
  (define (tray-of s card) (define t (card-sort s card)) (and t (findf (lambda (r) (equal? (thing-id t) (thing-field r 'sort))) (trays s))))
  (define (these t) (define ids (filter slip? (signal-peek lifted))) (if (member (thing-id t) ids) ids (list (thing-id t))))
  (define (slip? id) (define t (store-thing (now) id)) (and t (eq? 'slip (thing-kind t))))
  (define write-slip (command 'write-slip "Write on Slip" #:takes (list (need slip-kind "Write on which slip?")) #:run (lambda (t) (write-on! (thing-id t)))))
  (define table-of (command 'table-of "Make a Table of These…" #:takes (list (need slip-kind "Make a table of which slips?"))
                            #:enabled? (lambda (t) (if (pair? (cdr (these t))) #t (off-because "Choose more slips first: hold Shift and click them, or drag round them"))) #:run (lambda (t) (plan! (these t)))))
  (define read-slips (command 'read-slips "Read What It Says" #:takes (list (need slip-kind "Read which slip?"))
                              #:enabled? (lambda (_) (cond [(signal-peek helping?) (off-because "The helper is at work")] [(ormap (lambda (k) (pair? (fields-of (now) (thing-id k)))) (sorts (now))) #t] [else (off-because "No kind of card has a field yet")])) #:run (lambda (t) (give-to-read! (these t)))))
  (define card-came-from (command 'card-came-from "Where Is This From?" #:takes (list (need card-kind "Which card?"))
                                  #:enabled? (lambda (c) (if (pair? (card-sources (now) (thing-id c))) #t (off-because "Nothing on it was read from a slip"))) #:run (lambda (c) (signal-set! band (says (string-join (card-sources (now) (thing-id c)) "\n"))))))
  (define delete-slip (command 'delete-slip "Delete Slip" #:takes (list (need slip-kind "Delete which slip?")) #:run (lambda (t) (remove-from-desk! (these t)))))
  (define open-tray (command 'open-tray "Open Table" #:takes (list (need tray-kind "Open which table?")) #:run (lambda (t) (show-table! t))))
  (define put-away (command 'put-away "Take Table off the Desk" #:takes (list (need tray-kind "Take which table off the desk?")) #:run (lambda (t) (remove-from-desk! (list (thing-id t))))))
  (define back-to-slip (command 'back-to-slip "Make It a Slip Again" #:takes (list (need card-kind "Which card?"))
                                #:enabled? (lambda (c) (if (tray-of (now) (thing-id c)) #t (off-because "Its table is not on the desk")))
                                #:run (lambda (c) (define t (tray-of (now) (thing-id c))) (define-values (w _) (tray-size (tray-face (now) t))) (loosen! (thing-id c) (+ w 24 (thing-field t 'left)) (thing-field t 'top)))))
  (define commands (list open-card delete-card change-part part-on-all delete-part accept-proposal refuse-proposal write-slip read-slips table-of delete-slip open-tray put-away back-to-slip card-came-from))

  ;; ---- the desk: what was thrown on it, and what lies together
  (define desk-shown #f)
  (define (tray-face s t)
    (define fields (reading-order (fields-of s (thing-field t 'sort))))
    (tray-shape (thing-id t) (tray-name s t) (for/list ([f (in-list fields)]) (cons (name-of f) (and (member (part-type f) '("number" "formula")) #t)))
                (for/list ([c (in-list (cards-of s (thing-field t 'sort)))] [i (in-naturals)])
                  (cons (thing-id c) (if (< i 12) (for/list ([f (in-list fields)]) (let-values ([(words _) (shown-text s (thing-id c) f (today))]) words)) (map (lambda (_) "") fields))))
                (thing-field t 'left) (thing-field t 'top)))
  (define (box-of t) (list (thing-field t 'left) (thing-field t 'top) slip-width (slip-height (thing-field t 'text))))
  (define (select! ids) (unless (equal? ids (signal-peek lifted)) (stop-writing!) (new-step!) (signal-set! lifted ids)))
  (define (stop-writing!)
    (define id (signal-peek writing))
    (when id
      (leave-text!)
      (signal-set! writing #f)
      (define t (store-thing (now) id))
      (when (and t (string=? "" (string-trim (thing-field t 'text)))) (change! "Delete an empty slip" (lambda (s) (remove-thing s id))))))
  (define (write-on! id) (stop-writing!) (signal-set! lifted (list id)) (new-step!) (signal-set! writing id))
  (define (throw! t #:left [x #f] #:top [y #f])
    (define new #f)
    (change! (if (string=? "" t) "New slip" (format "New slip: ~a" (called (thing "new" 'slip (hasheq 'text t))))) (lambda (s) (define-values (s* id) (put-slip s t x y)) (set! new id) s*))
    new)
  (define (throw-lines! t)
    (define lines (filter (lambda (l) (not (string=? "" l))) (map string-trim (string-split (or t "") "\n"))))
    (cond [(null? lines) (say! "There is no text on the clipboard.")]
          [(> (length lines) 200) (say! "That is ~a lines, and 200 at a time are enough for a desk." (length lines))]
          [else (new-step!) (change! (if (null? (cdr lines)) "Paste a slip" (format "Paste ~a slips" (length lines))) (lambda (s) (for/fold ([s s]) ([l (in-list lines)]) (define-values (s* _) (put-slip s l)) s*)))]))
  (define (remove-from-desk! ids)
    (define there (filter values (map (lambda (id) (store-thing (now) id)) ids)))
    (when (pair? there)
      (stop-writing!)
      (signal-set! lifted '())
      (change! (match there [(list t) (case (thing-kind t) [(card) (format "Delete the card ~a" (card-title (now) (thing-id t)))] [(tray) (format "Take the table ~a off the desk" (tray-name (now) t))] [else (format "Delete the slip ~a" (called t))])] [_ (format "Delete ~a things" (length there))])
               (lambda (s) (for/fold ([s s]) ([t (in-list there)]) (if (eq? 'card (thing-kind t)) (remove-card s (thing-id t)) (remove-thing s (thing-id t))))))))
  (define (file! ids tray)
    (define name (tray-name (now) (store-thing (now) tray)))
    (define why #f)
    (new-step!)
    (change! (if (null? (cdr ids)) (format "Put ~a with ~a" (called (store-thing (now) (first ids))) name) (format "Put ~a slips with ~a" (length ids) name))
             (lambda (s) (for/fold ([s s]) ([id (in-list ids)]) (define r (file-slip s id tray)) (cond [(string? r) (set! why r) s] [else r]))))
    (cond [why (signal-set! band (fails why #f))] [(fails? (signal-peek band)) (signal-set! band #f)])
    (signal-set! lifted '()))
  (define (loosen! card x y)
    (define r (take-off (now) card x y))
    (cond [(string? r) (signal-set! band (fails r #f))]
          [else (leave-text!) (change! (format "Make ~a a slip again" (card-title (now) card)) (lambda (_) (car r))) (signal-set! lifted (list (cdr r)))]))
  (define (show-table! t)
    (define cards (cards-of (now) (thing-field t 'sort)))
    (cond [(null? cards) (say! "This table has no card yet.")] [else (stop-writing!) (go! (thing-id (first cards)) #:run? #f) (signal-set! seen-as 'table)]))
  (define (plan! ids [heading #f]) (stop-writing!) (with-transaction (signal-set! lifted ids) (signal-set! planned (cons ids heading)) (signal-set! side 'suggestions)))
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
  (define (desk-view)
    (define piles
      (signal-map (lambda (s id) (if id '() (for/list ([p (in-list (notice s box-of))]) (cons p (pile-shape (append (if (plan-heading p) (list (plan-heading p)) (list)) (plan-ids p)) (format "~a alike: make a table?" (length (plan-ids p)))))))) state writing))
    (define field
      (signal-view writing
                   (lambda (id)
                     (cond [(and id (store-thing (now) id))
                            (define area (text-area (signal-map (lambda (s) (define t (store-thing s id)) (if t (thing-field t 'text) "")) state) #:name "Slip" #:grow 1
                                                    #:on-change (lambda (v) (when (store-thing (now) id) (change! "Write on a slip" #:group (list id 'text) (lambda (s) (set-slip s id v)))))
                                                    #:on-undo (lambda (which) ((if (eq? which 'undo) undo redo)))))
                            (focus! area window)
                            area]
                           [else (text "")]))))
    (define table
      (desk #:slips (signal-map (lambda (s) (for/list ([t (in-list (slips s))]) (slip-shape (thing-id t) (thing-field t 'text) (thing-field t 'left) (thing-field t 'top) (fact-marks s (thing-id t))))) state)
            #:trays (signal-map (lambda (s) (for/list ([t (in-list (trays s))]) (tray-face s t))) state)
            #:piles (signal-map (lambda (l) (map cdr l)) piles) #:selected lifted #:editing writing
            #:thing-of (lambda (id) (and (string? id) (store-thing (now) id)))
            #:on-select select!
            #:on-move (lambda (ids dx dy) (change! (if (null? (cdr ids)) (format "Move ~a" (called (store-thing (now) (first ids)))) (format "Move ~a slips" (length ids))) #:group (cons 'move ids) (lambda (s) (move-things s ids dx dy))))
            #:on-file file! #:on-take-off loosen!
            #:on-pile (lambda (ids) (define p (findf (lambda (p) (equal? ids (pile-shape-ids (cdr p)))) (signal-peek piles))) (when p (plan! (plan-ids (car p)) (plan-heading (car p)))))
            #:on-new (lambda (x y) (write-on! (throw! "" #:left x #:top y)))
            #:on-open (lambda (id) (define t (store-thing (now) id)) (when t (case (thing-kind t) [(slip) (write-on! id)] [(tray) (show-table! t)] [else (do! open-card id)])))
            #:on-remove remove-from-desk!
            #:on-show (lambda (b)
                        (match-define (list x y w h) b)
                        (define seen (element-absolute-bounds area))
                        (define (toward at long from view) (cond [(< at from) (max 0 (- at 16))] [(> (+ at long) (+ from view)) (+ (- (+ at long) view) 32)] [else from]))
                        (scroll-area-scroll-to! area (toward y h (scroll-area-offset area) (rect-h seen)) (toward x w (scroll-area-offset-x area) (rect-w seen))))
            field))
    (define area (scroll-area #:grow 1 #:name "Desk area" #:scroll 'both table))
    (set! desk-shown table)
    (define draft (signal ""))
    (define (throw-draft! _) (define t (string-trim (signal-peek draft))) (unless (string=? "" t) (signal-set! draft "") (new-step!) (throw! t)))
    (column #:grow 1 #:align 'stretch
            (row #:padding 8 #:gap 8 #:align 'center
                 (text-field draft #:name "New slip" #:grow 1 #:placeholder "Anything, such as: Walnut board, 140 cm, $38. Return throws it on the desk." #:on-change (lambda (t) (signal-set! draft t)) #:on-enter throw-draft!)
                 (button "Paste as Slips" #:tooltip "A slip for each line" #:action (lambda () (request-clipboard-text throw-lines!)))
                 (button "Make a Table…" #:enabled? (signal-map (lambda (l _s) (if (>= (length (filter slip? l)) 2) #t (off-because "Choose two slips or more: hold Shift and click them, or drag round them"))) lifted state) #:action (lambda () (plan! (filter slip? (signal-peek lifted)))))
                 (button (signal-map (lambda (s id) (define k (and id (store-thing s id))) (if k (format "Lay Out the ~as" (name-of k)) "Lay Out Cards")) state sort-here) #:tooltip "Puts cards of this kind on the desk as a table"
                         #:enabled? (signal-map (lambda (s id) (cond [(not id) (off-because "There is no kind of card")] [(null? (fields-of s id)) (off-because "These cards have no field yet")] [(findf (lambda (t) (equal? id (thing-field t 'sort))) (trays s)) (off-because "They are on the desk")] [else #t])) state sort-here)
                         #:action (lambda () (define id (signal-peek sort-here)) (change! (format "Lay out the ~as" (name-of (store-thing (now) id))) (lambda (s) (define-values (s* tray) (lay-tray s id)) (settled-tray s* tray))))))
            area))
  ;; What some slips would be as a table, to look at and to change before it is made
  (define type-words (append '(("text" . "Text") ("long" . "Several lines")) types))
  (define (plan-view chosen-slips)
    (define p0 (plan-for (now) (car chosen-slips) (cdr chosen-slips) box-of))
    (define title (signal (plan-name p0)))
    (define names (signal (for/hash ([c (in-list (plan-columns p0))]) (values (col-key c) (col-name c)))))
    (define (named p) (struct-copy plan p [name (signal-peek title)] [columns (map (lambda (c) (struct-copy col c [name (hash-ref (signal-peek names) (col-key c) (col-name c))])) (plan-columns p))]))
    (define trouble (signal-map (lambda (s _t _n) (or (plan-trouble s (named p0)) "")) state title names))
    (define (sample c) (define vs (remove-duplicates (filter-map (lambda (r) (define v (hash-ref r (col-key c) #f)) (and v (string-replace (if (boolean? v) "yes" (format "~a" v)) "\n" "; "))) (plan-rows p0)))) (string-join (if (> (length vs) 3) (append (take vs 3) '("…")) vs) ", "))
    (column #:gap 10 #:padding 10 #:align 'stretch #:backdrop (ground #:fill 'surface #:line 'accent #:radius 6)
            (text (format "~a slips as a table" (length (plan-ids p0))) #:font 'body-strong #:wrap? #t)
            (secondary (plan-why p0))
            (labelled "What one of them is" (text-field title #:name "What one of them is" #:on-change (lambda (t) (signal-set! title t))))
            (for/list ([c (in-list (plan-columns p0))])
              (column #:gap 2 #:align 'stretch
                      (row #:gap 8 #:align 'center
                           (text-field (signal-map (lambda (h) (hash-ref h (col-key c))) names) #:name (format "Column ~a" (col-name c)) #:grow 1 #:on-change (lambda (t) (signal-update! names (lambda (h) (hash-set h (col-key c) t)))))
                           (text (string-downcase (cdr (assoc (col-type c) type-words))) #:style-class 'secondary #:width 92))
                      (secondary (if (eq? 'notes (col-key c)) (format "What fits nowhere else: ~a" (sample c)) (sample c)))))
            (text trouble #:style-class 'error #:wrap? #t #:visible? (signal-map (lambda (t) (not (string=? "" t))) trouble))
            (row #:gap 8
                 (button "Make the Table" #:style-class 'accent #:enabled? (signal-map (lambda (t) (if (string=? "" t) #t (off-because t))) trouble)
                         #:action (lambda ()
                                    (define p (named p0))
                                    (define new #f)
                                    (new-step!)
                                    (change! (format "Make a table of ~a slips: ~a" (length (plan-ids p)) (plan-name p)) (lambda (s) (define-values (s* id) (make-table s p)) (set! new id) (settled-tray s* id)))
                                    (with-transaction (signal-set! planned #f) (signal-set! lifted (list new)) (signal-set! side 'settings))))
                 (button "Leave Them" #:tooltip "It isn't asked again for these"
                         #:action (lambda () (change! "Leave slips as they are" (lambda (s) (leave-apart s p0))) (with-transaction (signal-set! planned #f) (signal-set! side 'settings)))))))

  ;; ---- scripts
  (define (run! j [answers '()])
    (if (and (signal-peek band) (or (waits? (signal-peek band)) (fetches? (signal-peek band))) (null? answers))
        (say! "Another script is waiting for you. Answer it first.")
        (match (run-script (now) (job-card j) (job-acts j) (today) #:answers answers)
          [(stopped line words) (signal-set! band (fails (format "~a, line ~a: ~a Nothing was changed." (job-label j) line words) (job-part j)))]
          [(? asks? q) (signal-set! band (waits j answers q))]
          [(? wants? w)
           (cond [(and (not (signal-peek (document-path file))) (memq (wants-kind w) '(read write))) (signal-set! band (fails "Save the stack first. Its files go beside it." #f))]
                 [(hash-ref allowed (grant w) #f) (obtain! j answers w)]
                 [else (signal-set! band (waits j answers w))])]
          [(done s words go saves)
           (define wrong (for/or ([p (in-list saves)]) (define r (write-text! (folder) (car p) (cdr p))) (and (failure? r) (failure-words r))))
           (new-step!)
           (change! (job-label j) (lambda (_) s))
           (when go (go-to! go #:run? (job-again? j)))
           (cond [wrong (signal-set! band (fails wrong #f))]
                 [(pair? words) (signal-set! band (says (string-join words "\n")))]
                 [else (when (signal-peek band) (signal-set! band #f))])
           (when (pair? saves) (say! "Written: ~a." (string-join (map car saves) ", ")))])))
  (define (grant w) (cons (wants-kind w) (if (eq? 'fetch (wants-kind w)) (address-host (wants-target w)) (wants-target w))))
  (define (folder) (define-values (base _name _dir?) (split-path (path->complete-path (signal-peek (document-path file))))) base)
  (define (answer! j answers q a) (signal-set! band #f) (run! j (append answers (list (cons q a)))))
  (define arrived (signal #f #:equal? eq?))
  (define (obtain! j answers w)
    (case (wants-kind w)
      [(write) (answer! j answers w #t)]
      [(read) (got! j answers w (read-text (folder) (wants-target w)))]
      [else
       (define b (fetches j))
       (signal-set! band b)
       (thread (lambda () (define r (fetch-text (wants-target w))) (signal-post! arrived (lambda () (when (eq? b (signal-peek band)) (signal-set! band #f) (got! j answers w r))))))
       (void)]))
  (define (got! j answers w r) (if (failure? r) (signal-set! band (fails (format "~a: ~a Nothing was changed." (job-label j) (failure-words r)) (job-part j))) (answer! j answers w r)))

  (define (press! p)
    (settle!)
    (define r (read-script (thing-field p 'script) 'button))
    (cond [(trouble? r) (signal-set! band (fails (format "~a, line ~a: ~a" (name-of p) (trouble-line r) (trouble-words r)) (thing-id p)))]
          [else (run! (job (signal-peek here) (block-acts (first (script-blocks r))) (format "Button ~a" (name-of p)) (thing-id p) #t))]))
  ;; The blocks of a card's script for one event
  (define (happened! card event field again?)
    (define t (card-sort (now) card))
    (define r (if t (read-script (thing-field t 'script) 'card) #f))
    (when (script? r)
      (define acts (append* (for/list ([b (in-list (script-blocks r))] #:when (and (eq? event (block-event b)) (or (not field) (string-ci=? field (block-field b))))) (block-acts b))))
      (when (pair? acts) (run! (job card acts (if field (format "When ~a changes" field) (format "When ~a opens" (card-title (now) card))) (thing-id t) again?)))))
  (define (opened! id) (happened! id 'opened #f #f))
  ;; A field was changed for good: it was left, or something was chosen
  (define (settle!)
    (define all changed)
    (set! changed '())
    (for ([p (in-list all)]) (define f (store-thing (now) (cdr p))) (when (and f (store-thing (now) (car p))) (happened! (car p) 'changed (name-of f) #t))))
  (define (put! card f v #:whole? [whole? #f])
    (when (store-thing (now) card) (change! (format "Change ~a" (name-of f)) #:group (and (not whole?) (list card (thing-id f))) (lambda (s) (set-value s card f v))))
    (unless (member (cons card (thing-id f)) changed) (set! changed (cons (cons card (thing-id f)) changed)))
    (when whole? (settle!)))

  ;; ---- the card in use ----
  (define (shown-parts s id) (reading-order (parts-of s id)))
  ;; made anew when a part comes, goes or is of another sort; all else is followed by what is there
  (define face
    (signal-map (lambda (s id b?) (and id (store-thing s id) (list id b? (if b? '() (map (lambda (p) (list (thing-id p) (part-what p) (part-type p))) (shown-parts s id))) (if b? '() (map thing-id (ghosts-on s id))))))
                state here build?))
  (define (ghosts-on s id) (define t (card-sort s id)) (if t (filter (lambda (p) (and (equal? (thing-id t) (thing-field p 'on)) (not (equal? "script" (part-what p))))) (proposals s)) '()))
  (define (use-view id parts ghosts)
    (define ids (append (map first parts) ghosts))
    (define last-boxes (map part-box (map (lambda (i) (store-thing (now) i)) ids)))
    (card-board #:boxes (signal-map (lambda (s) (for/list ([i (in-list ids)] [old (in-list last-boxes)]) (define t (store-thing s i)) (if t (part-box t) old))) state)
                #:flows (append (map (lambda (p) (case (second p) [("line" "box" "oval") 'no] [("ink") 'scaled] [else 'yes])) parts) (map (lambda (_) 'yes) ghosts))
                (append (for/list ([p (in-list parts)]) (control-of id (store-thing (now) (first p))))
                        (for/list ([g (in-list ghosts)]) (define p (store-thing (now) g)) (ghost-view (name-of p) (thing-field p 'by) p)))))
  (define (control-of card p0)
    (define id (thing-id p0))
    (define p (signal-map (lambda (s) (or (store-thing s id) p0)) state))
    (define name (signal-map name-of p))
    (define card0 (store-thing (now) card))
    (define value (signal-map (lambda (s) (stored (or (store-thing s card) card0) p0)) state))
    (define words (signal-map (lambda (v) (if (string? v) v (format "~a" v))) value))
    (define (under control) (column #:gap 2 #:align 'stretch (text name #:style-class 'secondary #:height 18 #:presents p0) control))
    (define (set v) (put! card (signal-peek p) v))
    (match* ((part-what p0) (part-type p0))
      [("words" _) (text name #:wrap? #t #:presents p0)]
      [("button" _) (button name #:align-self 'stretch #:presents p0 #:action (lambda () (press! (signal-peek p))))]
      [("field" "yes-no") (checkbox name #:presents p0 #:checked? (signal-map (lambda (v) (eq? v #t)) value) #:on-change (lambda (v) (put! card (signal-peek p) v #:whole? #t)))]
      [("field" "choice")
       (define options (signal-map (lambda (p v) (remove-duplicates (append '("") (thing-field p 'choices '()) (if (string? v) (list v) '())))) p value))
       (under (signal-view options (lambda (os) (choice os #:name name #:selected value #:label (lambda (v) (if (equal? v "") "None" v)) #:on-change (lambda (v) (put! card (signal-peek p) v #:whole? #t))))))]
      [("field" "long") (under (text-area words #:name name #:grow 1 #:on-change set #:on-undo (lambda (which) ((if (eq? which 'undo) undo redo)))))]
      [("field" "formula")
       (define out (signal-map (lambda (s) (define q (store-thing s id)) (if (and q (store-thing s card)) (let-values ([(t wrong?) (shown-text s card q (today))]) (cons t wrong?)) (cons "" #f))) state))
       (under (text (signal-map (lambda (o) (if (string=? "" (car o)) "–" (car o))) out) #:name (signal-map (lambda (n o) (format "~a: ~a" n (car o))) name out)
                    #:foreground (signal-map (lambda (o) (if (cdr o) 'error 'text)) out)))]
      [("field" type)
       (under (text-field words #:name name #:placeholder (if (equal? type "date") "2027-03-15" "") #:validate (lambda (t) (text-trouble (signal-peek p) t))
                          #:on-change (lambda (t) (unless (text-trouble (signal-peek p) t) (set (text->value (signal-peek p) t)))) #:on-leave settle!))]
      [(what _) (drawing-view what (thing-field p0 'ink '()))]))

  ;; ---- the card while it is built ----
  (define (build-view id)
    (design-board #:name "The card, to build on" #:thing-of (lambda (p) (store-thing (now) p))
                  #:shapes (signal-map (lambda (s)
                                         (if (store-thing s id)
                                             (append (for/list ([p (in-list (shown-parts s id))])
                                                       (shape (thing-id p) (part-what p) (part-type p) (name-of p) (if (equal? "field" (part-what p)) (let-values ([(t _) (shown-text s id p (today))]) t) "") (part-box p) (thing-field p 'ink '()) #f))
                                                     (for/list ([p (in-list (ghosts-on s id))]) (shape (thing-id p) (part-what p) (part-type p) (name-of p) "" (part-box p) '() #t)))
                                             '())) state)
                  #:selected chosen #:tool tool
                  #:on-select (lambda (p) (choose! p))
                  #:on-place (lambda (p box)
                               (define t (store-thing (now) p))
                               (define label (if (equal? (cddr box) (cddr (part-box t))) "Move" "Size"))
                               (change! (format "~a ~a" label (called t)) #:group (list p label) (lambda (s) (place-part s p (first box) (second box) (third box) (fourth box)))))
                  #:on-draw (lambda (what box ink)
                              (match-define (list x y w h) box)
                              (define-values (uw uh) (usual-size what "text"))
                              (define small? (or (not w) (and (member what '("field" "button" "words")) (or (< w 40) (< h 24)))))
                              (define new #f)
                              (new-step!)
                              (change! (format "New ~a" (string-downcase (hash-ref what-names what)))
                                       (lambda (s)
                                         (define-values (s* p) (add-part s (thing-id (card-sort s id)) what (if small? (min x (- board-width uw)) x) y (if small? uw w) (if small? (if (equal? what "line") 8 uh) h) #:ink ink))
                                         (set! new p) s*))
                              (unless (equal? what "ink") (signal-set! tool #f))
                              (choose! new)
                              (when (member what '("field" "button" "words")) (name-it! new)))
                  #:on-remove (lambda (p) (do! delete-part p))
                  #:on-open name-it!))
  (define (choose! p)
    (unless (equal? p (signal-peek chosen)) (new-step!))
    (with-transaction (signal-set! chosen p) (signal-set! side (if (and p (eq? 'proposal (thing-kind (store-thing (now) p)))) 'suggestions 'settings))))
  ;; The side is made anew at the next frame, so a name that is to be typed over waits until its field is there.
  (define label-field #f)
  (define label-of #f)
  (define to-name #f)
  (define (type-over! f) (focus! f window) (text-field-select-all! f))
  (define (label-made! f id) (set! label-field f) (set! label-of id) (when (and f (equal? id to-name)) (set! to-name #f) (type-over! f)))
  (define (name-it! id) (if (and label-field (equal? id label-of)) (type-over! label-field) (set! to-name id)))

  ;; ---- what is chosen, at the side ----
  (define (name-field t0 label)
    (define id (thing-id t0))
    (define t (signal-map (lambda (s) (or (store-thing s id) t0)) state))
    (define draft (signal #f))                               ; the name is taken when the field is left: every script that uses it is changed then
    (define (take!)
      (define new (signal-peek draft))
      (signal-set! draft #f)
      (when (and new (store-thing (now) id) (not (string=? (string-trim new) (name-of (signal-peek t)))) (not (name-trouble (now) (signal-peek t) new)))
        (change! (format "Rename ~a to ~a" (called (signal-peek t)) (string-trim new)) (lambda (s) (give-name s id new)))))
    (text-field (signal-map (lambda (d t) (or d (name-of t))) draft t) #:name label #:validate (lambda (n) (name-trouble (now) (signal-peek t) n)) #:on-change (lambda (n) (signal-set! draft n)) #:on-enter (lambda (_) (take!)) #:on-leave take!))
  (define setting-names (hasheq 'script "the script" 'type "what it holds" 'choices "the list" 'formula "the formula" 'on "the cards" 'label "the name"))
  (define (set-of! id k v)
    (define t (store-thing (now) id))
    (when t (change! (format "Change ~a of ~a" (hash-ref setting-names k) (called t)) #:group (list id k) (lambda (s) (set-part s id k v)))))
  (define (part-settings p0)
    (define id (thing-id p0))
    (define p (signal-map (lambda (s) (or (store-thing s id) p0)) state))
    (define (get k [none ""]) (signal-map (lambda (p) (thing-field p k none)) p))
    (define ((set k) v) (set-of! id k v))
    (define what (part-what p0))
    (define named? (member what '("field" "button" "words")))
    (define name (and named? (name-field p0 "Name")))
    (label-made! name id)
    (column #:gap 12 #:align 'stretch
            (text (hash-ref what-names what) #:style-class 'subtitle)
            (and named? (labelled (if (equal? what "words") "Words" "Name") name))
            (and (equal? what "field")
                 (labelled "What it holds" (choice (map car types) #:name "What it holds" #:label (lambda (t) (cdr (assoc t types))) #:selected (get 'type "text") #:on-change (set 'type))))
            (and (equal? what "field") (equal? "choice" (part-type p0))
                 (labelled "The list, a line for each" (text-area (signal-map (lambda (l) (string-join l "\n")) (get 'choices '())) #:name "The list" #:height 96 #:on-change (lambda (t) ((set 'choices) (string-split t "\n" #:trim? #f))))))
            (and (equal? what "field") (equal? "formula" (part-type p0))
                 (labelled "Worked out from" (formula-field id (get 'formula) (set 'formula))))
            (and (equal? what "button") (script-area p0 (get 'script) (set 'script)))
            (labelled "Where it is"
                      (signal-view (signal-map (lambda (s h) (define t (and h (card-sort s h))) (and t (list (thing-id t) h (name-of t)))) state here)
                                   (lambda (l) (if l
                                                   (choice (take l 2) #:name "Where it is" #:label (lambda (o) (if (equal? o (first l)) (format "On every ~a" (third l)) "On this card only")) #:selected (get 'on) #:on-change (set 'on))
                                                   (text "")))))
            (button "Delete" #:align-self 'start #:action (lambda () (do! delete-part id)))))
  (define (formula-field id value set)
    (define wrong (signal-map (lambda (s f) (define p (store-thing s id)) (or (and p (not (string=? "" f)) (formula-trouble s p f)) "")) state value))
    (column #:gap 4 #:align 'stretch
            (text-field value #:name "Worked out from" #:placeholder "Length * Width" #:on-change set)
            (text wrong #:style-class 'error #:wrap? #t #:visible? (signal-map (lambda (w) (not (string=? "" w))) wrong))))
  (define (script-area t0 value set)
    (define id (thing-id t0))
    (define wrong (signal-map (lambda (s) (define t (store-thing s id)) (define w (and t (script-trouble s t))) (if w (format "Line ~a: ~a" (trouble-line w) (trouble-words w)) "")) state))
    (column #:gap 4 #:align 'stretch
            (text (if (eq? 'sort (thing-kind t0)) "Script of these cards" "Script, when it is pressed") #:style-class 'secondary)
            (text-area value #:name "Script" #:lines 'all #:min-height 110 #:on-change set)
            (text wrong #:style-class 'error #:wrap? #t #:live 'polite #:visible? (signal-map (lambda (w) (not (string=? "" w))) wrong))))
  (define (stack-settings sort0)
    (define id (thing-id sort0))
    (define name (name-field sort0 "Name of this kind of card"))
    (label-made! name id)
    (define wrongs (signal-map (lambda (s) (for/list ([w (in-list (troubles s))]) (list (thing-id (car w)) (name-of (car w)) (cdr w)))) state))
    (define reaches (signal-map (lambda (s) (for/list ([r (in-list (stack-reaches s))]) (format "~a: ~a ~a" (name-of (first r)) (case (second r) [(write) "write the file"] [(read) "read the file"] [else "fetch"]) (third r)))) state))
    (column #:gap 12 #:align 'stretch
            (text "This kind of card" #:style-class 'subtitle)
            (labelled "Name" name)
            (script-area sort0 (signal-map (lambda (s) (thing-field (or (store-thing s id) sort0) 'script)) state) (lambda (v) (set-of! id 'script v)))
            (row #:gap 8
                 (button "New Kind of Card" #:action (lambda () (define-values (s card) (add-sort (now))) (change! "New kind of card" (lambda (_) s)) (go! card) (name-it! (thing-id (card-sort (now) card)))))
                 (button "Delete This Kind" #:enabled? (signal-map (lambda (s) (if (null? (cdr (sorts s))) (off-because "A stack keeps one kind of card") #t)) state) #:action (lambda () (leave-text!) (change! (format "Delete the kind ~a and its cards" (name-of (store-thing (now) id))) (lambda (s) (remove-sort s id))))))
            (column #:gap 6 #:align 'stretch #:visible? (signal-map pair? wrongs)
                    (text "To put right" #:style-class 'subtitle)
                    (keyed-view wrongs #:key values #:gap 6 (lambda (w) (text (list (text-link (second w) (lambda () (show-part! (first w)))) (format ". ~a" (third w))) #:wrap? #t))))
            (column #:gap 6 #:align 'stretch #:visible? (signal-map pair? reaches)
                    (text "What scripts here may ask you for" #:style-class 'subtitle)
                    (keyed-view reaches #:key values #:gap 4 secondary)
                    (secondary "They get nothing before you say yes."))
            (secondary "Choose a tool and draw on the card. Click a part to change it.")))
  (define (show-part! id)
    (define t (store-thing (now) id))
    (when t
      (leave-text!)
      (signal-set! seen-as 'card)
      (signal-set! build? #t)
      (define on (if (eq? 'sort (thing-kind t)) id (thing-field t 'on)))
      (define card (if (card-sort (now) on) on (let ([cs (cards-of (now) on)]) (and (pair? cs) (thing-id (first cs))))))
      (unless (or (not card) (equal? on (signal-peek here)) (equal? on (let ([k (and (signal-peek here) (card-sort (now) (signal-peek here)))]) (and k (thing-id k))))) (go! card #:run? #f))
      (choose! (if (eq? 'sort (thing-kind t)) #f id))))
  (define (settings)
    (signal-view (signal-map (lambda (s c h b?) (define t (and c (store-thing s c))) (define k (and h (card-sort s h))) (cond [(not b?) #f] [(and t (eq? 'part (thing-kind t))) (list 'part c (part-type t))] [k (list 'sort (thing-id k))] [else #f])) state chosen here build?)
                 (lambda (v) (match v [(list 'part id _) (part-settings (store-thing (now) id))] [(list 'sort id) (stack-settings (store-thing (now) id))]
                               [_ (text "")]))))

  ;; ---- what is proposed ----
  (define (suggestion id)
    (define p0 (store-thing (now) id))
    (define p (signal-map (lambda (s) (or (store-thing s id) p0)) state))
    (define (get k) (signal-map (lambda (p) (thing-field p k "")) p))
    (define ((set k) v) (when (store-thing (now) id) (change! "Edit a proposal" #:group (list id k) (lambda (s) (set-field s id k v)))))
    (define trouble (signal-map (lambda (s) (define q (store-thing s id)) (or (and q (proposal-trouble s q)) "")) state))
    (define what (part-what p0))
    (define target (and (equal? what "script") (store-thing (now) (thing-field p0 'on))))
    (column #:gap 8 #:padding 10 #:align 'stretch #:presents p0 #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 6)
            (row #:gap 8 #:align 'center (text (cond [target (format "Script for ~a" (name-of target))] [(equal? what "field") (format "New field: ~a" (string-downcase (cdr (assoc (part-type p0) types))))] [else (format "New ~a" (string-downcase (hash-ref what-names what)))]) #:font 'body-strong #:grow 1 #:wrap? #t) (author-badge (thing-field p0 'by)))
            (and (not target) (text-field (get 'label) #:name "Proposed name" #:on-change (set 'label)))
            (and (not (string=? "" (thing-field p0 'old ""))) (column #:gap 2 #:align 'stretch (secondary "In place of") (text (thing-field p0 'old) #:wrap? #t #:style-class 'secondary)))
            (and (or target (equal? what "button")) (text-area (get 'script) #:name "Proposed script" #:lines 'all #:on-change (set 'script)))
            (and (equal? "formula" (part-type p0)) (text-field (get 'formula) #:name "Proposed formula" #:on-change (set 'formula)))
            (and (equal? "choice" (part-type p0)) (secondary (string-join (thing-field p0 'choices '()) ", ")))
            (secondary (thing-field p0 'reason))
            (text trouble #:style-class 'error #:wrap? #t #:visible? (signal-map (lambda (t) (not (string=? "" t))) trouble))
            (row #:gap 8
                 (button "Accept" #:style-class 'accent #:enabled? (signal-map (lambda (t) (if (string=? "" t) #t (off-because t))) trouble) #:action (lambda () (do! accept-proposal id)))
                 (button "Refuse" #:action (lambda () (do! refuse-proposal id))))))
  ;; What two copies both changed waits here until one chooses, and no longer than the stack is open
  (define clashes (signal '()))
  (define (value-words v) (cond [(eq? v 'absent) "nothing"] [(hash? v) "as it was changed"] [(boolean? v) (if v "yes" "no")] [(equal? v "") "empty"] [else (format "~a" v)]))
  (define (clash-view c)
    (define field (clash-field c))
    (define (settled!) (signal-update! clashes (lambda (l) (remq c l))))
    (define (take-theirs s)
      (define id (clash-id c))
      (define theirs (clash-theirs c))
      (without-loose (cond [(not field) (if (eq? theirs 'absent) (hash-remove s id) (hash-set s id theirs))]
                           [(not (store-thing s id)) s]
                           [(eq? theirs 'absent) (hash-update s id (lambda (e) (hash-remove e field)))]
                           [else (hash-update s id (lambda (e) (hash-set e field theirs)))])))
    (define words (clash-words (now) (clash-id c) field))
    (column #:gap 8 #:padding 10 #:align 'stretch #:backdrop (ground #:fill 'surface #:line 'caution #:radius 6)
            (text words #:font 'body-strong #:wrap? #t)
            (and field (text (format "Here: ~a. In the other copy: ~a." (value-words (clash-ours c)) (value-words (clash-theirs c))) #:wrap? #t))
            (row #:gap 8
                 (button "Keep This One" #:action settled!)
                 (button "Take the Other" #:action (lambda ()
                                                     (define after (take-theirs (now)))
                                                     (define wrong (stack-fault after))
                                                     (cond [wrong (say! "It can't be taken: ~a" wrong)]
                                                           [else (leave-text!) (settled!) (change! (format "Take the other: ~a" words) (lambda (_) after))]))))))
  (define waiting (signal-map (lambda (s) (map thing-id (proposals s))) state))
  ;; ---- what slips were read to say: for each slip its facts, one to accept at a time ----
  (define read-of (signal-map (lambda (s) (remove-duplicates (map (lambda (t) (thing-field t 'slip)) (waiting-facts s)))) state))
  (define (facts-view slip)
    (column #:gap 10 #:padding 10 #:align 'stretch #:backdrop (ground #:fill 'surface #:line 'stroke #:radius 6)
            (text (signal-map (lambda (s) (define t (store-thing s slip)) (if t (format "“~a”" (thing-field t 'text)) "")) state) #:wrap? #t #:style-class 'secondary)
            (keyed-view (signal-map (lambda (s) (map thing-id (waiting-facts s slip))) state) #:key values #:gap 12 fact-view)))
  (define (fact-view id)
    (define t0 (store-thing (now) id))
    (define t (signal-map (lambda (s) (or (store-thing s id) t0)) state))
    (define f (store-thing (now) (thing-field t0 'on)))
    (define trouble (signal-map (lambda (s t) (or (and (store-thing s id) (fact-trouble s t)) "")) state t))
    (define note (signal-map (lambda (s t) (or (fact-note s t) "")) state t))
    (define kind (store-thing (now) (thing-field f 'on)))
    (column #:gap 4 #:align 'stretch
            (row #:gap 8 #:align 'center (text (format "~a of ~a" (name-of f) (name-of kind)) #:font 'body-strong #:grow 1) (author-badge (thing-field t0 'by)))
            (text-field (signal-map (lambda (t) (thing-field t 'value)) t) #:name (format "Read for ~a" (name-of f)) #:on-change (lambda (v) (when (store-thing (now) id) (change! "Edit a fact" #:group (list id 'value) (lambda (s) (set-field s id 'value v))))))
            (text (format "From “~a”" (thing-field t0 'words)) #:wrap? #t #:style-class 'secondary #:visible? (signal-map (lambda (n) (string=? "" n)) note))
            (text note #:foreground 'caution #:wrap? #t #:visible? (signal-map (lambda (n) (not (string=? "" n))) note))
            (text trouble #:style-class 'error #:wrap? #t #:visible? (signal-map (lambda (n) (not (string=? "" n))) trouble))
            (row #:gap 8
                 (button "Accept" #:name (format "Accept ~a" (name-of f)) #:enabled? (signal-map (lambda (w) (if (string=? "" w) #t (off-because w))) trouble)
                         #:action (lambda () (define now-t (store-thing (now) id)) (when now-t (new-step!) (change! (format "Accepted: ~a" (fact-name (now) now-t)) #:author (author 'client (thing-field now-t 'by)) (lambda (s) (define r (accept-fact s id)) (if (string? r) s r))))))
                 (button "Refuse" #:name (format "Refuse ~a" (name-of f)) #:action (lambda () (define now-t (store-thing (now) id)) (when now-t (new-step!) (change! (format "Refused: ~a" (fact-name (now) now-t)) (lambda (s) (refuse-fact s id)))))))))
  (define (suggestions)
    (column #:gap 10 #:align 'stretch
            (text "Say below what you need, such as “add a due date and warn me a week before”. What is proposed waits here. Change it, accept it or refuse it." #:style-class 'secondary #:wrap? #t #:visible? (signal-map not planned))
            (signal-view planned (lambda (l) (if l (plan-view l) (text "" #:height 0))))
            (keyed-view read-of #:key values #:gap 10 facts-view)
            (keyed-view clashes #:key values #:gap 10 clash-view)
            (keyed-view waiting #:key values #:gap 10 suggestion)
            (text "Nothing is waiting." #:style-class 'secondary #:visible? (signal-map (lambda (w c p r) (and (null? w) (null? c) (null? r) (not p))) waiting clashes planned read-of))))

  ;; ---- what was done ----
  (define chosen-step (signal #f))
  (define back-to (signal-map (lambda (s id) (if id (work-take-back s id) (off-because "Choose a step first"))) all chosen-step))
  (define (history)
    (column #:grow 1 #:gap 8
            (list-view #:grow 1 #:name "Steps" #:empty "Nothing happened yet" #:row-height 44 #:selected chosen-step #:on-select (lambda (x) (signal-set! chosen-step (work-step-id x)))
                       #:source (signal-map (lambda (w) (list-source (work-steps w) #:key work-step-id #:label work-step-label)) all)
                       #:row (lambda (x _selected?) (column #:gap 2 #:padding 4 (text (work-step-label x)) (row #:gap 6 #:align 'center (author-badge (called-author (work-step-author x))) (text (ago (work-step-time x)) #:style-class 'caption)))))
            (button "Take Back This Step" #:enabled? (signal-map (lambda (b) (or (work? b) b)) back-to)
                    #:action (lambda () (define w (signal-peek back-to)) (when (work? w) (leave-text!) (put-work! w))))))

  ;; ---- the same cards as a table and as a calendar ----
  (define sort-here (signal-map (lambda (s h) (define t (or (and h (card-sort s h)) (let ([ts (sorts s)]) (and (pair? ts) (first ts))))) (and t (thing-id t))) state here))
  (define (table-view sort)
    (define fields (signal-map (lambda (s) (if (store-thing s sort) (reading-order (fields-of s sort)) '())) state))
    (define rows (signal-map (lambda (s) (list->vector (cards-of s sort))) state))
    (define (card-at r) (thing-id (vector-ref (signal-peek rows) r)))
    (define (field-at c) (list-ref (signal-peek fields) c))
    (define (edit! range t)
      (for* ([r (in-inclusive-range (grid-range-top range) (min (grid-range-bottom range) (sub1 (vector-length (signal-peek rows)))))] [c (in-inclusive-range (grid-range-left range) (min (grid-range-right range) (sub1 (length (signal-peek fields)))))])
        (define f (field-at c))
        (unless (equal? "formula" (part-type f)) (put! (card-at r) f (text->value f t))))
      (settle!) (new-step!))
    (column #:grow 1 #:padding 16 #:gap 8
            (grid-view #:name "Table" #:grow 1
                       #:column-widths (for/hash ([f (in-list (signal-peek fields))] [i (in-naturals)]) (values i (case (part-type f) [("long") 300] [("yes-no") 100] [else 140])))
                       #:source (grid-source #:rows (lambda () (vector-length (signal-ref rows))) #:columns (lambda () (length (signal-ref fields)))
                                             #:cell (lambda (r c) (let-values ([(t _) (shown-text (now) (card-at r) (field-at c) (today))]) t))
                                             #:column-label (lambda (c) (name-of (field-at c))) #:presents (lambda (r _c) (vector-ref (signal-ref rows) r)) #:align (lambda (_r c) (if (member (part-type (field-at c)) '("number" "formula")) 'end 'start))
                                             #:revision (signal-map list rows fields state))
                       #:choices (lambda (_r c) (case (part-type (field-at c)) [("yes-no") '("Yes" "No")] [("choice") (thing-field (field-at c) 'choices '())] [else #f]))
                       #:check-edit (lambda (_r c t) (if (equal? "formula" (part-type (field-at c))) "This is worked out" (text-trouble (field-at c) t)))
                       #:on-edit (lambda (e) (edit! (cell-edit-range e) (cell-edit-text e)))
                       #:on-clear (lambda (selection) (edit! (grid-selection-range selection) ""))
                       #:on-select (lambda (selection) (define r (grid-selection-row selection)) (when (< r (vector-length (signal-peek rows))) (define id (card-at r)) (unless (equal? id (signal-peek here)) (settle!) (signal-set! here id)))))
            (secondary "Each row is a card. What you type here is on the card, and the other way round.")))
  (define month (signal (substring (today) 0 7)))
  (define (move-month! by) (signal-update! month (lambda (m) (define n (+ (* 12 (string->number (substring m 0 4))) (sub1 (string->number (substring m 5 7))) by)) (format "~a-~a" (quotient n 12) (two (add1 (remainder n 12)))))))
  (define (two n) (if (< n 10) (format "0~a" n) (format "~a" n)))
  (define (calendar-view sort)
    (define days (signal-map (lambda (s m)
                               (define dates (filter (lambda (f) (equal? "date" (part-type f))) (if (store-thing s sort) (fields-of s sort) '())))
                               (list m (and (pair? dates) #t)
                                     (for*/fold ([h (hash)]) ([c (in-list (reverse (cards-of s sort)))] [f (in-list dates)] #:when (string-prefix? (format "~a" (stored c f)) m))
                                       (hash-update h (stored c f) (lambda (l) (cons (list (thing-id c) (card-title s (thing-id c)) (name-of f)) l)) '()))))
                             state month))
    (column #:grow 1 #:padding 16 #:gap 10
            (row #:gap 8 #:align 'center
                 (icon-button 'chevron-left #:name "Previous month" #:action (lambda () (move-month! -1)))
                 (text (signal-map (lambda (m) (match (string-split (day-text (string-append m "-01")) " ") [(list _ _ name year) (format "~a ~a" name year)])) month) #:style-class 'subtitle #:width 160 #:align 'center #:live 'polite)
                 (icon-button 'chevron-right #:name "Next month" #:action (lambda () (move-month! 1))))
            (signal-view days #:grow 1
                         (lambda (v)
                           (match-define (list m any? by-day) v)
                           (define first-day (date->days (string-append m "-01")))
                           (define blanks (modulo (+ 3 first-day) 7))          ; 0 is Sunday
                           (define n (for/last ([i (in-range 28 32)] #:when (string-prefix? (days->date (+ first-day i -1)) m)) i))
                           (define weeks (ceiling (/ (+ blanks n) 7)))
                           (cond
                             [(not any?) (secondary "These cards have no field that holds a date. Draw one, or ask for it below.")]
                             [else
                              (grid #:columns (for/list ([_ 7]) (fr 1)) #:rows (cons auto (for/list ([_ weeks]) (fr 1))) #:row-gap 4 #:column-gap 4 #:grow 1
                                    (for/list ([w '("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat")] [i (in-naturals)]) (text w #:style-class 'secondary #:grid-row 0 #:grid-column i))
                                    (for/list ([i (in-range n)])
                                      (define day (days->date (+ first-day i)))
                                      (column #:grid-row (add1 (quotient (+ blanks i) 7)) #:grid-column (remainder (+ blanks i) 7) #:gap 2 #:padding 6 #:align 'stretch #:clip-children? #t
                                              #:backdrop (ground #:fill 'surface #:line (if (equal? day (today)) 'accent 'stroke) #:radius 4)
                                              (text (number->string (add1 i)) #:font (if (equal? day (today)) 'body-strong 'caption))
                                              (for/list ([c (in-list (hash-ref by-day day '()))])
                                                (button (second c) #:name (format "~a, ~a ~a" (second c) (third c) (day-text day)) #:style-class 'subtle #:font 'caption #:presents (store-thing (now) (first c)) #:padding-x 4 #:min-width 0 #:action (lambda () (signal-set! seen-as 'card) (go! (first c))))))))])))))

  ;; ---- the parts of the window
  (define middle
    (signal-view seen-as #:grow 1
                 (lambda (v)
                   (case v
                     [(table) (signal-view (signal-map (lambda (s id) (and id (cons id (map (lambda (f) (cons (thing-id f) (part-type f))) (if (store-thing s id) (fields-of s id) '()))))) state sort-here) #:grow 1 (lambda (v) (if v (table-view (car v)) (text ""))))]
                     [(desk) (desk-view)]
                     [(ask) (ask-view state asked today #:on-keep (lambda (q words) (change! "Keep a question" (lambda (s) (keep-question s words q)))) #:on-forget (lambda (id) (change! "Forget a question" (lambda (s) (remove-thing s id)))))]
                     [(calendar) (signal-view sort-here #:grow 1 (lambda (id) (if id (calendar-view id) (text ""))))]
                     [else
                      (signal-view face #:grow 1
                                   (lambda (f)
                                     (match f
                                       [(list id b? parts ghosts)
                                        (scroll-area #:grow 1 #:name "Card" #:key (list id b?)
                                                     (column #:padding 16 #:gap 12 #:align 'stretch
                                                             (if b? (build-view id) (use-view id parts ghosts))
                                                             (and (not b?) (null? parts) (null? ghosts)
                                                                  (secondary "This card is empty. Turn on Build and draw on it, or say below what you need."))))]
                                       [_ (column #:padding 24 #:gap 12 (text "No card is left.") (row (button "New Card" #:action new-card!)))])))]))))
  (define palette
    (reveal #:open? (signal-map (lambda (b? v) (and b? (eq? v 'card))) build? seen-as)
            (row #:padding 8 #:gap 8 #:align 'center
                 (text "Draw" #:style-class 'secondary)
                 (segmented (map first tools) #:name "Tool" #:label (lambda (t) (second (assoc t tools))) #:selected tool #:on-change (lambda (t) (signal-set! tool t)))
                 (text (signal-map (lambda (t) (cond [(not t) "Drag a part to move it, or its corners to size it."] [(equal? t "ink") "Draw with the pencil. Each stroke is a part."] [else "Press on the card where it goes, or drag its size."])) tool) #:style-class 'secondary #:grow 1))))
  ;; While a card is used, the side shows what is proposed or what was done when one asks for it, and else leaves its room to the card.
  (define side-open? (signal-map (lambda (b? v) (or b? (not (eq? v 'settings)))) build? side))
  (define side-panel
    (column #:width 330 #:padding 12 #:gap 10 #:visible? side-open?
            (row #:gap 8 #:align 'center
             (signal-view (signal-map (lambda (w s b?) (cons (+ (length w) (length (waiting-facts s))) b?)) waiting state build?) #:grow 1
                         (lambda (v) (define n (car v)) (segmented (if (cdr v) '(settings suggestions steps) '(suggestions steps)) #:name "Side" #:selected side #:on-change (lambda (v) (leave-text!) (signal-set! side v)) #:label (lambda (v) (case v [(settings) "Settings"] [(suggestions) (if (= n 0) "Proposed" (format "Proposed (~a)" n))] [else "Steps"])))))
             (icon-button 'dismiss #:name "Close the side" #:visible? (signal-map not build?) #:action (lambda () (leave-text!) (signal-set! side 'settings))))
            (signal-view side #:grow 1 (lambda (v) (case v [(steps) (history)] [(suggestions) (scroll-area #:grow 1 #:name "Proposed" (column #:align 'stretch #:padding 2 (suggestions)))] [else (scroll-area #:grow 1 #:name "Settings" (column #:align 'stretch #:padding 2 (settings)))])))))

  ;; ---- what a script says and asks, under the toolbar
  (define (bar kind . parts) (row #:gap 10 #:padding 10 #:align 'center #:live 'polite #:backdrop (ground #:fill 'surface #:line kind #:radius 6) (icon (case kind [(error) 'error-circle] [(caution) 'warning] [else 'info]) #:foreground kind) parts))
  (define (band-view b)
    (define (dismiss) (icon-button 'dismiss #:name "Close this" #:action (lambda () (signal-set! band #f))))
    (define (never-mind words) (button words #:action (lambda () (signal-set! band #f) (say! "Nothing was changed."))))
    (match b
      [(says words) (bar 'accent (text words #:wrap? #t #:grow 1) (dismiss))]
      [(fails words part) (bar 'error (text words #:wrap? #t #:grow 1) (and part (button "Show the Script" #:action (lambda () (signal-set! band #f) (show-part! part)))) (dismiss))]
      [(waits j answers (? asks? q))
       (define answer (signal ""))
       (define (ok) (answer! j answers q (signal-peek answer)))
       (define question-field (text-field answer #:name (asks-question q) #:width 220 #:on-change (lambda (t) (signal-set! answer t)) #:on-enter (lambda (_) (ok))))
       (focus! question-field window)
       (bar 'accent (text (asks-question q) #:wrap? #t #:grow 1) question-field (button "OK" #:style-class 'accent #:action ok) (never-mind "Cancel"))]
      [(waits j answers (? wants? w))
       (define target (wants-target w))
       (define fetch? (eq? 'fetch (wants-kind w)))
       (define words
         (case (wants-kind w)
           [(write) (format "~a wants to write the file ~a.~a" (job-label j) (path->string (build-path (folder) target)) (if (file-exists? (build-path (folder) target)) " It takes the place of the one that is there." ""))]
           [(read) (format "~a wants to read the file ~a." (job-label j) (path->string (build-path (folder) target)))]
           [else (format "~a wants to fetch ~a. Whoever runs ~a sees that address, with all that is in it." (job-label j) target (address-host target))]))
       (define (allow! always?) (lambda () (when always? (hash-set! allowed (grant w) #t)) (signal-set! band #f) (obtain! j answers w)))
       (bar 'caution (text words #:wrap? #t #:grow 1) (button "Allow Once" #:action (allow! #f)) (button (if fetch? (format "Allow ~a until I Close" (address-host target)) "Allow This File until I Close") #:action (allow! #t)) (never-mind "No"))]
      [(fetches j) (bar 'accent (text (format "~a is fetching…" (job-label j)) #:grow 1) (never-mind "Stop"))]
      [_ (text "" #:height 0)]))
  (define band-place (signal-view band #:visible? (signal-map (lambda (b) (and b #t)) band) band-view))

  ;; ---- one line for both: a line of script runs at once, and anything else is asked of the helper
  (define meant
    (signal-map (lambda (s h t)
                  (define words (string-trim t))
                  (define r (read-script words 'button))
                  (cond [(string=? "" words) '(none "Type a line of script, such as: show today. Or say what you need.")]
                        [(script? r)
                         (define w (and h (card-sort s h) (script-trouble s (thing "line" 'part (hasheq 'what "button" 'on h 'script words)))))
                         (if w (list 'wrong (trouble-words w)) '(run "Return runs this on the card."))]
                        [(regexp-match? #px"^(?i:set|let|if|for each|new|go|show|save|read file|fetch|delete this|stop)\\b" words) (list 'wrong (trouble-words r))]
                        [else '(ask "Return asks for this. You will see what is proposed, and nothing changes before you accept it.")]))
                state here typed))
  (define (enter!)
    (define words (string-trim (signal-peek typed)))
    (case (first (signal-peek meant))
      [(run) (define r (read-script words 'button))
             (settle!)
             (signal-set! typed "")
             (if (signal-peek here) (run! (job (signal-peek here) (block-acts (first (script-blocks r))) (format "“~a”" words) #f #t)) (say! "There is no card to run this on."))]
      [(ask) (signal-set! request words) (ask-helper!)]
      [else (void)]))
  (define entry (text-field typed #:name "Say or do" #:grow 1 #:placeholder "Add a due date and warn me a week before" #:on-change (lambda (t) (signal-set! typed t)) #:on-enter (lambda (_) (enter!))))
  (define foot
    (column #:gap 6 #:padding 12 #:backdrop (ground #:fill 'surface #:radius 0)
            (row #:gap 8 #:align 'center entry
                 (button (signal-map (lambda (m) (if (eq? 'ask (first m)) "Ask" "Run")) meant) #:style-class 'accent
                         #:enabled? (signal-map (lambda (m h?) (cond [h? (off-because "The helper is at work")] [(memq (first m) '(run ask)) #t] [else (off-because (second m))])) meant helping?)
                         #:action enter!))
            (text (signal-map second meant) #:foreground (signal-map (lambda (m) (if (eq? 'wrong (first m)) 'error 'text-2)) meant) #:wrap? #t)))

  ;; ---- assistants: programs of their own, which come in by a door and can only read and propose
  (define (read-stack _input _caller) (hash-set* (stack->jsexpr (now) (signal-peek request)) 'today (today) 'slips (slips->jsexpr (now) (signal-peek given))))
  (define (take-fact input _caller)
    (define slip (hash-ref input 'slip))
    (define r (cond [(not (member slip (signal-peek given))) "The person gave you no such slip to read."] [(>= (length (waiting-facts (now))) 200) "Too much is waiting already. The person has to answer first."]
                    [else (propose-fact (now) slip (hash-ref input 'field) (hash-ref input 'value) (hash-ref input 'words) #:author (called-author (current-author)))]))
    (cond [(string? r) r] [else (change! "Propose a fact" (lambda (_) r)) (unless (signal-peek build?) (signal-set! side 'suggestions)) "proposed"]))
  (define (give-to-read! ids)
    (stop-writing!)
    (signal-update! given (lambda (l) (remove-duplicates (append l ids))))
    (cond [(signal-peek standing-door) (say! "Your assistant can read ~a now. Tell it to look at Cardstock's slips." (if (null? (cdr ids)) "this slip" (format "these ~a slips" (length ids))))]
          [else (signal-set! request "") (ask-helper!)]))
  (define most-waiting 40)
  (define ((take-proposal label f) input _caller)
    (define before (map thing-id (proposals (now))))
    (define r (if (>= (length (proposals (now))) most-waiting) "Too much is waiting already. The person has to answer first." (f (now) (lambda (k [none ""]) (hash-ref input k none)) (called-author (current-author)))))
    (cond [(string? r) r] [else (change! label (lambda (_) r)) (unless (signal-peek build?) (signal-set! side 'suggestions))
                (define new (findf (lambda (p) (not (member (thing-id p) before))) (proposals (now))))
                (define wrong (and new (proposal-trouble (now) new)))
                (if wrong (format "proposed, but it can't be accepted as things are: ~a" wrong) "proposed")]))
  (define operations
    (list (door-operation read-tool read-stack) (door-operation fact-tool take-fact)
          (door-operation part-tool (take-proposal "Propose a part" (lambda (s get by) (propose-part s (get 'on) (get 'what) (get 'name) (get 'why) #:author by #:type (get 'type "text") #:choices (get 'choices '()) #:formula (get 'formula) #:script (get 'script)))))
          (door-operation script-tool (take-proposal "Propose a script" (lambda (s get by) (propose-script s (get 'on) (get 'old) (get 'new) (get 'why) #:author by))))))
  (define (open-to-assistants directory) (open-door (list window) #:name door-name #:directory directory #:without left-out #:operations operations))
  (define (ask-helper!)
    (cond
      [(signal-peek helping?) (void)]
      [(signal-peek standing-door) (signal-set! typed "") (say! "Your assistant can read this now. Tell it to look at Cardstock.")]
      [else
       (define (all-waiting) (+ (length (proposals (now))) (length (waiting-facts (now)))))
       (define before (all-waiting))
       (define folder (make-temporary-directory "cardstock-~a"))
       (define door (open-to-assistants folder))
       (define finished (signal #f))
       (signal-observe! finished
         (lambda (code)
           (door-close! door)
           (delete-directory/files folder #:must-exist? #f)
           (signal-set! helping? #f)
           (define n (- (all-waiting) before))
           (cond [(not (eqv? 0 code)) (say! "The helper stopped with an error.")]
                 [(> n 0) (signal-set! typed "") (signal-set! side 'suggestions) (say! "~a for you at the right." (if (= n 1) "One proposal waits" (format "~a proposals wait" n)))]
                 [else (say! (if (string=? "" (signal-peek request)) "The built-in helper found nothing here that it knows. A real assistant can come in with Let an Assistant In." "The built-in helper knows only a few sentences, and not this one. A real assistant can come in with Let an Assistant In."))])))
       (signal-set! helping? #t)
       (say! "The helper is reading the stack…")
       (thread (lambda ()
                 (define-values (p out in _err) (subprocess #f #f (current-error-port) (find-exe) helper-program (path->string folder)))
                 (close-output-port in)
                 (subprocess-wait p)
                 (close-input-port out)
                 (signal-post! finished (subprocess-status p))))
       (void)]))
  (define let-in
    (action 'let-in "&Let an Assistant In" #:icon 'chat #:checked? (signal-map (lambda (d) (and d #t)) standing-door)
            #:run (lambda ()
                    (define d (signal-peek standing-door))
                    (cond [d (door-close! d) (signal-set! standing-door #f) (say! "No assistant can read this now.")]
                          [else (signal-set! standing-door (open-to-assistants (door-directory)))
                                (signal-set! band (says (format "An assistant on this computer can now read this stack, all of it, and propose. It can change nothing. For Claude Code, once: claude mcp add cardstock -- racket ~a" (path->string assistant-program))))]))))

  ;; ---- what a person can do in the window
  (define (step-by-step! f) (leave-text!) (set! changed '()) (put-work! (f (signal-peek all))))
  (define undo (action-with (work-undo-action all #:move step-by-step!) #:icon 'arrow-undo #:edit 'undo))
  (define redo (action-with (work-redo-action all #:move step-by-step!) #:icon 'arrow-redo #:edit 'redo))
  (define (flip!) (settle!) (stop-writing!) (leave-text!) (with-transaction (signal-set! chosen #f) (signal-set! tool #f) (when (null? (signal-peek waiting)) (signal-set! side 'settings)) (signal-set! seen-as 'card) (signal-update! build? not)))
  (define build (action 'build "&Build" #:icon 'edit #:keys '((meta #\b)) #:checked? build? #:run flip!))
  (define show-steps (action 'steps "&Steps" #:icon 'clock #:checked? (signal-map (lambda (v) (eq? v 'steps)) side) #:run (lambda () (leave-text!) (signal-update! side (lambda (v) (if (eq? v 'steps) 'settings 'steps))))))
  (define previous (action 'previous "&Previous Card" #:icon 'chevron-left #:keys '((meta alt left)) #:run (lambda () (go-to! 'previous))))
  (define next (action 'next "&Next Card" #:icon 'chevron-right #:keys '((meta alt right)) #:run (lambda () (go-to! 'next))))
  (define go-back (action 'back "&Back" #:keys '((meta #\[)) #:enabled? (signal-map pair? back) #:run (lambda () (go-to! 'back))))
  (define new-one (action 'new-card "New &Card" #:icon 'add #:keys '((meta shift #\n)) #:run new-card!))
  (define delete-one (action 'delete-this-card "&Delete Card" #:enabled? (signal-map (lambda (h) (and h #t)) here) #:run (lambda () (do! delete-card (signal-peek here)))))
  (define say-or-do (action 'say "&Say or Do" #:keys '((meta #\l)) #:run (lambda () (focus! entry window))))
  (define conflicts (signal '()))
  (define bring-in
    (action 'bring-in "Bring In Another &Copy…"
            #:run (lambda ()
                    (choose-file window 'open #:filters '(("Stacks" ("json")))
                                 (lambda (paths) (when paths (bring-in! (first paths))))))))
  (define (bring-in! path)
    (define other (with-handlers ([exn:fail? exn-message]) (read-stack-file path)))
    (cond
      [(string? other) (signal-set! band (fails other #f))]
      [(not (for/or ([id (in-hash-keys (work-value other))]) (hash-has-key? (now) id))) (signal-set! band (fails "This is another stack, and no copy of this one." #f))]
      [else
       (settle!) (leave-text!)
       (define-values (s n both) (bring-together (signal-peek all) other))
       (hash-clear! allowed)                         ; what came in was not here when something was allowed
       (define-values (_base name _dir?) (split-path path))
       (change! (format "Bring in ~a" name) (lambda (_) (without-loose s)))
       (signal-set! clashes both)
       (when (pair? both) (signal-set! side 'suggestions))
       (signal-set! band (says (format "~a in the other copy.~a" (if (= n 1) "One step was new" (format "~a steps were new" n))
                                       (if (null? both) "" " Both copies changed the same thing in different ways. What is here stays unless you take the other, at the right."))))]))
  (define without-steps (action 'without-steps "Save a Copy Without History…" #:run (lambda () (document-save-copy! file #:content work-forget-steps))))
  (define file
    (document all #:new (lambda () (new-work (new-stack))) #:read read-stack-file #:write write-work! #:same? (lambda (a b) (equal? (work-value a) (work-value b))) #:file-name "Stack.json" #:filters '(("Stacks" ("json")))
              #:show! (lambda (s)
                        (new-step!) (leave-text!) (hash-clear! allowed) (set! changed '())
                        (with-transaction (signal-set! all s) (signal-set! clashes '()) (signal-set! given '()) (signal-set! asked no-question) (signal-set! lifted '()) (signal-set! writing #f) (signal-set! planned #f) (signal-set! back '()) (signal-set! chosen #f) (signal-set! band #f) (signal-set! build? #f) (signal-set! seen-as 'card) (signal-set! here (first-card (work-value s))))
                        (when (signal-peek here) (opened! (signal-peek here))))
              #:on-saved (lambda (_) (new-step!))))
  (define titles (signal-map (lambda (s h) (cond [(and h (card-sort s h)) => (lambda (t) (define ids (map thing-id (cards-of s (thing-id t)))) (format "~a ~a of ~a" (name-of t) (add1 (or (index-of ids h) 0)) (length ids)))] [else ""])) state here))
  (define kinds (signal-map (lambda (s) (map (lambda (t) (cons (thing-id t) (name-of t))) (sorts s))) state))
  (define window
    (open-document-window file
      (column #:commands commands
       (toolbar #:name "Stack" previous next new-one 'separator undo redo 'separator show-steps let-in)
       (row #:padding 8 #:gap 12 #:align 'center
            (segmented '(#f #t) #:name "Use or build" #:label (lambda (b?) (if b? "Build" "Use")) #:selected build? #:on-change (lambda (b?) (unless (eq? b? (signal-peek build?)) (flip!))))
            (segmented '(desk card table calendar ask) #:name "Show as" #:label (lambda (v) (string-titlecase (symbol->string v))) #:selected seen-as
                       #:on-change (lambda (v) (settle!) (stop-writing!) (leave-text!) (unless (eq? v 'desk) (signal-set! planned #f)) (unless (eq? v 'card) (signal-set! build? #f)) (when (says? (signal-peek band)) (signal-set! band #f)) (signal-set! seen-as v)))
            (signal-view kinds (lambda (ks) (if (> (length ks) 1)
                                                (choice (map car ks) #:name "Kind of card" #:label (lambda (id) (cdr (assoc id ks))) #:selected sort-here
                                                        #:on-change (lambda (id) (define cs (cards-of (now) id)) (if (pair? cs) (go! (thing-id (first cs))) (new-card-of! (store-thing (now) id)))))
                                                (text ""))))
            (text titles #:style-class 'secondary #:grow 1))
       palette
       (row #:grow 1
            (column #:grow 1 (column #:padding 8 #:align 'stretch #:visible? (signal-map (lambda (b) (and b #t)) band) band-place) middle foot)
            side-panel)
       (row #:padding 6 #:gap 12 (text said #:live 'polite #:grow 1 #:style-class 'secondary) (hint-line #:width 260)))
      #:width 1180 #:height 820
      #:on-close (lambda () (define d (signal-peek standing-door)) (when d (door-close! d)))))
  (signal-observe! arrived (lambda (thunk) (when thunk (thunk))))
  (set-menu-bar!
   (menu-bar (bar-menu "&File" (document-menu file) menu-separator bring-in without-steps)
             (bar-menu "&Edit" undo redo menu-separator (edit-menu #:commands '(cut copy paste select-all)))
             (bar-menu "&Card" new-one delete-one menu-separator previous next go-back menu-separator build show-steps)
             (bar-menu "&Help" say-or-do let-in)))
  (if path (document-open! file path) (when (and (signal-peek here) (eq? 'card first-seen)) (opened! (signal-peek here))))
  (cardstock window all here build? band helping? file go! standing-door seen-as))
;; A step can't be taken back when a card or a part would be left without what it belongs to, and a file with such a one is refused
(define (new-work stack) (work stack #:check stack-fault))
(define (read-stack-file path) (read-work path #:check stack-fault))

(module+ main
  (require racket/cmdline)
  (define sample? #f)
  (define desk? #f)
  (define ask? #f)
  (define path (command-line #:program "cardstock" #:once-each [("--sample") "Open a cut list for a small workshop" (set! sample? #t)] [("--desk") "Open a desk with slips on it" (set! desk? #t)] [("--ask") "Open a shop's customers and repairs, to ask about them" (set! ask? #t)] #:args ([file #f]) file))
  (set-app-name! "Cardstock")
  (void (call-now (lambda () (cond [ask? (open-cardstock path #:stack (sample-shop (today-now)) #:show 'ask)] [desk? (open-cardstock path #:stack (sample-desk) #:show 'desk)] [sample? (open-cardstock path #:stack (sample-stack (today-now)))] [else (open-cardstock path)]))))
  (wait-for-windows))
