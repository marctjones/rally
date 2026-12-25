#lang racket/base
;; What a console shows (#350): the text that was printed and entered, the prompt, and the line that is being typed. It is one
;; document of the text package, held in a signal, and this module is the only one that changes what is above the prompt.
;; console.rkt shows it, and says for a program's author what each of these does.
;;
;;   the text:  [printed and entered ...][a line break, when that ends inside a line][prompt][what is being typed]
;;              0                        out                                                 input               end
;;
;; Two of the document's fields go with it: `place`, where out and input are, and `looks`, the styles and pictures of what
;; is above. A filter keeps a person's edits to what is after input.
;;
;; Output comes from any thread. A writer only adds to a queue, which takes no lock, and posts to the interface's thread when
;; the queue was empty; that thread takes all there is as one change. A writer never waits, since the one that prints may be
;; the thread that would have to empty the queue. In its place the queue forgets what the limit would drop from the text
;; anyway, so a program that prints without end takes no more room than the text does.
(require racket/contract/base racket/list racket/match racket/pretty
         "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/editor.rkt" (only-in "../../rally/element.rkt" invoke-callback) "../words.rkt")
(define inline/c (or/c inline-image? inline-view?))
(define style/c (or/c #f symbol? text-style?))
(define shown-text/c (and/c string? (not/c "") (lambda (s) (not (regexp-match? #rx"[\r\n]" s)))))
(define prompt/c (or/c #f shown-text/c))
(provide
 (contract-out
  [make-transcript (->* () (#:prompt prompt/c #:on-enter (or/c #f (-> string? any)) #:complete? (-> string? any/c)
                            #:history (listof string?) #:limit exact-positive-integer?
                            #:show (-> any/c (or/c #f string? inline/c)))
                        transcript?)]
  [transcript? (-> any/c boolean?)]
  [transcript-output (-> transcript? output-port?)]
  [transcript-error-output (-> transcript? output-port?)]
  [transcript-input (-> transcript? input-port?)]
  [transcript-add! (->* (transcript? (or/c string? inline/c)) (#:style style/c #:text shown-text/c) void?)]
  [transcript-value! (->* (transcript? any/c) (#:style style/c) void?)]
  [transcript-clear! (-> transcript? void?)]
  [transcript-enter! (-> transcript? string? any)]
  [transcript-text (-> transcript? string?)]
  [transcript-history (-> transcript? signal?)]
  [value-content (-> any/c (or/c #f string? inline/c))]
  ;; for console.rkt
  [transcript-document (-> transcript? signal?)]
  [transcript-prompt (-> transcript? prompt/c)]
  [transcript-input-start (-> transcript? exact-nonnegative-integer?)]
  [transcript-watch! (-> transcript? (-> (-> any)) (-> void?))]
  ;; for scripting.rkt, asked while on-enter runs: several lines, or a long one, went into the entry in one edit, as by a paste or a drop
  [transcript-pasted? (-> transcript? boolean?)]
  [transcript-edited! (-> transcript? editor-state? transaction? any)]
  [transcript-keymap (-> transcript? text-keymap/c text-keymap/c)]))

;; document: a signal. out-port, error-port, in-port, to-in: its ports, and the other end of in-port. waiting: a box of what was
;; written and is not in the text yet. news: a signal posted to when there is some. watchers: see transcript-watch!.
;; pasted?: whether part of what is being typed came at once and was more than a person sees at a glance (transcript-pasted?).
;; by-hand: the entries of the history that the person typed here; the strings themselves, held weakly. One that was pasted, or came
;; with the history, and is more than one sees at a glance counts as pasted when Up brings it back.
;; browsing: while Up and Down go through the history, a draft, else #f.
(struct transcript (document prompt on-enter complete? history limit show waiting news in-port to-in
                    by-hand [out-port #:mutable] [error-port #:mutable] [watchers #:mutable] [browsing #:mutable] [pasted? #:mutable]))
;; What was typed when Up was first pressed, and whether it counted as pasted. at: the entry that shows, 0 the newest
(struct draft (at typed pasted?))

(define prompt-style (text-style #:color 'text-2))
(define error-style (text-style #:color 'error))
(define object-character "\uFFFC")     ; what stands in the text for a picture
(define characters-in-a-line 200)      ; the limit is for lines; this many times as many characters is the limit for long ones
(define history-kept 1000)

(define (make-transcript #:prompt [prompt "> "] #:on-enter [on-enter #f] #:complete? [complete? (lambda (s) #t)]
                         #:history [history '()] #:limit [limit 5000] #:show [show value-content])
  (define news (signal #f #:equal? eq?))
  (define-values (in to-in) (make-pipe #f 'console 'console))
  (define t
    (transcript (signal (first-document prompt) #:equal? eq?) prompt on-enter complete?
                (signal (if (> (length history) history-kept) (take history history-kept) history))
                limit show (box nothing-waiting) news in to-in (make-weak-hasheq) #f #f '() #f #f))
  (set-transcript-out-port! t (writing-to t #f))
  (set-transcript-error-port! t (writing-to t error-style))
  (signal-observe! news (lambda (_) (take-waiting! t)))
  t)
(define transcript-output transcript-out-port)
(define transcript-error-output transcript-error-port)
(define transcript-input transcript-in-port)
(define (transcript-input-start t) (input-of (signal-peek (transcript-document t))))
(define (transcript-text t) (editor-state-string (signal-peek (transcript-document t))))

;; ---- the document -----------------------------------------------------------------------------------

(struct place (out input))
(define set-place (effect-type 'console-place))     ; a place; an edit that has it is this module's own
(define add-looks (effect-type 'console-looks))     ; decorations, where they are after the edit
(define entered (effect-type 'console-entered))     ; the string that was entered
(define (effect-value-of tr type)
  (for/first ([e (in-list (transaction-effects tr))] #:when (effect-of? e type)) (effect-value e)))

(define place-field
  (state-field 'console-place #:init (place 0 0)
               ;; a person's edits are after both
               #:update (lambda (old tr new) (or (effect-value-of tr set-place) old))))
(define looks-field
  (state-field 'console-looks #:init empty-decoration-set
               #:update (lambda (old tr new)
                          (apply decoration-set-add (decoration-set-map old (transaction-changes tr))
                                 (or (effect-value-of tr add-looks) '())))))
(define (place-of d) (state-field-ref d place-field))
(define (input-of d) (place-input (place-of d)))
(define (typed-in d) (rope-ref-string (editor-state-text d) (input-of d) (editor-state-length d)))

;; What is kept of a document but its undo, which starts anew with each entry: what was entered cannot be taken back.
(define (parts-of prompt)
  (list place-field looks-field
        (decoration-provider 'console (lambda (d) (state-field-ref d looks-field)))
        (transaction-filter 'console (if prompt only-typing (lambda (d tr) (and (or (own? tr) (not (transaction-doc-changed? tr))) tr))))))
(define (with-undo prompt) (cons (history-extension) (parts-of prompt)))
(define (forget-undo d prompt) (state-reconfigure (state-reconfigure d (parts-of prompt)) (with-undo prompt)))

(define (first-document prompt)
  (define d (make-editor-state "" #:extensions (with-undo prompt)))
  (if prompt
      (apply-transaction d (own-transaction d (list (list 0 0 prompt)) (place 0 (string-length prompt)) (prompt-looks prompt 0)))
      d))
(define (prompt-looks prompt at)
  (if prompt (list (style-range at (+ at (string-length prompt)) prompt-style)) '()))

(define (own-transaction d changes where looks #:entered [s #f] #:caret [caret #f])
  (make-transaction d #:changes changes #:selection (and caret (selection-cursor caret))
                    #:effects (append (list (effect set-place where) (effect add-looks looks)) (if s (list (effect entered s)) '()))
                    #:annotations (list (cons add-to-history-annotation #f) (cons user-event-annotation 'console))))
(define (own? tr) (and (effect-value-of tr set-place) #t))

;; A person's edit, held to what is after the prompt. What is typed or pasted further up goes to the end, and of a range that
;; begins further up only what is after the prompt goes. #f when nothing is left of it.
(define (only-typing d tr)
  (define input (input-of d))
  (define end (editor-state-length d))
  (define ranges (changes-replacements (transaction-changes tr)))
  (define event (transaction-annotation tr user-event-annotation))
  (cond
    [(or (own? tr) (andmap (lambda (r) (>= (first r) input)) ranges)) tr]
    [(memq event '(undo redo)) #f]
    [else
     (define kept
       (append*
        (for/list ([r (in-list ranges)])
          (match-define (list from to s) r)
          (cond [(>= from input) (list r)]
                [(> to input) (list (list input to s))]
                [(string=? s "") '()]
                [else (list (list end end s))]))))
     (and (pair? kept)
          (make-transaction
           d #:changes kept
           #:selection (and (transaction-selection tr)
                            (if (null? (cdr kept))
                                (selection-cursor (+ (first (car kept)) (string-length (third (car kept)))))
                                (selection-cursor (changes-new-length (changes end kept)))))
           #:annotations (for*/list ([a (in-list (list user-event-annotation time-annotation source-annotation))]
                                     [v (in-value (transaction-annotation tr a))] #:when v)
                           (cons a v))))]))

;; ---- showing a change ---------------------------------------------------------------------------------

;; watch is called before the text is changed by anything but a view's own edit, and gives what to call after it.
(define (transcript-watch! t watch)
  (set-transcript-watchers! t (cons watch (transcript-watchers t)))
  (lambda () (set-transcript-watchers! t (remq watch (transcript-watchers t)))))
(define (change! t d)
  (define afters (for/list ([watch (in-list (transcript-watchers t))]) (watch)))
  (signal-set! (transcript-document t) d)
  (for ([after (in-list afters)]) (after)))

;; ---- entering ---------------------------------------------------------------------------------------

;; s is entered: it stays above, with its prompt, and a new prompt is under it. typed?: s is what is being typed, all of it;
;; otherwise it goes in above that, which stays as it is.
(define (entering t d s typed?)
  (define prompt (transcript-prompt t))
  (define input (input-of d))
  (define out (+ input (string-length s) 1))
  (define next (+ out (string-length prompt)))
  (define at (if typed? (editor-state-length d) input))
  (own-transaction d (list (list at at (string-append (if typed? "" s) "\n" prompt))) (place out next) (prompt-looks prompt out)
                   #:entered s #:caret (and typed? next)))

;; A view changed the text. An entry that the history brought says itself what it counts as (browse!).
(define (transcript-edited! t d tr)
  (define s (effect-value-of tr entered))
  (unless (or (own? tr) (eq? (transaction-annotation tr user-event-annotation) 'history))
    (cond [(string=? (typed-in d) "") (set-transcript-pasted?! t #f)]
          [(ormap (lambda (r) (much? (third r))) (changes-replacements (transaction-changes tr))) (set-transcript-pasted?! t #t)]))
  (signal-set! (transcript-document t) (if s (forget-undo d (transcript-prompt t)) d))
  (when s (deliver! t s)))

;; More than a glance shows: long, on several lines, or with a gap that may push the rest out of sight. A new line and the spaces that
;; begin it are typed with one key.
(define (much? inserted)
  (or (> (string-length inserted) 200)
      (regexp-match? #px"[\n\v\f\r\u85\u2028\u2029]\\s*\\S|\\S.*[\n\v\f\r\u85\u2028\u2029]" inserted)
      (regexp-match? #px"(?:\\p{Zs}|\t){16,}\\S|\\S(?:\\p{Zs}|\t){16,}" inserted)))

(define (transcript-enter! t given)
  (unless (transcript-prompt t) (raise-arguments-error 'transcript-enter! "a transcript with no prompt takes no input" "transcript" t))
  (define s (line-breaks given))
  (define d (signal-peek (transcript-document t)))
  (change! t (forget-undo (apply-transaction d (entering t d s #f)) (transcript-prompt t)))
  ;; what is being typed stays, and goes on counting as what it did
  (define pasted? (transcript-pasted? t))
  (set-transcript-pasted?! t #f)
  (dynamic-wind void (lambda () (deliver! t s #:typed? #f)) (lambda () (set-transcript-pasted?! t pasted?))))

(define (deliver! t s #:typed? [typed? #t])
  (define history (transcript-history t))
  (define before (signal-peek history))
  (set-transcript-browsing! t #f)
  (unless (or (regexp-match? #px"^\\s*$" s) (and (pair? before) (string=? s (car before))))
    (when (and typed? (not (transcript-pasted? t))) (hash-set! (transcript-by-hand t) s #t))
    (signal-set! history (cons s (if (< (length before) history-kept) before (take before (sub1 history-kept))))))
  (define on-enter (transcript-on-enter t))
  (cond [on-enter (on-enter s)]
        [else (write-string s (transcript-to-in t)) (newline (transcript-to-in t))])
  (set-transcript-pasted?! t #f)
  (void))

;; ---- keys -------------------------------------------------------------------------------------------

;; keymap with the commands that a console has another of its own for. They go with the command, not with the key, so
;; Control-P goes through the history on a Mac, as Up does.
(define (transcript-keymap t keymap)
  (define own (hasheq 'new-line (enter-command t) 'up (up-command t) 'down (down-command t) 'row-start row-start-command))
  (define mine (for/hash ([(key command) (in-hash keymap)]) (values key (if (symbol? command) (hash-ref own command command) command))))
  (if (hash-has-key? mine '(shift enter)) mine (hash-set mine '(shift enter) 'new-line)))

(define (usual name c) ((hash-ref text-commands name) c))
(define (caret-of c) (text-view-state-caret (view-context-state c)))
(define (typing? c) (>= (caret-of c) (input-of (view-context-document c))))

;; Further up, where nothing can be typed, Return only goes back to what is being typed.
(define ((enter-command t) c)
  (define d (view-context-document c))
  (define s (typed-in d))
  (cond [(not (typing? c)) (view-move (view-context-state c) (editor-state-length d) 'before)]
        [(invoke-callback #:default #t (transcript-complete? t) s) (entering t d s #t)]
        [else (usual 'new-line c)]))

(define (one-caret? c) (= 1 (selection-count (text-view-state-selection (view-context-state c)))))

;; Up goes through what is typed first, when that is several lines, and then through the history.
(define ((up-command t) c)
  (define r (usual 'up c))
  (if (and (typing? c) (one-caret? c) (not (view-context-extend? c)) (text-view-state? r)
           (< (text-view-state-caret r) (input-of (view-context-document c))))
      (browse! t c 1)
      r))
(define ((down-command t) c)
  (define text (editor-state-text (view-context-document c)))
  (if (and (transcript-browsing t) (typing? c) (one-caret? c) (not (view-context-extend? c))
           (= (rope-offset->line text (caret-of c)) (rope-line-count text)))
      (browse! t c -1)
      (usual 'down c)))
;; The entry `by` further back in place of what is typed; what was typed first is the one before the newest, at -1.
(define (browse! t c by)
  (define d (view-context-document c))
  (define entries (signal-peek (transcript-history t)))
  (define now (or (transcript-browsing t) (draft -1 (typed-in d) (transcript-pasted? t))))
  (define next (+ (draft-at now) by))
  (cond
    [(< -2 next (length entries))
     (define entry (and (>= next 0) (list-ref entries next)))
     (set-transcript-browsing! t (and entry (struct-copy draft now [at next])))
     (set-transcript-pasted?! t (if entry (and (much? entry) (not (hash-ref (transcript-by-hand t) entry #f))) (draft-pasted? now)))
     (view-replace c (or entry (draft-typed now)) #:from (input-of d) #:to (editor-state-length d) #:event 'history)]
    [else #t]))
;; The start of a row that begins with the prompt is after the prompt.
(define row-start-command
  (at-each-caret
   (lambda (c)
     (define r (usual 'row-start c))
     (define input (input-of (view-context-document c)))
     (if (and (typing? c) (< (text-view-state-caret r) input))
         (view-move (view-context-state c) input 'after #:extend? (view-context-extend? c))
         r))))

;; ---- what was written and is not in the text yet --------------------------------------------------------

;; what: bytes from a port, a string, a picture or an element, or 'clear. from: that port's `source`, or #f. text: what stands
;; in the text for a picture. alone?: on lines of its own. lines, size: how much of the limit it takes.
(struct item (what from style text alone? lines size))
;; front: the oldest first. back: the newest first, all newer than those in front. lines, size: of them all.
(struct waiting (front back lines size))
(define nothing-waiting (waiting '() '() 0 0))
;; A port's bytes: its style, and the end of what came last, when that is a part of a character or a return that a line feed
;; may follow. Only the interface's thread reads or sets it.
(struct source (style [left #:mutable]))

(define (with-item w i limit)
  (forget-oldest (waiting (waiting-front w) (cons i (waiting-back w)) (+ (waiting-lines w) (item-lines i)) (+ (waiting-size w) (item-size i)))
                 limit))
;; Without the oldest items for as long as the ones after them fill the text by themselves: with one line break more than the
;; limit, since the first may end a line whose start was forgotten. A character is four bytes at most.
(define (forget-oldest w limit)
  (match w
    [(waiting front back lines size)
     (define most (* 4 characters-in-a-line limit))
     (cond
       [(and (<= lines limit) (< size most)) w]
       [(null? front) (if (null? (cdr back)) w (forget-oldest (waiting (reverse back) '() lines size) limit))]
       [(and (null? (cdr front)) (null? back)) w]
       [else
        (define lines* (- lines (item-lines (car front))))
        (define size* (- size (item-size (car front))))
        (if (or (> lines* limit) (>= size* most)) (forget-oldest (waiting (cdr front) back lines* size*) limit) w)])]))

(define (put! t i)
  (define b (transcript-waiting t))
  (let loop ()
    (define before (unbox b))
    (if (box-cas! b before (with-item before i (transcript-limit t)))
        ;; otherwise the interface's thread has not looked since it was told
        (when (eq? before nothing-waiting) (signal-post! (transcript-news t) (box #t)))
        (loop))))

(define (count-breaks bs from to) (for/sum ([b (in-bytes bs from to)]) (if (= b 10) 1 0)))
(define (writing-to t style)
  (define from (source style #""))
  (make-output-port
   'console always-evt
   (lambda (bs start end _now? _breakable?)
     (when (< start end) (put! t (item (subbytes bs start end) from style #f #f (count-breaks bs start end) (- end start))))
     (- end start))
   void
   ;; a value that is written as itself, and not as text
   (lambda (v _now? _breakable?)
     (define shown ((transcript-show t) v))
     (when shown (put! t (item-of shown style object-character #f)))
     #t)))

(define (item-of content style text alone?)
  (define s (if (string? content) (line-breaks content) text))
  (item (if (string? content) s content) #f style s alone?
        (+ (if alone? 1 0) (for/sum ([ch (in-string s)]) (if (char=? ch #\newline) 1 0)))
        (string-length s)))
(define (transcript-add! t content #:style [style #f] #:text [text object-character]) (put! t (item-of content style text #f)))
(define (transcript-value! t v #:style [style #f])
  (define shown ((transcript-show t) v))
  (when shown (put! t (item-of shown style object-character #t))))
(define (transcript-clear! t) (put! t (item 'clear #f #f #f #f 0 0)))

;; How a value is shown, unless the program says otherwise: a picture as itself, void not at all, anything else as `print` has it.
(define (value-content v)
  (cond [(void? v) #f]
        [(or (inline-image? v) (inline-view? v)) v]
        [(picture? v) (inline-image v #:description (kit-word 'picture))]
        [else (pretty-format v #:mode 'print)]))

(define (line-breaks s) (regexp-replace* #rx"\r\n?" s "\n"))

;; ---- into the text ----------------------------------------------------------------------------------

(define (take-waiting! t)
  (define b (transcript-waiting t))
  (define w (let loop () (define all (unbox b)) (if (box-cas! b all nothing-waiting) all (loop))))
  (define items (append (waiting-front w) (reverse (waiting-back w))))
  (unless (null? items)
    (print-items! t items)
    (drop-oldest-lines! t)))

;; What is being put together: strings, the last first, where they end in the text, whether that is a line's start, and the
;; decorations over them.
(struct laid (strings end fresh? looks))
(define (lay l s [look #f])
  (define n (string-length s))
  (if (= n 0)
      l
      (laid (cons s (laid-strings l)) (+ (laid-end l) n) (char=? (string-ref s (sub1 n)) #\newline)
            (if look (cons (look (laid-end l) (+ (laid-end l) n)) (laid-looks l)) (laid-looks l)))))
(define (lay-item l i)
  (match-define (item what from style text alone? _ _) i)
  (define (styled a b) (style-range a b style))
  (define start (if (and alone? (not (laid-fresh? l))) (lay l "\n") l))
  (define shown
    (cond [(bytes? what) (lay start (decode! from what) (and style styled))]
          [(string? what) (lay start what (and style styled))]
          [else (lay start text (lambda (a b) (replace-range a b what #:style style)))]))
  (if (and alone? (not (laid-fresh? shown))) (lay shown "\n") shown))

(define (print-items! t all)
  (define d (signal-peek (transcript-document t)))
  (define prompt (or (transcript-prompt t) ""))
  (match-define (place out input) (place-of d))
  (define cleared (memf (lambda (i) (eq? (item-what i) 'clear)) (reverse all)))
  (define items (if cleared (take-right all (- (length all) (length cleared))) all))
  (define from (if cleared 0 out))
  (define l
    (for/fold ([l (laid '() from (or (= from 0) (char=? (rope-char-ref (editor-state-text d) (sub1 from)) #\newline)) '())])
              ([i (in-list (join-bytes items))])
      (lay-item l i)))
  ;; the prompt is always at a line's start
  (define break (if (or (laid-fresh? l) (string=? prompt "")) "" "\n"))
  (define end (laid-end l))
  (define tr
    (own-transaction d (list (list from (- input (string-length prompt)) (apply string-append (reverse (cons break (laid-strings l))))))
                     (place end (+ end (string-length break) (string-length prompt))) (laid-looks l)))
  (when (transaction-doc-changed? tr) (change! t (apply-transaction d tr))))

;; Bytes that one port got one after another, as one item: a program that prints numbers writes a few at a time.
(define (join-bytes items)
  (define (same? a b) (and (item-from a) (eq? (item-from a) (item-from b))))
  (let loop ([items items])
    (cond
      [(null? items) '()]
      [else
       (define-values (more rest) (splitf-at (cdr items) (lambda (i) (same? (car items) i))))
       (cons (if (null? more) (car items) (struct-copy item (car items) [what (apply bytes-append (map item-what (cons (car items) more)))]))
             (loop rest))])))

(define (decode! from new)
  (define bs (bytes-append (source-left from) new))
  (define whole (whole-characters bs))
  (set-source-left! from (subbytes bs whole))
  (line-breaks (bytes->string/utf-8 (subbytes bs 0 whole) #\uFFFD)))
;; How many of the bytes make whole characters, but for a return at the end, which may be half of a line break.
(define (whole-characters bs)
  (define n (bytes-length bs))
  (define lead (for/first ([i (in-range (sub1 n) (max -1 (- n 5)) -1)] #:unless (= (bitwise-and (bytes-ref bs i) #xC0) #x80)) i))
  (define needs (if lead (let ([b (bytes-ref bs lead)]) (cond [(< b #xC0) 1] [(< b #xE0) 2] [(< b #xF0) 3] [else 4])) 1))
  (cond [(and lead (> (+ lead needs) n)) lead]
        [(and lead (= (bytes-ref bs lead) 13)) (sub1 n)]
        [else n]))

;; A change of its own: a view finds out what changed from what the two texts share at their ends, and so keeps its place only
;; when one of the ends is the same (rally #350).
(define (drop-oldest-lines! t)
  (define d (signal-peek (transcript-document t)))
  (define text (editor-state-text d))
  (define limit (transcript-limit t))
  (match-define (place out input) (place-of d))
  (define last-line (rope-offset->line text out))
  (define lines (if (= out (rope-line->offset text last-line)) (sub1 last-line) last-line))
  (define by-lines (if (> lines limit) (rope-line->offset text (add1 (- lines limit))) 0))
  (define too-long (- out (* characters-in-a-line limit)))
  (define by-size
    (cond [(<= too-long 0) 0]
          [else (define line (rope-offset->line text too-long))
                (if (< line last-line) (rope-line->offset text (add1 line)) too-long)]))
  (define cut (max by-lines by-size))
  (when (> cut 0)
    (change! t (apply-transaction d (own-transaction d (list (list 0 cut "")) (place (- out cut) (- input cut)) '())))))
