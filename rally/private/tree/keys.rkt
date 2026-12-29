#lang racket/base
;; Key conventions (layer 1; rally #40, #163): one place turns a key as an application writes it into the key
;; as it arrives from a host, so an element's #:keys, a menu bar's shortcuts and a described view's keys all
;; mean the same key.
;;
;; A key is written as a character (#\s, and #\space) or the name of a key that types none ('enter, 'f5: named-keys, which
;; are what the hosts send, so another name is refused where it is written, rally #324), or as a list of modifiers ending in one:
;; '(meta #\s), '(shift meta #\z). The modifiers may come in any order. 'meta is Mod: Command on macOS, and
;; the Control key elsewhere, where '(meta #\s) and '(control #\s) are one key. A letter's case comes from
;; Shift, so letters are compared without it. A sign is what Shift made already: + is #\+ whether or not the keyboard
;; needs Shift for it (rally #288). The hosts send a key's character as Shift makes it.
;;
;; A key written as Shift with a sign or a digit, '(meta shift #\7), names Shift and the key, whatever Shift makes it
;; type: it is heard when the character typed is that one, or the key types that one without Shift, which its host
;; says (current-unshifted-key; rally #394). So it is the same shortcut on a US keyboard, where Shift makes 7 an &,
;; and on a French one, where Shift is what makes the 7. A key written without Shift is tried first.
;;
;;   (current-key-os)                 the system whose conventions hold: 'macosx 'windows 'unix. A parameter,
;;                                    so a test can try each.
;;   named-keys                       the names of the keys that are no character
;;   key/c                            a key without modifiers, as a host sends it
;;   key-spec/c                       a key as an application may write it
;;   (sign? key)                      whether a key is a character that is neither a letter nor a space
;;   (current-unshifted-key)          while a key-down is dispatched, what its key types without Shift, or #f
;;   (key-chord spec [#:os os])       the key as written -> the chord it stands for
;;   (pressed-chord key mods [#:os])  a key-down's key and modifiers -> its chord
;;   (pressed-chords key mods [#:os]) every chord a key-down may be heard as, the one tried first first
;;   (key-lookup table key mods [#:os os])  what a hash from keys as written holds for a key-down, or #f. Of two keys
;;                                    as written that are one chord ('meta and 'control outside macOS), the one
;;                                    written without 'meta is the one meant
;;   shortcut/c                       a key as written, or keys pressed one after the other (#573): '(sequence (control #\x) (control #\s)).
;;                                    The first of them is no character by itself, which a person would want to type
;;   (shortcut-keys shortcut)         the keys as written that it is made of: one, or those of a sequence
;;   current-keys-before              a parameter: while a key-down is dispatched, the keys of a sequence that were pressed before it, each
;;                                    as pressed-chords has it, the first first. Every lookup here goes by it, so a table is asked in
;;                                    the same way for the first key and for a later one
;;   more-keys                        what a table holds for keys that begin a sequence of its. That goes before what one key alone
;;                                    does in the table, or the sequence could never be pressed
;;   (await-more-keys!)               what finds more-keys says so with this, and takes the key: the root then waits for the next one
;;   (system-text-keymap [#:os os])   what the keys that edit and move in a text do on os, a hash from a key as
;;                                    written to the name of a command: one table for the text field, the grid's cell
;;                                    editor and the text view
;;                                    key-profile.rkt has the one in use
;;   (keymap-lookup keymap key mods [#:os os])  -> (values command extend?): Shift with a key that has no binding of
;;                                    its own is the key's command with extend?, so a movement is bound once
;;
;; Two chords are the same key when they are equal?. A chord is the key alone when there are no modifiers,
;; else the modifiers, in a fixed order, then the key.
(require "../base/contract.rkt" racket/contract/combinator racket/list racket/match (only-in racket/string string-join)
         (only-in "../base/host-os.rkt" current-host-os host-os->key-os))
(define os/c (or/c 'macosx 'windows 'unix))
;; 'alt is Alt pressed alone, which Windows and Linux send for a drawn menu bar. The names a person reads when a key is
;; refused have F1 to F24 as one.
(define function-keys (for/list ([n (in-range 1 25)]) (string->symbol (format "f~a" n))))
(define other-named-keys
  '(enter escape tab backspace delete insert left right up down home end page-up page-down menu help alt))
(define named-keys (append other-named-keys function-keys))
(define names-told (format "~a, f1 to f24" (string-join (map symbol->string other-named-keys) ", ")))
(define modifiers '(shift control alt meta))
(define (sign? key) (and (char? key) (not (char-alphabetic? key)) (not (char-whitespace? key))))
(define (key? v) (or (char? v) (and (memq v named-keys) #t)))
;; why-not: a value -> #f, or what was expected in its place. The contract says it in one sentence.
(define (explained name why-not)
  (flat-contract-with-explanation
   (lambda (v)
     (define why (why-not v))
     (or (not why) (lambda (blame) (raise-blame-error blame v '(expected: "~a" given: "~e") why v))))
   #:name name))
(define key/c
  (explained '|key/c (one of named-keys, or a character)|
             (lambda (v) (and (not (key? v)) (format "a character, or the name of a key: ~a" names-told)))))
(define key-spec/c
  (explained '|key-spec/c (one of named-keys or a character, or modifiers and one)|
             (match-lambda
               [(? key?) #f]
               [(list (or 'shift 'control 'alt 'meta) ... (? key?)) #f]
               [_ (format "a character, the name of a key, or a list of modifiers (~a) that ends in one; the names: ~a"
                          (string-join (map symbol->string modifiers) ", ") names-told)])))
(define shortcut/c
  (explained '|shortcut/c (a key, or keys in sequence)|
             (match-lambda
               [(? key?) #f]
               [(list (or 'shift 'control 'alt 'meta) ... (? key?)) #f]
               [(list 'sequence (? spec? first) (? spec? more) ...)
                (cond [(null? more) "a sequence of two keys or more"]
                      [(plain-char? first) "a sequence whose first key types nothing: a modifier with it, or a key such as f2"]
                      [else #f])]
               [_ (format "a character, the name of a key, a list of modifiers (~a) that ends in one, or '(sequence key key ...) of these; the names: ~a"
                          (string-join (map symbol->string modifiers) ", ") names-told)])))
(define (spec? v) (match v [(? key?) #t] [(list (or 'shift 'control 'alt 'meta) ... (? key?)) #t] [_ #f]))
(define (plain-char? spec)
  (define keys (if (pair? spec) spec (list spec)))
  (and (char? (last keys)) (andmap (lambda (m) (eq? m 'shift)) (drop-right keys 1))))
(define key-table/c (and/c hash? immutable?))
(provide
 more-keys current-keys-before call-awaiting-keys
 (contract-out
  [os/c contract?]
  [named-keys (listof symbol?)]
  [key/c flat-contract?]
  [key-spec/c flat-contract?]
  [shortcut/c flat-contract?]
  [shortcut-keys (-> shortcut/c (non-empty-listof key-spec/c))]
  [shortcut-chords (->* (shortcut/c) (#:os os/c) (non-empty-listof any/c))]
  [shortcut-pressed (->* (shortcut/c key/c (listof symbol?)) (#:os os/c) any/c)]
  [more-keys? (-> any/c boolean?)]
  [await-more-keys! (-> void?)]
  [sign? (-> any/c boolean?)]
  [current-key-os (parameter/c os/c)]
  [current-unshifted-key (parameter/c (or/c #f char?))]
  [pressed-chords (->* (key/c (listof symbol?)) (#:os os/c) (non-empty-listof any/c))]
  [key-chord (->* (key-spec/c) (#:os os/c) any/c)]
  [pressed-chord (->* (key/c (listof symbol?)) (#:os os/c) any/c)]
  [key-mods-on (-> (listof symbol?) os/c (listof symbol?))]
  [key-lookup (->* (key-table/c key/c (listof symbol?)) (#:os os/c) any/c)]
  [system-text-keymap (->* () (#:os os/c) (hash/c any/c symbol? #:immutable #t #:flat? #t))]
  [keymap-lookup (->* (key-table/c key/c (listof symbol?)) (#:os os/c) (values any/c boolean?))]))

(define current-key-os
  (make-parameter (host-os->key-os (current-host-os))))

;; The modifiers as they count on os, each once, in a fixed order: Mod and Control are one key outside macOS.
(define (key-mods-on mods os)
  (define ms (for/list ([m (in-list mods)]) (if (and (eq? m 'meta) (not (eq? os 'macosx))) 'control m)))
  (for/list ([m (in-list '(alt control meta shift))] #:when (memq m ms)) m))

(define current-unshifted-key (make-parameter #f))

;; key with mods as they stand, in the form two chords are compared in
(define (chord-of key mods os)
  (define k (if (char? key) (char-downcase key) key))
  (define ms (key-mods-on mods os))
  (if (null? ms) k (append ms (list k))))

(define (pressed-chord key mods #:os [os (current-key-os)])
  (chord-of key (if (sign? key) (remq* '(shift) mods) mods) os))

;; With Shift held and a sign typed: the chord without Shift, then Shift with the sign typed, then Shift with what
;; the key types without it.
(define (pressed-chords key mods #:os [os (current-key-os)])
  (cons (pressed-chord key mods #:os os)
        (if (and (sign? key) (memq 'shift mods))
            (let ([base (current-unshifted-key)])
              (cons (chord-of key mods os)
                    (if (and (sign? base) (not (eqv? base key))) (list (chord-of base mods os)) '())))
            '())))

;; A key as written keeps its Shift.
(define (key-chord spec #:os [os (current-key-os)])
  (if (pair? spec)
      (chord-of (last spec) (drop-right spec 1) os)
      (chord-of spec '() os)))

;; ---- keys in sequence -------------------------------------------------------------------------------

(define (sequence? s) (and (pair? s) (eq? (car s) 'sequence)))
(define (shortcut-keys s) (if (sequence? s) (cdr s) (list s)))
(define (shortcut-chords s #:os [os (current-key-os)]) (for/list ([k (in-list (shortcut-keys s))]) (key-chord k #:os os)))

(define more-keys (string->uninterned-symbol "more-keys"))
(define (more-keys? v) (eq? v more-keys))
(define current-keys-before (make-parameter '()))
;; Whether what a key was dispatched to waits for more: a box of the dispatch that goes on, or #f outside of one.
(define awaiting (make-parameter #f))
(define (await-more-keys!) (let ([b (awaiting)]) (when b (set-box! b #t))))
;; (thunk) as the dispatch of a key after those of before: what it gives, and whether something waits for more.
(define (call-awaiting-keys before thunk)
  (define b (box #f))
  (define taken (parameterize ([current-keys-before before] [awaiting b]) (thunk)))
  (values taken (unbox b)))

;; Whether the key-down, with the keys before it, is all of a shortcut (#t) or a part of it from its start (more-keys), or neither (#f).
(define (shortcut-pressed s key mods #:os [os (current-key-os)])
  (define pressed (append (current-keys-before) (list (pressed-chords key mods #:os os))))
  (let next ([chords (shortcut-chords s #:os os)] [pressed pressed])
    (cond [(null? pressed) (if (null? chords) #t more-keys)]
          [(null? chords) #f]
          [else (and (member (car chords) (car pressed)) (next (cdr chords) (cdr pressed)))])))

;; ---- tables of keys ---------------------------------------------------------------------------------

;; Each table by the chord its keys stand for, made once for a table and a system, and gone with the table.
(define tables (make-ephemeron-hasheq))
(define (by-chord table os)
  (define kept (hash-ref tables table (hasheq)))
  (or (hash-ref kept os #f)
      (let* ([single (for/fold ([h (hash)]) ([(spec v) (in-hash table)] #:unless (sequence? spec))
                       (define chord (key-chord spec #:os os))
                       (if (and (hash-has-key? h chord) (pair? spec) (memq 'meta spec)) h (hash-set h chord v)))]
             ;; a sequence by its chords, and each start of one: by its chord where that is one key
             [made (for/fold ([h single]) ([(spec v) (in-hash table)] #:when (sequence? spec))
                     (define chords (shortcut-chords spec #:os os))
                     (for/fold ([h (if (more-keys? (hash-ref h (cons 'sequence chords) #f)) h (hash-set h (cons 'sequence chords) v))])
                               ([n (in-range 1 (length chords))])
                       (hash-set h (if (= n 1) (car chords) (cons 'sequence (take chords n))) more-keys)))])
        (hash-set! tables table (hash-set kept os made))
        made)))
(define (key-lookup table key mods #:os [os (current-key-os)])
  (define chords (by-chord table os))
  (define before (current-keys-before))
  (define now (pressed-chords key mods #:os os))
  (if (null? before)
      (for/or ([chord (in-list now)]) (hash-ref chords chord #f))
      ;; each way in which all of the keys may be heard
      (for/or ([all (in-list (apply cartesian-product (append before (list now))))]) (hash-ref chords (cons 'sequence all) #f))))
(define (keymap-lookup keymap key mods #:os [os (current-key-os)])
  (define (find mods) (key-lookup keymap key mods #:os os))
  (cond
    [(find mods) => (lambda (c) (values c #f))]
    [(and (null? (current-keys-before)) (memq 'shift mods) (find (remq* '(shift) mods))) => (lambda (c) (values c (not (more-keys? c))))]
    [else (values #f #f)]))

;; ---- the keys of a text ---------------------------------------------------------------------------

(define text-keys-everywhere
  (hash 'left 'left 'right 'right 'up 'up 'down 'down 'page-up 'page-up 'page-down 'page-down
        'backspace 'delete-back 'delete 'delete-forward 'enter 'new-line
        '(meta enter) 'page-break   ; of a view with pages; any other leaves the key to what it is in
        '(meta #\a) 'select-all '(meta #\c) 'copy '(meta #\x) 'cut '(meta #\v) 'paste '(meta #\z) 'undo '(meta shift #\z) 'redo
        ;; a text view alone has more carets than one (rally #355); a field leaves these keys to what it is in
        '(alt meta up) 'caret-above '(alt meta down) 'caret-below 'escape 'one-selection
        ;; and one whose text may be styled (#343)
        '(meta #\b) 'bold '(meta #\i) 'italic '(meta #\u) 'underline
        ;; and one with a table (#363): in a cell alone, so anywhere else Tab leaves the text
        'tab 'next-cell '(shift tab) 'previous-cell))
(define (with-keys table . more) (apply hash-set* table more))
;; A Mac moves by word with Option and to an end with Command, and its text system knows a few of Emacs's keys.
(define mac-text-keys
  (with-keys text-keys-everywhere
             'home 'text-start 'end 'text-end
             '(alt left) 'word-back '(alt right) 'word-forward
             '(alt backspace) 'delete-word-back '(alt delete) 'delete-word-forward
             '(meta left) 'row-start '(meta right) 'row-end '(meta up) 'text-start '(meta down) 'text-end
             '(meta backspace) 'delete-to-row-start
             '(control #\a) 'row-start '(control #\e) 'row-end '(control #\b) 'left '(control #\f) 'right
             '(control #\p) 'up '(control #\n) 'down '(control #\d) 'delete-forward '(control #\h) 'delete-back
             '(alt meta shift #\v) 'paste-plain))
;; Windows and GNOME move by word with Control, and to a line's ends with Home and End.
(define control-text-keys
  (with-keys text-keys-everywhere
             'home 'row-start 'end 'row-end '(meta home) 'text-start '(meta end) 'text-end
             '(meta left) 'word-back '(meta right) 'word-forward
             '(meta backspace) 'delete-word-back '(meta delete) 'delete-word-forward
             '(meta #\y) 'redo '(meta shift #\v) 'paste-plain))
(define (system-text-keymap #:os [os (current-key-os)]) (if (eq? os 'macosx) mac-text-keys control-text-keys))

(module+ test
  (require rackunit)
  (define (look . args) (call-with-values (lambda () (apply keymap-lookup args)) list))
  (check-equal? (look (system-text-keymap #:os 'macosx) 'left '(alt)) '(word-back #f))
  (parameterize ([current-key-os 'windows])
    (check-equal? (look (system-text-keymap) 'left '(control shift)) '(word-back #t))
    (check-equal? (look (system-text-keymap) 'left '(alt)) '(#f #f))
    (check-equal? (look (hash-set (system-text-keymap) '(control left) 'mine) 'left '(control)) '(mine #f)))
  (check-equal? (key-chord '(meta shift #\s) #:os 'macosx) '(meta shift #\s))
  (check-equal? (key-chord '(shift meta #\s) #:os 'macosx) '(meta shift #\s))
  (check-equal? (key-chord '(shift meta #\S) #:os 'unix) '(control shift #\s))
  (check-equal? (key-chord '(control meta #\f) #:os 'windows) '(control #\f))
  (check-equal? (key-chord '(control meta #\f) #:os 'macosx) '(control meta #\f))
  (check-equal? (key-chord 'enter) 'enter)
  (check-equal? (key-chord #\a) #\a)
  (check-equal? (key-chord '(f5)) 'f5)
  (check-equal? (pressed-chord #\S '(shift control) #:os 'unix) (key-chord '(meta shift #\s) #:os 'unix))
  (check-not-equal? (pressed-chord #\s '(control) #:os 'macosx) (key-chord '(meta #\s) #:os 'macosx))
  (check-equal? (pressed-chord #\s '(meta) #:os 'macosx) (key-chord '(meta #\s) #:os 'macosx))
  (check-equal? (pressed-chord 'left '(shift caps) #:os 'unix) '(shift left) "a modifier that is none of the four counts for nothing")
  (test-case "a sign is the same key with Shift and without; a letter, a space and a named key are not"
    (check-equal? (pressed-chord #\+ '(shift)) (key-chord #\+))
    (check-equal? (pressed-chord #\+ '(shift meta)) (key-chord '(meta #\+)))
    (check-equal? (pressed-chord #\1 '(shift)) (key-chord #\1) "French keyboards need Shift for digits")
    (check-not-equal? (pressed-chord #\A '(shift)) (key-chord #\a))
    (check-not-equal? (pressed-chord #\space '(shift)) (key-chord #\space))
    (check-not-equal? (pressed-chord 'tab '(shift)) (key-chord 'tab)))
  (test-case "Shift with a digit is heard by the key, whatever Shift makes it type (#394)"
    (define keys (hash '(meta shift #\7) 'seven))
    (check-equal? (parameterize ([current-unshifted-key #\7]) (key-lookup keys #\& '(meta shift) #:os 'macosx)) 'seven "US")
    (check-equal? (parameterize ([current-unshifted-key #\è]) (key-lookup keys #\7 '(meta shift) #:os 'macosx)) 'seven "French")
    (check-false (key-lookup keys #\7 '(meta) #:os 'macosx))
    (check-equal? (parameterize ([current-unshifted-key #\7])
                    (key-lookup (hash-set keys '(meta #\&) 'and) #\& '(meta shift) #:os 'macosx))
                  'and "the key written without Shift is tried first"))
  (test-case "keys in sequence (#573)"
    (define keys (hash '(sequence (control #\x) (control #\s)) 'save '(sequence (control #\x) #\u) 'undo '(control #\x) 'cut
                       '(sequence (control #\x) #\r #\t) 'long '(control #\s) 'search))
    (define (after before key mods) (parameterize ([current-keys-before before]) (key-lookup keys key mods #:os 'unix)))
    (define x (list (pressed-chords #\x '(control) #:os 'unix)))
    (check-eq? (after '() #\x '(control)) more-keys "it goes before the one key")
    (check-equal? (after '() #\s '(control)) 'search)
    (check-equal? (after x #\s '(control)) 'save)
    (check-equal? (after x #\u '()) 'undo)
    (check-false (after x #\s '()))
    (check-eq? (after x #\r '()) more-keys)
    (check-equal? (after (append x (list (pressed-chords #\r '() #:os 'unix))) #\t '()) 'long)
    (define save '(sequence (control #\x) (control #\s)))
    (check-eq? (shortcut-pressed save #\x '(control) #:os 'unix) more-keys)
    (check-false (shortcut-pressed save #\s '(control) #:os 'unix))
    (check-true (parameterize ([current-keys-before x]) (shortcut-pressed save #\s '(control) #:os 'unix)))
    (check-true (shortcut-pressed '(meta #\s) #\s '(control) #:os 'unix))
    (define ok? (flat-contract-predicate shortcut/c))
    (for ([s (in-list (list save '(meta #\s) 'f5 '(sequence f2 #\a #\b)))]) (check-true (ok? s) (format "~s" s)))
    (for ([s (in-list '((sequence) (sequence f2) (sequence #\a #\b) (sequence (shift #\a) #\b) (sequence f2 (sequence f3 f4))))]) (check-false (ok? s) (format "~s" s))))
  (test-case "a key that is no key, or modifiers that are none, are refused"
    (define ok? (flat-contract-predicate key-spec/c))
    (for ([k (in-list '(#\+ (meta #\+) (meta shift #\7) (shift #\a) (shift #\space) (shift meta f5) enter))]) (check-true (ok? k) (format "~s" k)))
    (for ([k (in-list '(() (#\s meta) (cmd #\s)))]) (check-false (ok? k) (format "~s" k))))
  (test-case "a name that is no key's is refused, and the message has those there are"
    (define ok? (flat-contract-predicate key-spec/c))
    (for ([k (in-list '(return space (meta esc) f25 pageup))]) (check-false (ok? k) (format "~s" k)))
    (for ([k (in-list named-keys)]) (check-true (ok? k)) (check-true (ok? (list 'meta k))))
    (check-exn #rx"the names: enter, escape, .*f1 to f24.*given: 'return" (lambda () (invariant-assertion key-spec/c 'return))))
  (check-equal? (parameterize ([current-key-os 'windows]) (key-chord '(meta #\o))) '(control #\o)))
