#lang racket/base
;; Key profiles (layer 1; rally #691): one switch for the keys of a whole program. A profile says what the keys do in a text, which keys
;; run a program's commands, and which keys stand for others everywhere. The system's own is in use until the program sets another.
;;
;;   (key-profile 'mine "Mine" #:from emacs-key-profile #:commands (hasheq 'build '((sequence (control #\x) #\b))))
;;       from        what it adds to: system-key-profile unless it is given
;;       text        a hash from keys (keys.rkt's shortcut/c) to the names of text commands, which go before those of `from`; or a
;;                   procedure that gives one for a system, 'macosx 'windows or 'unix
;;       commands    a hash from a command's id, that of an action (action.rkt) or of a declared command (command.rkt), to the shortcuts that
;;                   run it, the one a menu shows first
;;       stands-for  a hash from a key to the name of the key that it is heard as, as (control #\n) for 'down: in a text, a list, a menu
;;   system-key-profile  emacs-key-profile
;;   key-profiles                      both, to choose from
;;   (find-key-profile id)             that one of them, or #f: what a program keeps among its settings is the id
;;   (set-key-profile! p)              the program is to use p, a profile or a signal of one
;;   (current-key-profile)             the one in use. Inside a computed signal this follows it, as all below does
;;   (default-text-keymap #:os os)     what the keys do in a text now, for a text view that is given none
;;   (keys-now id edit keys)           the shortcuts of a command now: those that the profile has for its id, or for the editing command
;;                                     (edit-menu.rkt) that it is, then the program's own, without those whose key the profile uses otherwise.
;;                                     id #f: only that last. Under the system's profile they are the program's own
;;   (key-as key mods)                 what a key-down is heard as: (values key mods), another where the key stands for one
;;   (profile-uses? key mods)          whether the profile has a use for the key that the system has not: then no mnemonic of the menu bar
;;                                     takes it, and on a Mac Option with it types nothing
;;
;; The Emacs profile leaves out what runs a command by its name (Alt-X). Its Meta is Alt, which on a Mac is Option.
(require "../base/contract.rkt" racket/list "keys.rkt" "signal.rkt" (only-in "owner.rkt" check-program))
(define table/c (hash/c shortcut/c (or/c symbol? (procedure-arity-includes/c 1)) #:immutable #t #:flat? #t))
(define commands/c (hash/c symbol? (listof shortcut/c) #:immutable #t #:flat? #t))
(define stands-for/c (hash/c key-spec/c key/c #:immutable #t #:flat? #t))
(provide
 (contract-out
  [key-profile (->* (symbol? string?)
                    (#:from key-profile? #:text (or/c table/c (-> os/c table/c)) #:commands commands/c #:stands-for stands-for/c)
                    key-profile?)]
  [key-profile? (-> any/c boolean?)]
  [key-profile-id (-> key-profile? symbol?)]
  [key-profile-name (-> key-profile? string?)]
  [system-key-profile key-profile?]
  [emacs-key-profile key-profile?]
  [key-profiles (listof key-profile?)]
  [find-key-profile (-> any/c (or/c #f key-profile?))]
  [set-key-profile! (-> (or/c key-profile? signal?) void?)]
  [current-key-profile (-> key-profile?)]
  [default-text-keymap (->* () (#:os os/c) (hash/c any/c any/c #:immutable #t #:flat? #t))]
  [keys-now (->* ((or/c #f symbol?) (or/c #f symbol?) (listof shortcut/c)) (#:os os/c) (listof shortcut/c))]
  [key-as (-> key/c (listof symbol?) (values key/c (listof symbol?)))]
  [profile-uses? (-> key/c (listof symbol?) boolean?)]))

;; text: os -> table, with those of what it adds to in it
(struct profile (id name text commands stands-for))
(define key-profile? profile?)
(define key-profile-id profile-id)
(define key-profile-name profile-name)

;; base with the keys of new in place of those that begin with the same key, and without those that stand for another
(define (over base0 new stands-for os)
  (define gone (for/hash ([s (in-hash-keys stands-for)]) (values (key-chord s #:os os) #t)))
  (define base (for/hash ([(s v) (in-hash base0)] #:unless (hash-ref gone (first-chord s os) #f)) (values s v)))
  (define taken (for/hash ([s (in-hash-keys new)]) (values (first-chord s os) #t)))
  (for/fold ([h new]) ([(s v) (in-hash base)] #:unless (and (hash-ref taken (first-chord s os) #f) (not (both-sequences? s new os)))) (if (hash-has-key? h s) h (hash-set h s v))))
;; Two sequences that begin with the same key can both be pressed
(define (both-sequences? s new os)
  (and (pair? (cdr (shortcut-keys s)))
       (for/and ([t (in-hash-keys new)] #:when (equal? (first-chord t os) (first-chord s os))) (pair? (cdr (shortcut-keys t))))))
(define (first-chord s os) (key-chord (car (shortcut-keys s)) #:os os))

;; What f gives for a system, made once: a keymap's table by its chords is kept with it (keys.rkt)
(define (once-for-each f)
  (define made (make-hasheq))
  (lambda (os) (hash-ref! made os (lambda () (f os)))))

(define system-key-profile (profile 'system "System" (lambda (os) (system-text-keymap #:os os)) (hasheq) (hash)))
(define (key-profile id name #:from [from system-key-profile] #:text [text (hash)] #:commands [commands (hasheq)] #:stands-for [stands-for (hash)])
  (define all-for   ; a key that the profile itself has in a text stands for no other
    (for/fold ([h (for/hash ([(k as) (in-hash (profile-stands-for from))] #:unless (and (hash? text) (hash-has-key? text k))) (values k as))])
              ([(k as) (in-hash stands-for)])
      (hash-set h k as)))
  (profile id name
           (once-for-each (lambda (os) (over ((profile-text from) os) (if (procedure? text) (text os) text) all-for os)))
           (for/fold ([h (profile-commands from)]) ([(id keys) (in-hash commands)]) (hash-set h id keys))
           all-for))

;; ---- Emacs --------------------------------------------------------------------------------------------

(define (x . keys) (list* 'sequence '(control #\x) keys))
(define emacs-key-profile
  (key-profile
   'emacs "Emacs"
   ;; what moves by a character, a row or a page is one of the arrow keys, so a list and a menu know it too
   #:stands-for (hash '(control #\f) 'right '(control #\b) 'left '(control #\n) 'down '(control #\p) 'up
                      '(control #\v) 'page-down '(alt #\v) 'page-up '(control #\g) 'escape '(control #\m) 'enter)
   #:text (hash '(control #\a) 'row-start '(control #\e) 'row-end '(alt #\f) 'word-forward '(alt #\b) 'word-back
                '(alt #\<) 'text-start '(alt #\>) 'text-end
                '(control #\space) 'set-mark '(control #\@) 'set-mark (x '(control #\x)) 'swap-ends (x #\h) 'select-all 'escape 'cancel
                '(control #\w) 'cut '(alt #\w) 'copy '(control #\y) 'paste '(alt #\y) 'paste-earlier
                '(control #\k) 'cut-to-line-end '(alt #\d) 'cut-word-forward '(alt backspace) 'cut-word-back
                '(control #\d) 'delete-forward
                '(control #\/) 'undo '(control #\_) 'undo (x #\u) 'undo '(control #\?) 'redo '(control alt #\_) 'redo
                '(sequence (alt #\o) #\b) 'bold '(sequence (alt #\o) #\i) 'italic '(sequence (alt #\o) #\u) 'underline)
   #:commands (hasheq 'save (list (x '(control #\s))) 'save-as (list (x '(control #\w))) 'open (list (x '(control #\f)))
                      'close (list (x #\k)) 'quit (list (x '(control #\c)))
                      'find '((control #\s)) 'replace '((alt #\%)))))

(define key-profiles (list system-key-profile emacs-key-profile))
(define (find-key-profile id) (for/first ([p (in-list key-profiles)] #:when (eq? id (profile-id p))) p))

;; ---- the one in use ------------------------------------------------------------------------------------

(define chosen (signal system-key-profile #:equal? eq?))
(define (set-key-profile! p)
  (check-program 'set-key-profile!)     ; it says which key pastes
  (signal-set! chosen p)
  (void))
(define (current-key-profile)
  (define c (signal-ref chosen))
  (define p (if (signal? c) (signal-ref c) c))
  (unless (profile? p) (raise-arguments-error 'set-key-profile! "the signal holds no key profile" "value" p))
  p)

(define (default-text-keymap #:os [os (current-key-os)]) ((profile-text (current-key-profile)) os))

;; What a profile has a use for and the system has not, or another one: chord -> #t, by the first key of a sequence. Made once
;; for a profile and a system.
(define own (make-ephemeron-hasheq))
(define (own-chords p os)
  (define kept (hash-ref own p (hasheq)))
  (or (hash-ref kept os #f)
      (let* ([systems (for/hash ([(s v) (in-hash (system-text-keymap #:os os))]) (values (first-chord s os) v))]
             [made (for/hash ([s (in-list (append (for/list ([(s v) (in-hash ((profile-text p) os))]
                                                             #:unless (equal? v (hash-ref systems (first-chord s os) #f)))
                                                    s)
                                                  (append* (hash-values (profile-commands p)))
                                                  (hash-keys (profile-stands-for p))))])
                     (values (first-chord s os) #t))])
        (hash-set! own p (hash-set kept os made))
        made)))

(define (keys-now id edit keys #:os [os (current-key-os)])
  (define p (current-key-profile))
  (cond
    [(eq? p system-key-profile) keys]
    [else
     (define taken (own-chords p os))
     (define given (or (and id (hash-ref (profile-commands p) id #f)) (if edit (keys-of edit ((profile-text p) os) taken os) '())))
     (define kept (for/list ([k (in-list keys)] #:unless (hash-ref taken (first-chord k os) #f)) k))
     (remove-duplicates (append given kept) #:key (lambda (k) (shortcut-chords k #:os os)))]))
;; The keys that do a text command: the profile's own first, the shorter ones before the others, and always in the same order
(define (keys-of command table own os)
  (define (rank k) (format "~a ~s" (if (hash-ref own (first-chord k os) #f) 0 1) k))
  (sort (for/list ([(k c) (in-hash table)] #:when (eq? c command)) k) string<? #:key rank #:cache-keys? #t))

(define (key-as key mods)
  (define stands-for (profile-stands-for (current-key-profile)))
  (cond
    [(hash-empty? stands-for) (values key mods)]
    [else
     (define-values (as extend?) (keymap-lookup stands-for key mods))
     (if as (values as (if extend? '(shift) '())) (values key mods))]))
(define (profile-uses? key mods)
  (define p (current-key-profile))
  (and (not (eq? p system-key-profile))
       (let ([taken (own-chords p (current-key-os))])
         (for/or ([c (in-list (pressed-chords key mods))]) (hash-ref taken c #f)))))

(module+ test
  (require rackunit)
  (define-syntax-rule (with p os body ...)
    (dynamic-wind (lambda () (set-key-profile! p)) (lambda () (parameterize ([current-key-os os]) body ...)) (lambda () (set-key-profile! system-key-profile))))
  (define (does os key . mods) (let-values ([(c e?) (keymap-lookup (default-text-keymap #:os os) key mods #:os os)]) c))
  (define save '((meta #\s)))
  (test-case "the system's own changes nothing"
    (check-equal? (default-text-keymap #:os 'unix) (system-text-keymap #:os 'unix))
    (check-equal? (keys-now 'save #f save) save)
    (check-equal? (call-with-values (lambda () (key-as #\n '(control))) list) '(#\n (control)))
    (check-false (profile-uses? #\f '(alt))))
  (test-case "Emacs in a text, on each system"
    (with emacs-key-profile 'unix
      (for ([os (in-list '(macosx windows unix))])
        (check-equal? (does os #\a 'control) 'row-start (format "~a" os))
        (check-equal? (does os #\y 'control) 'paste)
        (check-equal? (does os #\w 'alt) 'copy)
        (check-true (more-keys? (does os #\x 'control)))
        (check-equal? (does os 'left) 'left))
      (check-equal? (does 'macosx #\v 'meta) 'paste "Command keeps its keys")))
  (test-case "a menu's keys: the profile's first, and none that the profile uses otherwise"
    (define cx-cs '(sequence (control #\x) (control #\s)))
    (with emacs-key-profile 'unix
      (check-equal? (keys-now 'save #f save) (list cx-cs) "Ctrl-S searches")
      (check-equal? (keys-now 'new #f '((meta #\n) f5)) '(f5))
      (check-equal? (keys-now 'remove #f '(delete)) '(delete) "what the system's text does with a key is no use of the profile's")
      (check-equal? (keys-now 'paste 'paste '((meta #\v))) '((control #\y)))
      (check-equal? (keys-now 'undo 'undo '((meta #\z))) '((control #\/) (control #\_) (sequence (control #\x) #\u) (meta #\z)))
      (check-equal? (keys-now #f #f '((meta #\p) (meta #\q))) '((meta #\q))))
    (with emacs-key-profile 'macosx
      (check-equal? (keys-now 'save #f save) (cons cx-cs save))
      (check-equal? (keys-now 'new #f '((meta #\n))) '((meta #\n)))))
  (test-case "a key that stands for another, with Shift too"
    (with emacs-key-profile 'unix
      (check-equal? (call-with-values (lambda () (key-as #\n '(control))) list) '(down ()))
      (check-equal? (call-with-values (lambda () (key-as #\N '(control shift))) list) '(down (shift)))
      (check-equal? (call-with-values (lambda () (key-as #\n '())) list) '(#\n ()))
      (check-true (profile-uses? #\f '(alt)))
      (check-false (profile-uses? #\e '(alt)))))
  (test-case "a profile of a program's, and one that follows a signal"
    (define mine (key-profile 'mine "Mine" #:from emacs-key-profile #:commands (hasheq 'build '((sequence (control #\x) #\b)) 'find '(f3))
                              #:text (hash '(control #\k) 'delete-to-row-start '(control #\n) 'new-line '(sequence (control #\x) #\z) 'undo)))
    (define now (signal mine))
    (define followed (computed (lambda () (keys-now 'build #f '()))))
    (with now 'unix
      (check-equal? (signal-ref followed) '((sequence (control #\x) #\b)))
      (check-equal? (keys-now 'find #f '()) '(f3))
      (check-equal? (does 'unix #\k 'control) 'delete-to-row-start)
      (check-equal? (does 'unix #\n 'control) 'new-line)
      (check-equal? (call-with-values (lambda () (key-as #\n '(control))) list) '(#\n (control)))
      (check-true (hash-has-key? (default-text-keymap) '(sequence (control #\x) #\h)) "its other sequences stay")
      (signal-set! now system-key-profile)
      (check-equal? (signal-ref followed) '())))
  (check-eq? (find-key-profile 'emacs) emacs-key-profile)
  (check-false (find-key-profile "emacs")))
