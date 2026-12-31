#lang racket/base
;; A menu bar as plain data (layer 2): menus of commands and separators, each command with a label,
;; an optional shortcut, whether it is enabled and checked, and its action. A host shows it natively
;; (the Cocoa host's application menu bar, racket/gui's menu-bar%) and, given a new value, updates
;; what it shows in place: the same menu items change their labels and states, so nothing the
;; platform allocates grows as an application updates its menus (rackmac's Windows menu leak).
;;
;;   (menu-bar menu ...)                       the bar; a list of menus is spliced in
;;   (bar-menu label item ...)                 one menu; items are actions (action.rkt), commands and
;;                                             separators, or lists of them
;;   (menu-command label action #:shortcut s #:enabled? e #:checked? c #:checkable? k #:icon i)
;;       action: a thunk, run on the host's UI thread. s: #f or a list of modifiers and a key, as
;;       an element's #:keys name them: '(meta #\o), '(meta shift #\z); 'meta is Command on macOS. Or a list of
;;       these, '((meta #\+) (meta #\=)): each runs the command, and a menu shows the first.
;;       A command that is on or off is checkable, and is one whether or not it is checked now, so that
;;       assistive technology reads an unchecked toggle as a toggle (rally #85); a checked one is checkable.
;;       i: #f or an icon's name, shown before the label.
;;       A shortcut may be keys in sequence, '(sequence (control #\x) (control #\s)) (keys.rkt). Which of a command's keys count is the
;;       key profile's to say (key-profile.rkt), when menu-bar-commands reads them
;;   (menu-command-shortcut c)                 the one a menu shows, or #f
;;   (menu-command-single-key c)               the one that the system's own menu bar shows and hears, which knows no sequences, or #f
;;   (menu-bar-command-for mb key mods #:os os #:hidden? #f)
;;                                             the enabled command that a key-down of key with mods runs, or #f. A key
;;       that one command shows is not another's, whatever keys that one has besides. hidden?: only by a key that no
;;       menu shows, for a host whose own menu bar hears the others. A character without a modifier is text, never a shortcut.
;;       more-keys (keys.rkt) where the key, after those before it, begins a sequence of an enabled command's
;;   (menu-bar-off-because-for mb key mods)    why the command that such a key would run is off, or #f
;;   (menu-entry-off-because e)                why a command or a submenu is off, an off-because (tree/action.rkt), or #f. #:enabled? of either takes one
;;   (menu-command-check c)                    #f for a plain command, else 'off or 'on
;;   (submenu label item ... #:enabled? e)  a menu inside a menu (File > Open Recent), to any depth: its
;;       items are what a menu's are. One that is not enabled shows and does not open.
;;       An entry of either may also be a signal of a list of entries, which the bar follows: the recent files.
;;   menu-separator
;;   (menu-bar-commands mb)                    mb with each action as the command it is now: its title,
;;       its shortcuts, whether it is enabled, its check and its icon. Hosts and the drawn bar show this; inside a computed
;;       signal it follows the actions' enabled? signals (windows/window.rkt keeps a shown bar current so)
;;   (menu-bar-with-application mb settings about own-menu?)
;;                                             mb with the application's Settings and About, actions or #f, where a system
;;       expects them. own-menu?: the system has a menu of the application's, which shows them, so mb is without them.
;;       Otherwise each is left where mb has it, or else Settings ends the first menu and About is in a Help menu at the end
;;   (action->command a)                       one action as a command
;;   (bar-items-commands items)                every command among items, those inside submenus too, in order:
;;       those of a submenu that is off are left out
;;   (bar-items-flat items)                    items with each submenu's own items in its place, between
;;       separators: for a host that cannot yet show a submenu
;;   (menu-command-ready? c edits)             whether it would do anything now, where the element that hears
;;       editing commands takes edits (element-services.rkt's root-edits). enabled? alone says that of any other command
;;   (menu-bar-ready mb edits)                 a bar of commands with enabled? so
;;
;; Labels may mark a mnemonic with "&" before its letter ("&File", "Save &As…"); "&&" is a literal
;; "&". A drawn bar (Windows, Linux) underlines it and opens the menu on Alt+letter; macOS has no
;; mnemonics and shows the label without the marks. A label with no mark gets one chosen for it.
;;   (menu-label-text label) -> the label as shown, marks removed
;;   (menu-label-mnemonic label) -> the marked letter (lower case) or #f
;;   (menu-label-mnemonic-index label) -> its index in (menu-label-text label), or #f
;;   (assign-mnemonics labels) -> one letter (lower case) or #f per label, distinct: the marked
;;       letter, else the first letter of a word not yet taken, else any other letter not taken
;;
;; Shortcuts in Mod terms: 'meta is Mod, Command on macOS and Control elsewhere; 'control is Control
;; on every system (elsewhere the same key as Mod).
;;   (shortcut->string s #:os os) -> "Ctrl+Shift+Z" (os 'windows or 'unix), "⇧⌘Z" (os 'macosx)
;;   (shortcut-matches? s key mods #:os os) -> whether a key-down of key with mods is shortcut s
(require "../base/contract.rkt" racket/list racket/string
         (only-in "../tree/action.rkt" action action? action-title action-keys-now action-offered? action-ready? action-off-because enabled/c enabled-value? off-because? action-edit edits/c action-check-now action-icon)
         (only-in "../tree/signal.rkt" signal? signal-ref)
         (only-in "../drawing/icon.rkt" icon-name?) (only-in "../base/words.rkt" word) (only-in "../tree/command.rkt" press/c)
         (only-in "../tree/keys.rkt" os/c current-key-os key/c key-spec/c shortcut-keys shortcut-pressed more-keys? current-keys-before key-mods-on) (only-in "../tree/key-profile.rkt" keys-now current-key-profile system-key-profile)
         (rename-in (only-in "../tree/keys.rkt" shortcut/c) [shortcut/c one-shortcut/c]))
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))
(define shortcut/c (or/c #f (and/c pair? one-shortcut/c)))
(define shortcuts/c (or/c shortcut/c (listof (and/c pair? one-shortcut/c))))
(provide
 menu-separator
 (struct-out menu-bar*) (struct-out bar-menu*) (struct-out menu-command*) (struct-out submenu*)
 (contract-out
  [menu-bar (-> (or/c bar-menu? (listof bar-menu?)) ... menu-bar?) #:called (menu)]
  [bar-menu (-> string? (or/c menu-entry? (listof menu-entry?)) ... bar-menu?) #:called (title entry)]
  [submenu (->* (string?) (#:enabled? any/c) #:rest (listof (or/c menu-entry? (listof menu-entry?))) submenu?) #:called (title entry)]
  [bar-items-commands (-> (listof menu-entry?) (listof menu-command?))]
  [bar-items-flat (-> (listof menu-entry?) (listof menu-entry?))]
  [menu-entry? (-> any/c boolean?)]
  [menu-bar? (-> any/c boolean?)]
  [bar-menu? (-> any/c boolean?)]
  [menu-command? (-> any/c boolean?)]
  [submenu? (-> any/c boolean?)]
  [menu-bar-commands (-> menu-bar? menu-bar?)]
  [menu-bar-with-application (-> menu-bar? (or/c #f action?) (or/c #f action?) boolean? menu-bar?)]
  [menu-command-ready? (-> menu-command? edits/c boolean?)]
  [menu-command-on (-> menu-command? edits/c enabled/c)]
  [menu-command*-enabled? (-> menu-command? boolean?)]
  [submenu*-enabled? (-> submenu? boolean?)]
  [menu-entry-off-because (-> any/c (or/c #f off-because?))]
  [menu-bar-off-because-for (->* (menu-bar? (or/c char? symbol?) mods/c) (#:os os/c) (or/c #f off-because?))]
  [menu-bar-ready (-> menu-bar? edits/c menu-bar?)]
  [action->command (-> action? menu-command?)]
  [menu-command (->* (string? (-> any))
                     (#:shortcut shortcuts/c #:enabled? any/c #:checked? any/c #:checkable? any/c #:icon (or/c #f icon-name?))
                     menu-command?)]
  [menu-command-shortcut (-> menu-command? shortcut/c)]
  [menu-command-single-key (-> menu-command? shortcut/c)]
  [menu-bar-command-for (->* (menu-bar? (or/c char? symbol?) mods/c) (#:os os/c #:hidden? any/c) (or/c #f menu-command? more-keys?))]
  [menu-command-check (-> menu-command? (or/c #f 'off 'on))]
  [menu-separator? (-> any/c boolean?)]
  [shortcut-key (-> pair? key/c)]
  [shortcut-mods (-> pair? (listof symbol?))]
  [menu-label-text (-> string? string?)]
  [menu-label-mnemonic (-> string? (or/c #f char?))]
  [menu-label-mnemonic-index (-> string? (or/c #f exact-nonnegative-integer?))]
  [assign-mnemonics (-> (listof string?) (listof (or/c #f char?)))]
  [shortcut->string (->* ((or/c #f one-shortcut/c)) (#:os os/c) string?)]
  [press->string (->* (press/c) (#:os os/c) string?)]
  [shortcut-matches? (->* (shortcut/c key/c mods/c) (#:os os/c) boolean?)]))

;; An error shows what it was given: the public name and the title say more than all that is in it (rally #785)
(define ((shown name label) v out _mode) (fprintf out "#<~a~a>" name (if label (format " ~s" (label v)) "")))
(struct menu-bar* (menus) #:transparent #:property prop:custom-write (shown 'menu-bar #f))
(struct bar-menu* (label items) #:transparent #:property prop:custom-write (shown 'bar-menu (lambda (v) (bar-menu*-label v))))
(struct menu-command* (label action shortcuts on checked? checkable? icon) #:transparent #:property prop:custom-write (shown 'menu-command (lambda (v) (menu-command*-label v))))
(struct submenu* (label items on) #:transparent #:property prop:custom-write (shown 'submenu (lambda (v) (submenu*-label v))))
(define (menu-bar? v) (menu-bar*? v))
(define (bar-menu? v) (bar-menu*? v))
(define (menu-command? v) (menu-command*? v))
(define (submenu? v) (submenu*? v))
;; on: a boolean, or an off-because, which says why it is off
(define (menu-command*-enabled? c) (enabled-value? (menu-command*-on c)))
(define (submenu*-enabled? c) (enabled-value? (submenu*-on c)))
(define (menu-entry-off-because e)
  (define v (cond [(menu-command? e) (menu-command*-on e)] [(submenu? e) (submenu*-on e)] [else #f]))
  (and (off-because? v) v))
(define (on-value v) (if (off-because? v) v (and v #t)))
(define menu-separator 'separator)
(define (menu-separator? v) (eq? v menu-separator))

(define (menu-bar . menus) (menu-bar* (flatten menus)))
(define (bar-menu label . items) (bar-menu* label (flatten items)))
(define (submenu label #:enabled? [enabled? #t] . items) (submenu* label (flatten items) (on-value enabled?)))
;; a submenu's items are checked too: controls/menu.rkt makes the same struct around its own entries, which
;; are not a bar's
(define (menu-entry? v)
  (or (action? v) (menu-command? v) (menu-separator? v) (signal? v)
      (and (submenu? v) (andmap menu-entry? (submenu*-items v)))))
(define (menu-command label action #:shortcut [shortcut #f] #:enabled? [enabled? #t] #:checked? [checked? #f]
                      #:checkable? [checkable? #f] #:icon [icon #f])
  (define shortcuts (cond [(not shortcut) '()] [(and (pair? shortcut) (not (pair? (car shortcut)))) (list shortcut)] [else shortcut]))
  (menu-command* label action shortcuts (on-value enabled?) (and checked? #t) (and (or checkable? checked?) #t) icon))
(define (menu-command-shortcut c)
  (define all (menu-command*-shortcuts c))
  (and (pair? all) (car all)))
(define (menu-command-single-key c) (findf (lambda (s) (null? (cdr (shortcut-keys s)))) (menu-command*-shortcuts c)))
(define (menu-command-check c)
  (cond [(menu-command*-checked? c) 'on] [(menu-command*-checkable? c) 'off] [else #f]))

(define (action->command a)
  (define check (action-check-now a))
  (menu-command (action-title a) a #:shortcut (action-keys-now a) #:enabled? (or (action-offered? a) (action-off-because a) #f)
                #:checked? (eq? check 'on) #:checkable? (and check #t) #:icon (action-icon a)))
(define (menu-command-ready? c edits)
  (define a (menu-command*-action c))
  (if (and (action? a) (action-edit a)) (action-ready? a edits) (menu-command*-enabled? c)))
;; The same as what #:enabled? takes: with the reason, where there is one
(define (menu-command-on c edits)
  (define a (menu-command*-action c))
  (if (and (action? a) (action-edit a)) (or (action-ready? a edits) (action-off-because a edits) #f) (menu-command*-on c)))
(define (menu-bar-ready mb edits)
  ;; the commands inside submenus too
  (define (ready items)
    (for/list ([c (in-list items)])
      (cond [(menu-command? c) (struct-copy menu-command* c [on (menu-command-on c edits)])]
            [(submenu? c) (struct-copy submenu* c [items (ready (submenu*-items c))])]
            [else c])))
  (menu-bar* (for/list ([m (in-list (menu-bar*-menus mb))])
               (bar-menu* (bar-menu*-label m) (ready (bar-menu*-items m))))))
(define (menu-bar-commands mb)
  (define (has-action? items)
    (for/or ([i (in-list items)]) (or (action? i) (signal? i) (and (submenu? i) (has-action? (submenu*-items i))))))
  ;; a command that is no action has no id, so a profile only takes from it the keys that it uses itself
  (define system? (eq? (current-key-profile) system-key-profile))
  (define (now c)
    (define a (menu-command*-action c))
    (define keys (if (action? a) (action-keys-now a) (keys-now #f #f (menu-command*-shortcuts c))))
    (if (equal? keys (menu-command*-shortcuts c)) c (struct-copy menu-command* c [shortcuts keys])))
  (define (as-commands items)
    (append* (for/list ([i (in-list items)])
               (cond [(action? i) (list (action->command i))]
                     [(and (menu-command? i) (not system?)) (list (now i))]
                     [(signal? i) (as-commands (signal-ref i))]
                     [(submenu? i) (list (struct-copy submenu* i [items (as-commands (submenu*-items i))]))]
                     [else (list i)]))))
  (if (or (not system?) (for/or ([m (in-list (menu-bar*-menus mb))]) (has-action? (bar-menu*-items m))))
      (menu-bar* (for/list ([m (in-list (menu-bar*-menus mb))])
                   (bar-menu* (bar-menu*-label m) (as-commands (bar-menu*-items m)))))
      mb))

(define (menu-bar-with-application mb settings about own-menu?)
  (define ours (filter values (list settings about)))
  (define menus (menu-bar*-menus mb))
  (define (has? a) (for/or ([m (in-list menus)]) (and (member a (bar-menu*-items m)) #t)))
  (cond
    [(null? ours) mb]
    [own-menu?
     (menu-bar* (for*/list ([m (in-list menus)]
                            [items (in-value (tidy (remove* ours (bar-menu*-items m))))]
                            #:unless (and (null? items) (pair? (bar-menu*-items m))))
                  (bar-menu* (bar-menu*-label m) items)))]
    [else
     (define with-settings
       (if (and settings (pair? menus) (not (has? settings)))
           (cons (bar-menu* (bar-menu*-label (car menus)) (append (bar-menu*-items (car menus)) (list menu-separator settings))) (cdr menus))
           menus))
     (menu-bar* (if (and about (not (has? about))) (append with-settings (list (bar-menu (word 'help) about))) with-settings))]))
;; items with no separator at an end or beside another
(define (tidy items)
  (define kept
    (for/fold ([kept '()]) ([i (in-list items)])
      (if (and (menu-separator? i) (or (null? kept) (menu-separator? (car kept)))) kept (cons i kept))))
  (reverse (if (and (pair? kept) (menu-separator? (car kept))) (cdr kept) kept)))

(define (bar-items-commands items)
  (append* (for/list ([i (in-list items)])
             (cond [(menu-command? i) (list i)]
                   [(signal? i) (bar-items-commands (signal-ref i))]
                   [(action? i) (list (action->command i))]
                   [(submenu? i) (if (submenu*-enabled? i) (bar-items-commands (submenu*-items i)) '())]
                   [else '()]))))
(define (all-commands mb) (append-map (lambda (m) (bar-items-commands (bar-menu*-items m))) (menu-bar*-menus mb)))
(define (menu-bar-off-because-for mb key mods #:os [os (this-os)])
  (define c (and (not (and (null? mods) (char? key))) (command-of-key (all-commands mb) key mods os #f)))
  (and c (menu-entry-off-because c)))
(define (menu-bar-command-for mb key mods #:os [os (this-os)] #:hidden? [hidden? #f])
  (define commands (all-commands mb))
  (cond
    [(and (null? (current-keys-before)) (null? mods) (char? key)) #f]
    ;; a sequence goes before what its first key does alone
    [(for*/or ([c (in-list commands)] #:when (menu-command*-enabled? c) [s (in-list (menu-command*-shortcuts c))]) (let ([p (shortcut-pressed s key mods #:os os)]) (and (more-keys? p) p)))]
    [else (define c (command-of-key commands key mods os hidden?)) (and c (menu-command*-enabled? c) c)]))
;; The command whose key it is, or that ends with it the sequence of one, whether it is on or off
(define (command-of-key commands key mods os hidden?)
  (define (hit? s) (and s (eq? #t (shortcut-pressed s key mods #:os os))))
  (define shown-by (if hidden? menu-command-single-key menu-command-shortcut))
  (define shown (findf (lambda (c) (hit? (shown-by c))) commands))
  (if shown (and (not hidden?) shown) (findf (lambda (c) (ormap hit? (menu-command*-shortcuts c))) commands)))
(define (bar-items-flat items)
  (define flat
    (append* (for/list ([i (in-list items)])
               (if (submenu? i)
                   (if (submenu*-enabled? i)
                       (append (list menu-separator) (bar-items-flat (submenu*-items i)) (list menu-separator))
                       '())
                   (list i)))))
  ;; no separator first, last, or twice running
  (let loop ([l flat] [prev-sep? #t] [acc '()])
    (cond [(null? l) (reverse (if (and (pair? acc) (menu-separator? (car acc))) (cdr acc) acc))]
          [(and (menu-separator? (car l)) prev-sep?) (loop (cdr l) #t acc)]
          [else (loop (cdr l) (menu-separator? (car l)) (cons (car l) acc))])))

(define (shortcut-key s) (car (reverse s)))
(define (shortcut-mods s) (reverse (cdr (reverse s))))

;; ---- mnemonics ----------------------------------------------------------------------------------

;; The label read once: the text shown and the index of the marked letter in it (or #f).
(define (parse-label label)
  (let loop ([cs (string->list label)] [out '()] [n 0] [mark #f])
    (cond
      [(null? cs) (values (list->string (reverse out)) mark)]
      [(and (char=? (car cs) #\&) (pair? (cdr cs)) (char=? (cadr cs) #\&))
       (loop (cddr cs) (cons #\& out) (add1 n) mark)]
      [(and (char=? (car cs) #\&) (pair? (cdr cs)) (not mark))
       (loop (cdr cs) out n n)]
      [(char=? (car cs) #\&) (loop (cdr cs) out n mark)]
      [else (loop (cdr cs) (cons (car cs) out) (add1 n) mark)])))

(define (menu-label-text label) (let-values ([(text mark) (parse-label label)]) text))
(define (menu-label-mnemonic-index label) (let-values ([(text mark) (parse-label label)]) mark))
(define (menu-label-mnemonic label)
  (let-values ([(text mark) (parse-label label)])
    (and mark (char-downcase (string-ref text mark)))))

;; Marked letters first, so a chosen one never takes a letter a later label marked.
(define (assign-mnemonics labels)
  (define marked (filter values (map menu-label-mnemonic labels)))
  (define (word-starts text)
    (for/list ([c (in-string text)] [i (in-naturals)]
               #:when (and (char-alphabetic? c) (or (zero? i) (char-whitespace? (string-ref text (sub1 i))))))
      (char-downcase c)))
  (define (letters text) (for/list ([c (in-string text)] #:when (or (char-alphabetic? c) (char-numeric? c))) (char-downcase c)))
  (for/fold ([taken marked] [acc '()] #:result (reverse acc)) ([l (in-list labels)])
    (define m (menu-label-mnemonic l))
    (cond
      [m (values taken (cons m acc))]
      [else
       (define text (menu-label-text l))
       (define pick (for/first ([c (in-list (append (word-starts text) (letters text)))] #:unless (memv c taken)) c))
       (values (if pick (cons pick taken) taken) (cons pick acc))])))

;; ---- shortcuts in Mod terms ---------------------------------------------------------------------

;; What 'meta means on each system, and when two keys are one, is keys.rkt's to say.
(define (this-os) (current-key-os))
(define os-mods key-mods-on)

;; the keys that have a word (words.rkt), and those a Mac shows as a sign
(define worded-keys '(enter escape tab backspace delete insert home end page-up page-down left right up down space))
(define mac-key-names
  (hasheq 'enter "↩" 'escape "⎋" 'tab "⇥" 'backspace "⌫" 'delete "⌦" 'home "↖" 'end "↘"
          'page-up "⇞" 'page-down "⇟" 'left "←" 'right "→" 'up "↑" 'down "↓"))
(define (key-text k os)
  (cond
    [(char? k) (if (char=? k #\space) (word 'space) (string (char-upcase k)))]
    [(and (eq? os 'macosx) (hash-ref mac-key-names k #f))]
    [(memq k worded-keys) (word k)]
    [(regexp-match? #rx"^f[0-9]+$" (symbol->string k)) (string-upcase (symbol->string k))]
    [else (string-titlecase (string-replace (symbol->string k) "-" " "))]))

(define (shortcut->string s #:os [os (this-os)])
  (cond
    [(not s) ""]
    [else
     (string-join
      (for/list ([k (in-list (shortcut-keys s))])
        (define keys (if (pair? k) k (list k)))   ; F5 by itself
        (with-mods (shortcut-mods keys) (key-text (shortcut-key keys) os) os))
      " ")]))
;; A click with the keys held, as a command's #:press has it
(define (press->string p #:os [os (this-os)])
  (define all (if (pair? p) p (list p)))
  (with-mods (drop-right all 1) (word (last all)) os))
(define (with-mods mods what os)
  (define ms (os-mods mods os))
  (if (eq? os 'macosx)
      (string-append (apply string-append (for/list ([m (in-list '(control alt shift meta))] #:when (memq m ms))
                                            (case m [(control) "⌃"] [(alt) "⌥"] [(shift) "⇧"] [(meta) "⌘"])))
                     what)
      (string-join (append (for/list ([m (in-list '(control alt shift))] #:when (memq m ms)) (word m)) (list what)) "+")))

;; A letter's case comes from Shift, so it is compared without case; the modifiers as a set.
(define (shortcut-matches? s key mods #:os [os (this-os)])
  (and s (eq? #t (shortcut-pressed s key mods #:os os))))

(module+ test
  (require rackunit (only-in "../tree/signal.rkt" signal signal-set!))
  (define mb (menu-bar (bar-menu "File" (menu-command "Open…" void #:shortcut '(meta #\o)) menu-separator
                                 (menu-command "Quit" void #:shortcut '(meta #\q)))))
  (check-equal? (length (bar-menu*-items (car (menu-bar*-menus mb)))) 3)
  (check-true (menu-separator? (cadr (bar-menu*-items (car (menu-bar*-menus mb))))))
  (check-equal? (shortcut-key '(meta shift #\z)) #\z)
  (check-equal? (shortcut-mods '(meta shift #\z)) '(meta shift))

  (test-case "actions become commands as they are now"
    (define save (action 'save "&Save" #:keys '((meta #\s) f2) #:enabled? #f #:run void))
    (define bar (menu-bar (bar-menu "File" (list save menu-separator) (menu-command "Quit" void))))
    (define items (bar-menu*-items (car (menu-bar*-menus (menu-bar-commands bar)))))
    (check-equal? (car items) (menu-command "&Save" save #:shortcut '((meta #\s) (f2)) #:enabled? #f))
    (check-equal? (length items) 3)
    (check-eq? (menu-bar-commands mb) mb "a bar with no action is itself"))

  (test-case "an entry may be a signal of entries"
    (define a (menu-command "A" void))
    (define more (signal (list a)))
    (define (now) (bar-menu*-items (car (menu-bar*-menus (menu-bar-commands (menu-bar (bar-menu "File" more menu-separator)))))))
    (check-equal? (now) (list a menu-separator))
    (signal-set! more '())
    (check-equal? (now) (list menu-separator)))

  (test-case "Settings and About go where the system has them"
    (define settings (action 'settings "Settings" #:run void)) (define about (action 'about "About" #:run void))
    (define a (menu-command "A" void))
    (define (placed bar own-menu?)
      (map (lambda (m) (cons (bar-menu*-label m) (bar-menu*-items m))) (menu-bar*-menus (menu-bar-with-application bar settings about own-menu?))))
    (define both (menu-bar (bar-menu "File" a menu-separator settings) (bar-menu "Help" about)))
    (check-equal? (placed both #t) (list (list "File" a)))
    (check-equal? (placed both #f) (list (list "File" a menu-separator settings) (list "Help" about)))
    (check-equal? (placed (menu-bar (bar-menu "File" a)) #f) (list (list "File" a menu-separator settings) (list "Help" about))))

  (test-case "a submenu holds what a menu holds, to any depth"
    (define save (action 'save "&Save" #:keys '((meta #\s)) #:run void))
    (define a (menu-command "A" void)) (define b (menu-command "B" void #:shortcut '(meta #\b)))
    (define recent (submenu "Open &Recent" a (submenu "Older" (list b save)) menu-separator a))
    (define bar (menu-bar (bar-menu "File" a recent) (bar-menu "Off" (submenu "None" #:enabled? #f b))))
    (check-true (menu-entry? recent))
    (define now (menu-bar-commands bar))
    (define older (cadr (submenu*-items (cadr (bar-menu*-items (car (menu-bar*-menus now)))))))
    (check-equal? (submenu*-label older) "Older")
    (check-true (menu-command? (cadr (submenu*-items older))) "an action inside is the command it is now")
    (check-equal? (map menu-command*-label (bar-items-commands (bar-menu*-items (car (menu-bar*-menus bar)))))
                  '("A" "A" "B" "&Save" "A"))
    (check-equal? (bar-items-commands (bar-menu*-items (cadr (menu-bar*-menus bar)))) '()
                  "a submenu that is not enabled has no command to run")
    (check-equal? (bar-items-flat (list a recent a))
                  (list a menu-separator a menu-separator b save menu-separator a menu-separator a))
    (check-equal? (bar-items-flat (list recent)) (list a menu-separator b save menu-separator a)))
  (test-case "mnemonic marks"
    (check-equal? (menu-label-text "&File") "File")
    (check-equal? (menu-label-mnemonic "&File") #\f)
    (check-equal? (menu-label-mnemonic "Save &As…") #\a)
    (check-equal? (menu-label-mnemonic-index "Save &As…") 5)
    (check-equal? (menu-label-text "Fish && &Chips") "Fish & Chips")
    (check-equal? (menu-label-mnemonic "Fish && &Chips") #\c)
    (check-false (menu-label-mnemonic "Plain"))
    (check-false (menu-label-mnemonic "Ends with &")))
  (test-case "mnemonics are assigned, distinct, marks first"
    (check-equal? (assign-mnemonics '("File" "Edit" "Format" "View" "Help")) '(#\f #\e #\o #\v #\h))
    (check-equal? (assign-mnemonics '("File" "&Find")) '(#\i #\f))
    (check-equal? (assign-mnemonics '("Go To Line" "Go Back")) '(#\g #\b))
    (check-equal? (assign-mnemonics '("…")) '(#f)))
  (test-case "a command answers to each of its keys; a key that a menu shows is that command's (#296)"
    (define zoom (menu-command "Zoom In" void #:shortcut '((meta #\+) (meta #\=) (f8))))
    (define same (menu-command "Same" void #:shortcut '(meta #\=)))
    (define off (menu-command "Off" void #:shortcut '((meta #\k) (meta #\j)) #:enabled? #f))
    (define plain (menu-command "Plain" void #:shortcut '((meta #\p) (#\x))))
    (check-equal? (menu-command-shortcut zoom) '(meta #\+))
    (check-false (menu-command-shortcut (menu-command "None" void)))
    (check-equal? (menu-command*-shortcuts same) '((meta #\=)))
    (check-equal? (menu-command*-shortcuts (action->command (action 'r "R" #:keys '((meta #\r) f5) #:run void))) '((meta #\r) (f5)))
    (define (run-by bar key mods #:hidden? [hidden? #f])
      (define c (menu-bar-command-for bar key mods #:os 'unix #:hidden? hidden?))
      (and c (menu-command*-label c)))
    (define one (menu-bar (bar-menu "View" (submenu "Zoom" zoom) off plain)))
    (check-equal? (for/list ([k '(#\+ #\= f8 #\j #\k #\-)]) (run-by one k (if (char? k) '(control) '())))
                  '("Zoom In" "Zoom In" "Zoom In" #f #f #f))
    (check-equal? (run-by one #\+ '(control shift)) "Zoom In" "Shift made the sign")
    (check-false (run-by one #\x '()) "a plain character is text")
    (check-equal? (for/list ([k '(#\+ #\=)]) (run-by one k '(control) #:hidden? #t)) '(#f "Zoom In"))
    (define two (menu-bar (bar-menu "View" zoom same)))
    (check-equal? (run-by two #\= '(control)) "Same" "the later one shows it")
    (check-false (run-by two #\= '(control) #:hidden? #t)))
  (test-case "keys in sequence (#573)"
    (define save (menu-command "Save" void #:shortcut '((sequence (control #\x) (control #\s)) (meta #\s))))
    (define close (menu-command "Close" void #:shortcut '(sequence (control #\x) #\k)))
    (define bar (menu-bar (bar-menu "File" save close (menu-command "Cut" void #:shortcut '(control #\x)))))
    (define (run-by key mods before #:hidden? [hidden? #f])
      (define c (parameterize ([current-keys-before before]) (menu-bar-command-for bar key mods #:os 'macosx #:hidden? hidden?)))
      (if (menu-command? c) (menu-command*-label c) c))
    (define x '(((control #\x))))
    (check-true (more-keys? (run-by #\x '(control) '())))
    (check-equal? (run-by #\k '() x) "Close")
    (check-false (run-by #\q '() x))
    (check-false (run-by #\k '() '()))
    (check-equal? (run-by #\s '(control) x #:hidden? #t) "Save" "the system's own bar hears no sequence")
    (check-false (run-by #\s '(meta) '() #:hidden? #t) "but it hears this")
    (check-equal? (list (menu-command-single-key save) (menu-command-single-key close)) '((meta #\s) #f))
    (check-equal? (shortcut->string (menu-command-shortcut close) #:os 'unix) "Ctrl+X K"))
  (test-case "shortcuts in Mod terms"
    (check-equal? (shortcut->string '(meta #\o) #:os 'unix) "Ctrl+O")
    (check-equal? (shortcut->string '(meta shift #\z) #:os 'windows) "Ctrl+Shift+Z")
    (check-equal? (shortcut->string '(meta shift #\z) #:os 'macosx) "⇧⌘Z")
    (check-equal? (shortcut->string '(control meta #\f) #:os 'unix) "Ctrl+F")
    (check-equal? (shortcut->string '(alt f4) #:os 'windows) "Alt+F4")
    (check-equal? (shortcut->string '(meta page-down) #:os 'unix) "Ctrl+PgDn")
    (check-equal? (shortcut->string 'f5) "F5")
    (check-equal? (shortcut->string #f) "")
    (check-true (shortcut-matches? '(meta #\o) #\o '(control) #:os 'unix))
    (check-true (shortcut-matches? '(meta shift #\z) #\Z '(shift control) #:os 'windows))
    (check-false (shortcut-matches? '(meta #\o) #\o '(control shift) #:os 'unix))
    (check-false (shortcut-matches? '(meta #\o) #\o '(control) #:os 'macosx))
    (check-true (shortcut-matches? '(meta #\o) #\o '(meta) #:os 'macosx))
    (check-true (shortcut-matches? '(f5) 'f5 '() #:os 'unix))
    (check-false (shortcut-matches? #f #\o '()))))
