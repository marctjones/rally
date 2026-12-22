#lang racket/base
;; Menus (layer 4): a function over the items primitive with role 'menu. An element's
;; 'context-menu property builds one, and the root opens it at the pointer (root.rkt); a drawn menu
;; bar (elements/menu-strip.rkt) opens one under each title.
;;
;;   (button "Copy" #:context-menu (lambda () (menu (list (menu-item "Copy" copy!)
;;                                                        menu-separator
;;                                                        (menu-item "Paste" paste! #:enabled? #f)))))
;;
;;   (menu-item label action #:enabled? #t #:shortcut #f #:check #f #:icon #f)
;;       a command: action is a thunk, run after the menu closes. shortcut: the text shown at the
;;       right ("Ctrl+O"). check: #f, or 'off or 'on for a check item (a mark shows when 'on).
;;       icon: #f or an icon's name, shown before the label; a check item shows its mark there instead.
;;       The label may mark a mnemonic with "&" (menu-bar.rkt's menu-label-text): the mark is not
;;       shown, and the letter alone runs the item.
;;   an action (action.rkt) is an entry too: its title, its first shortcut in the system's terms, its
;;       icon, and whether it is enabled and checked when the menu opens. A list of entries is all an element's #:context-menu
;;       needs: (button "Copy" #:context-menu (list copy paste menu-separator select-all))
;;   menu-separator                                         a line between groups
;;   (menu entries #:on-close thunk #:keys hash)            the element; (menu-entries m) gives them
;;       back. on-close runs when an item runs, before its action. keys: more key bindings, as an
;;       element's #:keys (a menu bar's Left and Right)
;;   (menu-set-entries! m entries)   new entries for an open menu, in place: the same element, the
;;                                   highlight kept on the same position
;;
;; Keys and pointer are the items primitive's menu profile: Up and Down over the enabled items,
;; wrapping; Home, End; a letter jumps (or runs the item it marks); Return, Space or a click runs;
;; Escape closes (the root's).
(require racket/contract/base "../private/element.rkt" "../action.rkt" "../root.rkt" "../item-source.rkt" (only-in "../icon.rkt" icon-name?)
         (only-in "../menu-bar.rkt" menu-label-text menu-label-mnemonic menu-separator shortcut->string)
         "../elements/list-view.rkt")
(struct menu-item (label action enabled? shortcut check icon) #:transparent)
(define entries/c (listof (or/c menu-item? 'separator)))
(define given/c (listof (or/c menu-item? action? 'separator)))
(define keys/c (hash/c (or/c char? symbol? (listof (or/c char? symbol?))) (procedure-arity-includes/c 0)
                       #:flat? #t))
(provide (contract-out
          [menu (->* (given/c) (#:on-close (or/c #f (-> any)) #:keys keys/c) element?)]
          [rename make-menu-item menu-item
                  (->* (string? (-> any)) (#:enabled? boolean? #:shortcut (or/c #f string?)
                                           #:check (or/c #f 'off 'on) #:icon (or/c #f icon-name?))
                       menu-item?)]
          [menu? (-> any/c boolean?)]
          [menu-entries (-> menu? entries/c)]
          [menu-set-entries! (-> menu? given/c void?)]
          [menu-highlight (-> menu? (or/c #f exact-nonnegative-integer?))]
          [menu-activate! (-> menu? exact-nonnegative-integer? void?)])
         menu-separator menu-item? menu-item-label menu-item-enabled? menu-item-shortcut menu-item-action
         menu-item-check menu-item-icon)

(define (make-menu-item label action #:enabled? [enabled? #t] #:shortcut [shortcut #f] #:check [check #f] #:icon [icon #f])
  (menu-item label action enabled? shortcut check icon))
(define (as-item e)
  (cond [(action? e)
         (define keys (action-keys e))
         (menu-item (action-title e) e (action-offered? e) (and (pair? keys) (shortcut->string (car keys)))
                    (action-check-now e) (action-icon e))]
        [else e]))
;; menu-separator is menu-bar.rkt's, the same binding, so both modules can be required together

;; entries are keyed by position, so two items with the same label stay distinct, and a menu given
;; new entries keeps its highlight where it was
(define (entries-source entries)
  (define (command p) (and (menu-item? (cdr p)) (cdr p)))
  (list-source (for/list ([e (in-list entries)] [i (in-naturals)]) (cons i e))
               #:key car
               #:presents cdr
               #:label (lambda (p) (if (command p) (menu-label-text (menu-item-label (command p))) ""))
               #:enabled? (lambda (p) (and (command p) (menu-item-enabled? (command p))))
               #:detail (lambda (p) (and (command p) (menu-item-shortcut (command p))))
               #:checked? (lambda (p) (and (command p) (menu-item-check (command p))))
               ;; the mark of a check item is in the icon's place
               #:icon (lambda (p) (and (command p) (not (menu-item-check (command p))) (menu-item-icon (command p))))
               #:separator? (lambda (p) (eq? (cdr p) menu-separator))))

;; Runs entry i, as a click on it does: the menu closes, then on-close, then the action.
(define (menu-activate! el i)
  (define entries (menu-entries el))
  (define e (and (< i (length entries)) (list-ref entries i)))
  (when (and (menu-item? e) (menu-item-enabled? e))
    (define owner (element-owner (element-root el)))
    (define r (and owner (owner 'root)))
    (when r (root-close-overlay! r el))
    (define on-close (hash-ref (element-data el) 'menu-on-close #f))
    (when on-close (perform on-close))
    (if r
        (root-perform! r (menu-item-action e) #:from (hash-ref (element-data el) 'opened-at #f))
        (perform (menu-item-action e))))
  (void))

;; The letters the entries mark, each bound to run its entry; extra bindings (a bar's) are kept.
(define (bind-keys! el)
  (define entries (menu-entries el))
  (define marks
    (for/fold ([h (hash)]) ([e (in-list entries)] [i (in-naturals)])
      (define m (and (menu-item? e) (menu-label-mnemonic (menu-item-label e))))
      (if m (hash-set h m (lambda () (menu-activate! el i))) h)))
  (set-property! el 'keys (for/fold ([h (hash-ref (element-data el) 'menu-keys (hash))]) ([(k v) (in-hash marks)])
                            (hash-set h k v))))

(define (menu given #:on-close [on-close #f] #:keys [keys (hash)])
  (define entries (map as-item given))
  (define el
    (list-view #:source (entries-source entries) #:role 'menu #:style 'menu
               #:on-activate (lambda (p) (menu-activate! el (car p)))))
  (hash-set! (element-data el) 'menu-entries entries)
  (hash-set! (element-data el) 'menu-on-close on-close)
  (hash-set! (element-data el) 'menu-keys keys)
  (bind-keys! el)
  el)

(define (menu-set-entries! el given)
  (define entries (map as-item given))
  (unless (equal? entries (menu-entries el))
    (define sel (menu-highlight el))
    (hash-set! (element-data el) 'menu-entries entries)
    (set-property! el 'source (entries-source entries))
    (set-property! el 'selected (and sel (< sel (length entries)) (menu-item? (list-ref entries sel)) sel))
    (bind-keys! el))
  (void))

(define (menu? v)
  (and (list-view? v) (eq? (list-view-role v) 'menu) (hash-has-key? (element-data v) 'menu-entries)))
(define (menu-entries m) (hash-ref (element-data m) 'menu-entries))
;; The index of the highlighted entry, or #f.
(define (menu-highlight m) (property m 'selected))

;; An element's #:context-menu given as a list is built here.
;; One that comes made has its editing
;; commands shown as the element it opens at can do them now.
(set-context-menu-maker!
 (lambda (given edits)
   (define (ready e)
     (define a (and (menu-item? e) (menu-item-action e)))
     (if (and (action? a) (action-edit a)) (struct-copy menu-item e [enabled? (action-ready? a edits)]) e))
   (define el (if (list? given) (menu given) given))
   (when (menu? el) (menu-set-entries! el (map ready (menu-entries el))))
   el))
