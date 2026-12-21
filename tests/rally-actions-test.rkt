#lang racket/base
;; Actions (docs/DESIGN.md §11, rally #121): one list of actions makes a menu bar, a toolbar and a
;; context menu, and the three agree on titles, shortcuts and what is enabled. Headless.
(require rackunit racket/list
         "../element.rkt" "../action.rkt" "../signal.rkt" "../layout.rkt" "../root.rkt" "../menu-bar.rkt"
         "../accessibility.rkt" "../geom.rkt"
         "../elements/button.rkt" "../elements/menu-strip.rkt" "../controls/toolbar.rkt" "../controls/menu.rkt"
         "../controls/icon-button.rkt" "../theme/default.rkt" "../host/headless.rkt")

(define ran '())
(define (note id) (lambda () (set! ran (cons id ran))))
(define dirty? (signal #f))
(define save (action 'save "&Save" #:keys '((meta #\s)) #:enabled? dirty? #:run (note 'save)))
(define close (action 'close "Close" #:keys '((meta #\w)) #:run (note 'close)))
(define commands (list save menu-separator close))

(define (window)
  (define bar (apply toolbar commands))
  (define body (column #:grow 1 #:context-menu commands bar (button "Elsewhere")))
  (define f (menu-bar-frame body #:bar (menu-bar (bar-menu "File" commands)) #:os 'unix))
  (values f bar body (make-headless f #:width 400 #:height 300 #:theme light-theme)))
(define (center el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))

(test-case "the menu bar, a toolbar and a context menu from one list"
  (define-values (f bar body hl) (window))
  (define r (headless-root hl))
  (define strip (menu-bar-frame-strip f))
  ;; the toolbar: a button each, named by the title without its mark, and a divider
  (define buttons (filter button? (element-children bar)))
  (check-equal? (map (lambda (b) (second (accessibility-tree b))) buttons) '("Save" "Close"))
  (check-equal? (map element-enabled? buttons) '(#f #t))
  (check-equal? (length (element-children bar)) 3)
  ;; the menu bar's menu
  (headless-key! hl #\f #:mods '(alt))
  (define (shown m) (for/list ([e (in-list (menu-entries m))])
                      (if (menu-item? e) (list (menu-item-label e) (menu-item-enabled? e)) e)))
  (check-equal? (shown (menu-strip-open-menu strip)) '(("&Save" #f) separator ("Close" #t)))
  (check-equal? (menu-item-shortcut (first (menu-entries (menu-strip-open-menu strip)))) "Ctrl+S")
  (headless-key! hl 'escape) (headless-key! hl 'escape)
  ;; the context menu, from the list itself
  (define-values (x y) (center body))
  (headless-right-click! hl x y)
  (define ctx (first (root-overlays r)))
  (check-equal? (shown ctx) '(("&Save" #f) separator ("Close" #t)))
  (menu-activate! ctx 2)
  (check-equal? ran '(close))
  ;; enabling the action reaches all three, and its key in the bar
  (check-false (headless-key! hl #\s #:mods '(control)))
  (signal-set! dirty? #t)
  (headless-frame! hl)
  (check-equal? (map element-enabled? buttons) '(#t #t))
  (check-true (headless-key! hl #\s #:mods '(control)))
  (check-equal? ran '(save close))
  (headless-right-click! hl x y)
  (check-equal? (shown (first (root-overlays r))) '(("&Save" #t) separator ("Close" #t)))
  (menu-activate! (first (root-overlays r)) 0)
  (define-values (bx by) (center (first buttons)))
  (headless-click! hl bx by)
  (check-equal? ran '(save save save close)))

(test-case "an icon button takes its name from its action"
  (define b (icon-button 'save #:action save))
  (check-equal? (second (accessibility-tree b)) "Save")
  (check-equal? (property b 'tooltip) "Save"))

(test-case "a thunk may give the list, or #f for no menu"
  (define which (box commands))
  (define b (button "B" #:context-menu (lambda () (unbox which))))
  (define hl (make-headless (column #:align 'start b) #:theme light-theme))
  (define-values (x y) (center b))
  (headless-right-click! hl x y)
  (check-equal? (length (root-overlays (headless-root hl))) 1)
  (headless-key! hl 'escape)
  (set-box! which #f)
  (headless-right-click! hl x y)
  (check-equal? (root-overlays (headless-root hl)) '()))

(test-case "contracts"
  (check-exn exn:fail:contract? (lambda () (action 'a "A" #:keys '((hyper #\s)) #:run void)))
  (check-exn exn:fail:contract? (lambda () (action "a" "A" #:run void))))
