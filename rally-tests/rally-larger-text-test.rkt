#lang racket/base
;; What stands beside text when the system's text size changes: it grows, is measured again, and what has no room goes on below. Headless.
(require rackunit racket/list "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/mechanisms/menu-bar.rkt" "../rally/private/elements/menu-strip.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/image.rkt"
         "../rally/private/controls/tabs.rkt" "../rally/private/controls/toolbar.rkt" "../rally/private/controls/icon-button.rkt" "../rally/private/controls/simple.rkt" "../rally/private/theme/default.rkt" (except-in "../rally/private/host/headless.rkt" make-headless) (only-in "../rally/private/entry/with-menus.rkt" make-headless))

(define large (rally-theme #:text-scale 2))
(define (grow! hl) (root-set-theme! (headless-root hl) large) (headless-frame! hl))
(define (size-of el) (let ([b (element-bounds el)]) (cons (rect-w b) (rect-h b))))
(define (rows-of strip) (map accessibility-node-bounds (accessibility-node-children (accessibility-root strip))))

(test-case "tabs are measured again when the text size changes, so that no name lies over the next (#719)"
  (define t (tabs (list (tab 1 "Library" (text "a")) (tab 2 "Outline" (text "b") #:icon 'folder))))
  (define hl (make-headless t #:width 500 #:height 100 #:theme light-theme))
  (define before (rows-of (tabs-strip t)))
  (grow! hl)
  (define after (rows-of (tabs-strip t)))
  (define fresh (tabs (list (tab 1 "Library" (text "a")) (tab 2 "Outline" (text "b") #:icon 'folder))))
  (make-headless fresh #:width 500 #:height 100 #:theme large)
  (check-equal? after (rows-of (tabs-strip fresh)))
  (check-true (> (rect-w (first after)) (* 1.5 (rect-w (first before))))))

(test-case "an icon and a check box are as many times as large as the text, and an icon with a size keeps it (#719)"
  (define plain (icon 'folder #:size #f)) (define promised (icon 'folder)) (define own (icon 'folder #:size 12)) (define save (icon-button 'save #:name "Save")) (define check (checkbox "Wrap"))
  (define hl (make-headless (column #:align 'start plain own (toolbar save) check) #:width 400 #:height 300 #:theme light-theme))
  (define box (car (element-children check)))
  (define before (map size-of (list plain own box)))
  (define button-before (size-of save))
  (check-equal? before '((16 . 16) (12 . 12) (16 . 16)))
  (grow! hl)
  (check-equal? (map size-of (list plain own box)) '((32 . 32) (12 . 12) (32 . 32)))
  (check-true (>= (car (size-of save)) (+ 16 (car button-before)))))

(test-case "titles that a menu bar has no room for go on in a line below, where they are seen and pressed (#719)"
  (define pressed #f)
  (define bar (apply menu-bar (for/list ([name '("File" "Edit" "View" "Insert" "Format" "Help")]) (bar-menu name (menu-command "First" (lambda () (set! pressed name)))))))
  (for ([direction '(ltr rtl)])
    (define content (text "content"))
    (define frame (menu-bar-frame content #:bar bar #:os 'unix))
    (define hl (make-headless (column #:direction direction #:align 'stretch frame) #:width 420 #:height 300 #:theme light-theme))
    (set-property! frame 'grow 1) (headless-frame! hl)
    (define strip (menu-bar-frame-strip frame))
    (define (titles) (for/list ([i 6]) (menu-strip-title-rect strip i)))
    (define line (rect-h (element-bounds strip)))
    (check-equal? (length (remove-duplicates (map rect-y (titles)))) 1 "one line, where there is room")
    (grow! hl)
    (define now (titles))
    (check-equal? (length (remove-duplicates (map rect-y now))) 2)
    (check-true (for/and ([r now]) (and (>= (rect-x r) 0) (<= (rect-right r) 420) (<= (rect-bottom r) (rect-h (element-bounds strip))))) "all of them are in the bar")
    (check-equal? (rect-y (element-bounds content)) (rect-h (element-bounds strip)) "what the window shows starts below both lines")
    (define help (last now))
    (define at (element-absolute-bounds strip))
    (headless-click! hl (+ (rect-x at) (rect-x help) 5) (+ (rect-y at) (rect-y help) 5))
    (headless-frame! hl)
    (check-equal? (menu-strip-open-index strip) 5)))
