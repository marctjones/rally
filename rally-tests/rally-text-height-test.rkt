#lang racket/base
;; A text view that is as high as its text (#:lines 'all, rally #582): in a column, a grid and a scroll area, as the text, the width, the size of the
;; letters or an element in the text changes; and no higher than it is let be.
(require rackunit racket/list racket/string "../rally/private/base/text-lib.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/tree/text-decoration.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt"
         "../rally/private/elements/text-view.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/button.rkt"
         "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/page-layout.rkt" "../rally/private/mechanisms/text-view-state.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (host el w h) (define hl (make-headless el #:width w #:height h #:theme light-theme)) (headless-frame! hl) hl)
(define (high el) (rect-h (element-bounds el)))
(define (lines n) (string-join (for/list ([i n]) (format "line ~a" i)) "\n"))
;; The caret's place at the text's end is the last of what has to be in the view.
(define (ends-at el) (rect-bottom (text-view-position-rect el (editor-state-length (text-view-document el)))))
(define (check-fits el [what ""]) (check-true (<= 0 (- (high el) (ends-at el)) 8) (format "~a: ~a high, the text ends at ~a" what (high el) (ends-at el))))
(define (type! hl str) (for ([c (in-string str)]) (headless-key! hl (if (char=? c #\newline) 'enter c))) (headless-frame! hl))

(test-case "in a column it is as high as its text, what is under it follows, and nothing is scrolled"
  (define el (text-view (text-document (lines 3)) #:lines 'all))
  (define after (text "after"))
  (define hl (host (column el after) 300 600))
  (define three (high el))
  (check-fits el "three lines")
  (check-equal? (rect-y (element-bounds after)) three)
  (root-focus! (headless-root hl) el)
  (text-view-select! el (editor-state-length (text-view-document el)) (editor-state-length (text-view-document el)))
  (type! hl "\nmore\nand more")
  (check-fits el "five lines")
  (check-equal? (rect-y (element-bounds after)) (high el))
  (check-equal? (text-view-state-top (text-view-state-of el)) 0)
  (check-true (zero? (text-view-state-offset (text-view-state-of el))))
  (text-view-run! el 'undo) (text-view-run! el 'undo) (text-view-run! el 'undo)
  (set-property! el 'document (text-document "one")) (headless-frame! hl)
  (check-fits el "one line")
  (check-true (< (high el) three)))

(test-case "the width, the zoom and the wrapping of long lines are reckoned with"
  (define el (text-view (text-document (make-string 400 #\a)) #:lines 'all))
  (define hl (host (column el) 600 900))
  (define wide (high el))
  (check-fits el "wide")
  (headless-resize! hl 200 900) (headless-frame! hl)
  (check-true (> (high el) (* 2 wide)))
  (check-fits el "narrow")
  (set-property! el 'zoom 1.5) (headless-frame! hl)
  (check-fits el "zoomed")
  (set-property! el 'wrap? #f) (headless-frame! hl)
  (check-true (< (high el) wide))
  (set-property! el 'lines 4) (headless-frame! hl)
  (define four (high el))
  (set-property! el 'lines 'all) (headless-frame! hl)
  (check-true (< (high el) four)))

(test-case "a grid's auto row follows it"
  (define el (text-view (text-document "one") #:lines 'all))
  (define under (text "under" #:grid-row 1))
  (define hl (host (grid #:columns (list (fr 1)) #:rows (list auto auto) el under) 300 600))
  (check-fits el)
  (set-property! el 'document (text-document (lines 12))) (headless-frame! hl)
  (check-fits el)
  (check-equal? (rect-y (element-bounds under)) (high el)))

(test-case "with a greatest height it scrolls from there on"
  (define el (text-view (text-document (lines 2)) #:lines 'all #:max-height 100))
  (define hl (host (column el) 300 600))
  (check-fits el)
  (set-property! el 'document (text-document (lines 40))) (headless-frame! hl)
  (check-equal? (high el) 100)
  (text-view-scroll-to! el 200) (headless-frame! hl)
  (check-true (> (text-view-state-top (text-view-state-of el)) 0))
  (set-property! el 'document (text-document (lines 2))) (headless-frame! hl)
  (check-fits el)
  (check-equal? (text-view-state-top (text-view-state-of el)) 0))

(test-case "elements in the text count at the height they turn out to have"
  (define (tall key h) (virtual-text 0 (inline-view (inputs button-type #:key key #:height h (inputs text-type "b")))))
  (define el (text-view (text-document (lines 2)) #:lines 'all #:decorations (decoration-set (list (tall 'a 120)))))
  (define hl (host (column el) 300 600))
  (check-true (> (high el) 120))
  (check-fits el)
  (set-property! el 'decorations (decoration-set (list (tall 'a 200)))) (headless-frame! hl)
  (check-true (> (high el) 200))
  (check-fits el))

(test-case "in a scroll area the area scrolls it, and the wheel is the area's"
  (for ([scale (in-list '(1 1.25 1.5 2))])
    (define el (text-view (text-document (lines 300)) #:lines 'all))
    (define area (scroll-area el))
    (define hl (make-headless area #:width 300 #:height 200 #:scale scale #:theme light-theme))
    (headless-frame! hl)
    (check-fits el)
    (root-pointer! (headless-root hl) 'wheel 100 100 #:dy 3) (headless-frame! hl)
    (check-true (> (scroll-area-offset area) 0) (format "at ~a" scale))
    (check-equal? (text-view-state-top (text-view-state-of el)) 0)))

(test-case "on sheets of paper it is as high as all of them"
  (define el (text-view (text-document (lines 100)) #:lines 'all #:pages (page-setup)))
  (define hl (host (scroll-area el) 900 600))
  (define n (text-view-page-count el))
  (check-true (> n 1))
  (check-true (> (high el) (* n 700)))
  (check-true (< (high el) (* (add1 n) 900))))
