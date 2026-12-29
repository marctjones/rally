# marks in a scratch copy of Rackmac (#690)
import sys
f = sys.argv[1] + '/rackmac-shell/typing.rkt'; s = open(f).read()
def sub(a, b):
    global s
    assert s.count(a) == 1, a
    s = s.replace(a, b)
sub('         "workspace.rkt")', '         "workspace.rkt" "../rally/rally/private/drawing/marks.rkt")')
sub("  (let ([its (hash-ref turns id)])\n", "  (let ([its (begin (mark! 'turn) (hash-ref turns id))])\n")
sub("    more))", "    (mark! 'turned)\n    more))")
sub("  (define waited? (positive? (hash-count turns)))", "  (mark! 'send)\n  (define waited? (positive? (hash-count turns)))")
sub("(ended id number answer frame)))", "(ended id number answer frame)))\n     (mark! (if outcome 'answered 'given-up))")
open(f, 'w').write(s)
# what is asked of the parts for each key, asked once instead: how much of a key it is
f = sys.argv[1] + '/rackmac-shell/menus.rkt'; s = open(f).read()
sub("(define (commands-apply ctx)\n  (define answers (make-hash))", '(require (only-in "../rally/rally/private/drawing/marks.rkt" try?))\n(define the-answers (make-hash))\n(define (commands-apply ctx)\n  (define answers (if (try? "menus") the-answers (make-hash)))')
open(f, 'w').write(s)
f = sys.argv[1] + '/rackmac-shell/decorations.rkt'; s = open(f).read()
sub("(define (given kind w view . arguments)\n", '(require (only-in "../rally/rally/private/drawing/marks.rkt" try?))\n(define the-given (make-hash))\n(define (given kind w view . arguments)\n  (if (try? "decor") (hash-ref! the-given (cons kind view) (lambda () (apply asked-given kind w view arguments))) (apply asked-given kind w view arguments)))\n(define (asked-given kind w view . arguments)\n')
open(f, 'w').write(s)
