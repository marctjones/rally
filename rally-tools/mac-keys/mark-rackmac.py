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
