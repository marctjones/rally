#lang scribble/manual
@; Elements that move, come and go, and springs (rally #359). Included by rally.scrbl, in "Transitions".
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "motion-place"]{Moving, coming and going}
@declare-exporting[rally/element rally]
@margin-note{Everything here may still change before the first stable release.}

A @tech{transition} may also cover three names that are no property. Each must be named in @racket[#:of]:

@itemlist[
@item{@racket['place]: when an element gets another place in its container, it is drawn on its way there. To the pointer, the
keyboard and assistive technology it is there at once. Nothing moves slowly while the window changes its size.}
@item{@racket['arrive]: an element that joins a container that already shows fades in, as does an overlay that opens. What comes with its
window or its panel is there at once.}
@item{@racket['leave]: when an element is taken out, its picture fades where it was, below what is there now. The element itself
is gone at once.}]

@racketblock[
(define-element-style moving-row-style
  [transition (list (transition 'motion-normal #:of '(place) #:easing (spring #:bounce 1/5))
                    (transition 'motion-fast #:of '(arrive leave)))])]

The rows of a @racket[keyed-view] in such a style move when the list is put in another order, since each keeps its element.

Rally's own theme uses such transitions in lists: the part @racket[indicator] of a @racket[list-view] has one of @racket['place], by which the
mark of the selected row slides to the row selected next, and the list has one of @racket['scroll], the time that a notch of a mouse's wheel
takes. A trackpad's scrolling is always followed at once.

@defproc[(spring [#:bounce bounce (real-in 0 9/10) 0]) easing/c]{An easing that goes as a weight on a spring does. With a
@racket[bounce] above 0 it goes past the end and comes back, the more the larger it is. The transition's duration says about when it is
first there; settling takes longer.}

@defthing[prop:interpolate struct-type-property?]{For a struct whose values a transition can go between: a procedure of two values of
that type and a number, 0 at the first and 1 at the second, which gives the value there. The number goes outside 0 to 1 where an easing does.}

@racketblock[
(struct angle (degrees) #:transparent
  #:property prop:interpolate
  (lambda (a b t)
    (angle (+ (angle-degrees a) (* t (- (angle-degrees b) (angle-degrees a)))))))]
