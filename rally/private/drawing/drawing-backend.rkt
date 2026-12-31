#lang racket/base
;; What draws for Rally (layer 0; docs/DESIGN.md §6 "Drawing", rally #364 and #372): one value that holds everything a
;; rasteriser does, so that another can take its place. Skia's is drawing/skia/backend.rkt, and drawing/current-backend.rkt
;; has it in use. All that goes in is Rally's own data: display lists (gfx.rkt says what their operations are),
;; pictures, and runs of text (drawing/shaped-text.rkt).
;;
;;   name           a symbol
;;   features       what it does that another may not, as symbols:
;;                    blur            a glass operation blurs what is under it; without, its tint alone is laid
;;                    clear           a part of any frame can be made transparent, not only of one made so
;;                    font-features   a font's OpenType features work
;;                    system-font     the family 'system is the desktop's own interface font. On macOS that is San Francisco,
;;                                    which has no name of its own that can be asked for
;;   families       -> the names of the font families text can be drawn in
;;   add-font!      path family -> whether text can now use the font in that file, by that name, in this process
;;   shape          runs, the width to wrap at or #f, 'ltr, 'rtl or 'auto, the first line's indent, and whether to widen the
;;                  spaces of the lines that wrap, so that they fill the width: they wrap where they would without
;;                  -> whether the paragraph is right to left, its layout-lines, and a handle. Runs that share one ink
;;                  have the ink #f, which the drawing gives. The backend sees to letting go of what the handle holds.
;;                  A line's clusters are cut by the characters a reader sees (rally-text's graphemes): a ligature is shared out among
;;                  those that start in it, and an accent is one with its letter
;; Where a caret can stand in what `shape` made, asked with its handle. Positions are characters of the paragraph, an affinity is 'before or 'after,
;; and places are from the paragraph's top left corner (text-layout.rkt says what each means):
;;   caret          handle, position, affinity -> the caret's rectangle, of width 0
;;   hit            handle, x, y -> the position nearest that point, and its affinity
;;   range-rects    handle, from, to (no less than from) -> the rectangles the range covers: line by line, each line's from the left, those that touch joined
;;   step           handle, position, affinity, 'left or 'right, n -> position, affinity and #t: the nth step that way, from 1, each over the next
;;                  character as drawn; or, when there are fewer steps than n, the place the caret stays at, and #f
;;   read-picture   bytes of a file, and how many pixels it may have or #f -> a picture at scale 1, its size as (cons wide high)
;;                  when it has more, for which no room is made, or #f when they hold none
;;   write-picture  picture, 'png or 'jpeg -> bytes of a file
;;   make-frame     wide high scale transparent? kinds -> a frame. kinds: what the host can show besides pixels, the best
;;                  first, by the names of frame-kind. And, if there is one, an old frame that nobody will draw on or read
;;                  again: its memory may become the new one's, so that a window being resized does not take new memory
;;                  for all its pixels at each step. And, if there is one, the memory that a frame of pixels is to be on, as (cons pointer stride), where a
;;                  host shows what it gave: it holds anything, and is not Racket's to move
;;   paint          frame, display list, rectangles -> #t. The rectangles, none of which overlap, are made transparent
;;                  first; then the list is laid over what the frame holds. When it returns, a frame of pixels can be
;;                  read. #f: what the frame was on is lost (a GPU's memory can be); make another, and paint all of it
;;   read-frame     frame -> its pixels, copied, as a picture; every kind can be read, though not always fast
;;   join-paths     two paths and 'union, 'intersect or 'subtract -> what is in either, in both, or in the first alone, as a path; an error when
;;                  it cannot be worked out
;;   in-path?       path, x, y -> whether the place is inside
;;   along-path     path, a distance -> how long the path is, and x, y, dx, dy: the place so far along it, or its nearest end, and the way it goes
;;                  there, 1 long, or 0 for a path of no length
;;   start-pdf      what the document says of itself, the parts of its pages (page-structure.rkt) -> two procedures that write a PDF, a page at a time: page -> the next bytes of its file, and -> the last. Once a page
;;                  is written nothing holds its pictures. The second is called once, also for a document that is given up
;;   start-xps      -> two procedures that write an XPS document, which is what Windows prints, a page at a time: page -> the next bytes of its
;;                  file, and title -> the last. The second is called once, also for a document that is given up
;;
;; A frame is what a window, a popup or a picture is drawn on, wide x high of its own pixels, `scale` of them to a unit.
;; kind 'pixels: pointer is memory that holds premultiplied BGRA, stride bytes from one row to the next. Every backend
;; can make it, and does when it knows none of the kinds asked for. Any other kind is a texture on a GPU, which
;; pointer names in that system's own way, and stride is #f: for 'metal, on macOS, a MTLTexture of the device in
;; drawing/metal.rkt, drawn on through the queue there. The backend made it, and lets go of it when nothing holds
;; the frame any more. own: the backend's, for nobody else to read.
(require racket/contract/base (only-in ffi/unsafe cpointer? memcpy ptr-add) "../base/geom.rkt" "path.rkt" "picture.rkt" (submod "picture.rkt" stored) "shaped-text.rkt" "page-structure.rkt")
(define count/c exact-positive-integer?)
(define scale/c (and/c rational? (>/c 0)))
(provide
 (contract-out
  [struct drawing-backend
    ([name symbol?]
     [features (listof symbol?)]
     [families (-> (listof string?))]
     [add-font! (-> path? string? boolean?)]
     [shape (-> (listof styled-run?) (or/c #f (>=/c 0)) (or/c 'auto 'ltr 'rtl) real? boolean? (values boolean? (listof layout-line?) any/c))]
     ;; only that they are procedures of so many: a contract's wrapper, made anew at each asking, allocates several times what the answer does, and every key asks
     [caret (procedure-arity-includes/c 3)]
     [hit (procedure-arity-includes/c 3)]
     [range-rects (procedure-arity-includes/c 3)]
     [step (procedure-arity-includes/c 5)]
     [read-picture (-> bytes? (or/c #f count/c) (or/c #f picture? (cons/c count/c count/c)))]
     [write-picture (-> picture? (or/c 'png 'jpeg) bytes?)]
     [make-frame (->* (count/c count/c scale/c boolean? (listof symbol?)) ((or/c #f frame?) (or/c #f (cons/c cpointer? count/c))) frame?)]
     [paint (-> frame? list? (listof rect?) boolean?)]
     [read-frame (-> frame? picture?)]
     [join-paths (-> drawing-path? drawing-path? (or/c 'union 'intersect 'subtract) drawing-path?)]
     [in-path? (-> drawing-path? rational? rational? boolean?)]
     [along-path (-> drawing-path? rational? (values rational? rational? rational? rational? rational?))]
     [start-pdf (-> document-info? (listof part?) (values (-> pdf-page? bytes?) (-> bytes?)))]
     [start-xps (-> (values (-> pdf-page? bytes?) (-> string? bytes?)))])]
  [struct frame ([backend drawing-backend?] [wide count/c] [high count/c] [scale scale/c] [transparent? boolean?]
                 [kind symbol?] [pointer cpointer?] [stride (or/c #f count/c)] [own any/c])]
  [struct pdf-page ([width (and/c real? positive?)] [height (and/c real? positive?)] [ops list?])]
  [pdf-steps (-> drawing-backend? document-info? (listof part?) (listof (-> pdf-page?)) output-port? (values (-> (real-in 0 1)) (-> void?)))]
  [pdf-bytes (-> drawing-backend? document-info? (listof part?) (listof (-> pdf-page?)) bytes?)]
  [pixel-frame->picture (-> (and/c frame? frame-stride) picture?)]))

(struct drawing-backend (name features families add-font! shape caret hit range-rects step read-picture write-picture make-frame paint read-frame join-paths in-path? along-path start-pdf start-xps))
(struct frame (backend wide high scale transparent? kind pointer stride own))
;; width and height are in points, 72 to the inch, and a unit of the list is one point
(struct pdf-page (width height ops))

;; A PDF, written to a port a page at a time. parts: those that the pages have something of, in their order (page-structure.rkt): a PDF begins with
;; them. pages: a procedure for each, called only when it is that page's turn. -> two procedures:
;; the first writes the next page, or at last the file's end, and answers how much is done, 1 once the file is whole; the second lets go of
;; the document, whether the file is whole or not, and may be called again.
(define (pdf-steps backend info parts pages out)
  (define count (add1 (length pages)))
  (define-values (page! end!) ((drawing-backend-start-pdf backend) info parts))
  (define left pages)
  (define ended? #f)
  (define (end-once!) (if ended? #"" (begin (set! ended? #t) (end!))))
  (define (next!)
    (cond [(pair? left)
           (define page (car left))
           (set! left (cdr left))
           (write-bytes (page! (page)) out)
           (/ (- count (length left) 1) count)]
          [else (write-bytes (end-once!) out) 1]))
  (values next! (lambda () (void (end-once!)))))

;; All of it at once.
(define (pdf-bytes backend info parts pages)
  (define out (open-output-bytes))
  (define-values (next! close!) (pdf-steps backend info parts pages out))
  (dynamic-wind void (lambda () (let loop () (unless (= 1 (next!)) (loop)))) close!)
  (get-output-bytes out #t))

;; read-frame for a frame of pixels.
(define (pixel-frame->picture f)
  (define wide (frame-wide f)) (define high (frame-high f)) (define row (* 4 wide))
  (define stored (make-bytes (* row high)))
  (for ([y (in-range high)]) (memcpy (ptr-add stored (* y row)) (ptr-add (frame-pointer f) (* y (frame-stride f))) row))
  (stored->picture wide high (frame-scale f) stored))
