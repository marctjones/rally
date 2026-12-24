#lang racket/base
;; Builds drawing/icons/fluent.rkt from a checkout of Fluent UI System Icons (design §10, "Icons"): a chosen
;; subset, the 20-unit regular style, as path data with only absolute move, line, cubic and close,
;; so drawing needs no SVG parser. Keeps upstream's right-to-left flag (importer/rtl.txt): an icon
;; marked there is mirrored when drawn in a right-to-left context. Never the full set.
;;
;;   racket rally-tools/import-fluent-icons.rkt ICONS-CHECKOUT COMMIT
;;
;; The checkout needs assets/<Name>/SVG/ic_fluent_<name>_20_regular.svg for each name below and
;; importer/rtl.txt (a sparse checkout is enough). MIT licence, Copyright (c) 2020 Microsoft
;; Corporation (THIRD-PARTY-NOTICES).
(require racket/cmdline racket/file racket/list racket/math racket/pretty racket/runtime-path
         racket/string xml)

(define-runtime-path out "../rally/private/drawing/icons/fluent.rkt")

;; The subset: upstream asset folder names. Rally's name is the folder's in kebab case.
(define chosen
  '("Add" "Add Circle" "Alert" "Apps List" "Archive" "Arrow Clockwise" "Arrow Down" "Arrow Download"
    "Arrow Left" "Arrow Maximize" "Arrow Redo" "Arrow Right" "Arrow Sort" "Arrow Sync" "Arrow Undo"
    "Arrow Up" "Arrow Upload" "Attach" "Bookmark" "Calendar" "Camera" "Chat" "Checkbox Checked"
    "Checkmark" "Checkmark Circle" "Chevron Down" "Chevron Left" "Chevron Right" "Chevron Up"
    "Clipboard Paste" "Clock" "Cloud" "Code" "Copy" "Cut" "Database" "Delete" "Dismiss"
    "Dismiss Circle" "Document" "Document Add" "Edit" "Error Circle" "Eye" "Eye Off" "Filter" "Flag"
    "Folder" "Folder Add" "Folder Open" "Globe" "Grid" "Heart" "Home" "Image" "Info" "Key" "Link"
    "Location" "Lock Closed" "Lock Open" "Mail" "Mic" "More Horizontal" "Navigation" "Open"
    "Panel Left" "Pause" "People" "Person" "Phone" "Pin" "Play" "Print" "Question Circle" "Rename"
    "Save" "Search" "Send" "Settings" "Share" "Star" "Stop" "Subtract" "Table" "Tag"
    "Text Align Center" "Text Align Left" "Text Align Right" "Text Bold" "Text Bullet List"
    "Text Italic" "Text Strikethrough" "Text Underline" "Warning" "Window Console" "Zoom In" "Zoom Out"))

(define (snake s) (string-downcase (string-replace s " " "_")))
(define (kebab s) (string->symbol (string-downcase (string-replace s " " "-"))))

;; ---- SVG path data to absolute M L C Z ------------------------------------------------------------

(define (tokenize s)
  (for/list ([t (in-list (regexp-match* #px"[A-Za-z]|[-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?" s))])
    (if (char-alphabetic? (string-ref t 0)) (string->symbol t) (string->number t))))

(define (arc->cubics x1 y1 rx ry phi-deg large? sweep? x2 y2)
  (cond
    [(or (zero? rx) (zero? ry)) (list (list x1 y1 x2 y2 x2 y2))]
    [else
     (define phi (degrees->radians phi-deg))
     (define c (cos phi)) (define s (sin phi))
     (define dx (/ (- x1 x2) 2.0)) (define dy (/ (- y1 y2) 2.0))
     (define x1p (+ (* c dx) (* s dy))) (define y1p (+ (* (- s) dx) (* c dy)))
     (define lam (+ (/ (sqr x1p) (sqr rx)) (/ (sqr y1p) (sqr ry))))
     (define rx* (if (> lam 1) (* (abs rx) (sqrt lam)) (abs rx)))
     (define ry* (if (> lam 1) (* (abs ry) (sqrt lam)) (abs ry)))
     (define num (- (* (sqr rx*) (sqr ry*)) (* (sqr rx*) (sqr y1p)) (* (sqr ry*) (sqr x1p))))
     (define den (+ (* (sqr rx*) (sqr y1p)) (* (sqr ry*) (sqr x1p))))
     (define k (* (if (eq? large? sweep?) -1 1) (sqrt (max 0 (/ num den)))))
     (define cxp (* k (/ (* rx* y1p) ry*))) (define cyp (* k (- (/ (* ry* x1p) rx*))))
     (define cx (+ (* c cxp) (* (- s) cyp) (/ (+ x1 x2) 2))) (define cy (+ (* s cxp) (* c cyp) (/ (+ y1 y2) 2)))
     (define (angle ux uy vx vy)
       (define cosv (/ (+ (* ux vx) (* uy vy)) (* (sqrt (+ (sqr ux) (sqr uy))) (sqrt (+ (sqr vx) (sqr vy))))))
       (define a (acos (max -1.0 (min 1.0 cosv))))
       (if (< (- (* ux vy) (* uy vx)) 0) (- a) a))
     (define ux (/ (- x1p cxp) rx*)) (define uy (/ (- y1p cyp) ry*))
     (define t1 (angle 1 0 ux uy))
     (define dt0 (angle ux uy (/ (- (- x1p) cxp) rx*) (/ (- (- y1p) cyp) ry*)))
     (define dt (cond [(and (not sweep?) (> dt0 0)) (- dt0 (* 2 pi))] [(and sweep? (< dt0 0)) (+ dt0 (* 2 pi))] [else dt0]))
     (define n (max 1 (exact-ceiling (/ (abs dt) (/ pi 2)))))
     (define step (/ dt n))
     (define alpha (* 4/3 (tan (/ step 4))))
     (define (pt t) (values (- (+ cx (* rx* c (cos t))) (* ry* s (sin t))) (+ cy (* rx* s (cos t)) (* ry* c (sin t)))))
     (define (deriv t) (values (- (* (- rx*) c (sin t)) (* ry* s (cos t))) (+ (* (- rx*) s (sin t)) (* ry* c (cos t)))))
     (for/list ([i (in-range n)])
       (define a (+ t1 (* i step))) (define b (+ a step))
       (define-values (ax ay) (pt a)) (define-values (bx by) (pt b))
       (define-values (adx ady) (deriv a)) (define-values (bdx bdy) (deriv b))
       (list (+ ax (* alpha adx)) (+ ay (* alpha ady)) (- bx (* alpha bdx)) (- by (* alpha bdy)) bx by))]))

;; Path data -> a list of (M x y) (L x y) (C x1 y1 x2 y2 x y) (Z), absolute.
(define (simplify d)
  (define out '())
  (define (emit! . v) (set! out (cons v out)))
  (let loop ([ts (tokenize d)] [cmd #f] [x 0.0] [y 0.0] [sx 0.0] [sy 0.0] [cx #f] [cy #f] [qx #f] [qy #f])
    (cond
      [(null? ts) (void)]
      [(symbol? (car ts)) (loop (cdr ts) (car ts) x y sx sy cx cy qx qy)]
      [else
       (define rel? (char-lower-case? (string-ref (symbol->string cmd) 0)))
       (define (ax v) (if rel? (+ x v) v)) (define (ay v) (if rel? (+ y v) v))
       (define (take-n n) (values (take ts n) (drop ts n)))
       (case (string-upcase (symbol->string cmd))
         [("M")
          (define-values (a rest) (take-n 2))
          (define nx (ax (car a))) (define ny (ay (cadr a)))
          (emit! 'M nx ny)
          ;; further pairs after a move are lines
          (loop rest (if rel? 'l 'L) nx ny nx ny #f #f #f #f)]
         [("L")
          (define-values (a rest) (take-n 2))
          (define nx (ax (car a))) (define ny (ay (cadr a)))
          (emit! 'L nx ny) (loop rest cmd nx ny sx sy #f #f #f #f)]
         [("H")
          (define-values (a rest) (take-n 1))
          (define nx (if rel? (+ x (car a)) (car a)))
          (emit! 'L nx y) (loop rest cmd nx y sx sy #f #f #f #f)]
         [("V")
          (define-values (a rest) (take-n 1))
          (define ny (if rel? (+ y (car a)) (car a)))
          (emit! 'L x ny) (loop rest cmd x ny sx sy #f #f #f #f)]
         [("C")
          (define-values (a rest) (take-n 6))
          (define-values (x1 y1 x2 y2 nx ny)
            (values (ax (list-ref a 0)) (ay (list-ref a 1)) (ax (list-ref a 2)) (ay (list-ref a 3))
                    (ax (list-ref a 4)) (ay (list-ref a 5))))
          (emit! 'C x1 y1 x2 y2 nx ny) (loop rest cmd nx ny sx sy x2 y2 #f #f)]
         [("S")
          (define-values (a rest) (take-n 4))
          (define x1 (if cx (- (* 2 x) cx) x)) (define y1 (if cy (- (* 2 y) cy) y))
          (define-values (x2 y2 nx ny) (values (ax (list-ref a 0)) (ay (list-ref a 1)) (ax (list-ref a 2)) (ay (list-ref a 3))))
          (emit! 'C x1 y1 x2 y2 nx ny) (loop rest cmd nx ny sx sy x2 y2 #f #f)]
         [("Q" "T")
          (define q? (equal? (string-upcase (symbol->string cmd)) "Q"))
          (define-values (a rest) (take-n (if q? 4 2)))
          (define-values (px py)
            (if q? (values (ax (list-ref a 0)) (ay (list-ref a 1)))
                (values (if qx (- (* 2 x) qx) x) (if qy (- (* 2 y) qy) y))))
          (define nx (ax (list-ref a (if q? 2 0)))) (define ny (ay (list-ref a (if q? 3 1))))
          (emit! 'C (+ x (* 2/3 (- px x))) (+ y (* 2/3 (- py y))) (+ nx (* 2/3 (- px nx))) (+ ny (* 2/3 (- py ny))) nx ny)
          (loop rest cmd nx ny sx sy #f #f px py)]
         [("A")
          (define-values (a rest) (take-n 7))
          (define nx (ax (list-ref a 5))) (define ny (ay (list-ref a 6)))
          (for ([c (in-list (arc->cubics x y (list-ref a 0) (list-ref a 1) (list-ref a 2)
                                         (not (zero? (list-ref a 3))) (not (zero? (list-ref a 4))) nx ny))])
            (apply emit! 'C c))
          (loop rest cmd nx ny sx sy #f #f #f #f)]
         [else (error 'import "unsupported path command ~a" cmd)])]))
  ;; Z takes no numbers, so the loop above never sees it as a command with arguments: split on it.
  (reverse out))

;; Z/z splits the data into subpaths; each is simplified from the point the last one closed on.
(define (simplify-path d)
  (define parts (regexp-split #px"[Zz]" d))
  (let loop ([parts parts] [acc '()] [start #f])
    (cond
      [(null? parts) (reverse acc)]
      [else
       (define p (string-trim (car parts)))
       (cond
         [(string=? p "") (loop (cdr parts) acc start)]
         [else
          ;; a subpath after Z that starts with a relative command is relative to the closed start
          (define p* (if (and start (regexp-match? #px"^[a-ln-y]" p))
                         (format "M~a ~a ~a" (car start) (cdr start) p)
                         (if (and start (regexp-match? #px"^m" p))
                             (let ([m (regexp-match #px"^m\\s*([-+.0-9eE]+)[ ,]*([-+.0-9eE]+)(.*)$" p)])
                               (format "M~a ~a~a" (+ (car start) (string->number (cadr m)))
                                       (+ (cdr start) (string->number (caddr m))) (cadddr m)))
                             p)))
          (define cmds (simplify p*))
          (define closed? (pair? (cdr parts)))
          (define first-move (findf (lambda (c) (eq? (car c) 'M)) cmds))
          (loop (cdr parts) (append (reverse (if closed? (append cmds '((Z))) cmds)) acc)
                (if first-move (cons (cadr first-move) (caddr first-move)) start))])])))

(define (round3 v) (let ([r (/ (round (* 1000 (exact->inexact v))) 1000)]) (if (integer? r) (inexact->exact r) r)))

(module+ main
  (define-values (root commit) (command-line #:args (icons-checkout commit) (values icons-checkout commit)))
  (define rtl (list->set* (file->lines (build-path root "importer" "rtl.txt"))))
  (define icons
    (for/list ([name (in-list chosen)])
      (define file-base (format "ic_fluent_~a_20_regular" (snake name)))
      (define svg (build-path root "assets" name "SVG" (string-append file-base ".svg")))
      (define doc (xml->xexpr (document-element (call-with-input-file svg read-xml))))
      (define ds (let walk ([x doc])
                   (cond [(and (pair? x) (eq? (car x) 'path)) (list (cadr (assq 'd (cadr x))))]
                         [(pair? x) (append* (map walk (filter pair? (cddr x))))]
                         [else '()])))
      (define cmds (append* (map simplify-path ds)))
      (list (kebab name) (and (hash-ref rtl file-base #f) #t)
            (for/list ([c (in-list cmds)]) (cons (car c) (map round3 (cdr c)))))))
  (call-with-output-file out #:exists 'truncate
    (lambda (o)
      (fprintf o "#lang racket/base\n")
      (fprintf o ";; GENERATED by rally-tools/import-fluent-icons.rkt from microsoft/fluentui-system-icons ~a.\n" commit)
      (fprintf o ";; Do not edit; add a name to the script's list and run it again. 20-unit regular icons as\n")
      (fprintf o ";; absolute path commands. MIT licence, Copyright (c) 2020 Microsoft Corporation (THIRD-PARTY-NOTICES).\n")
      (fprintf o "(provide fluent-icons fluent-icons-source)\n\n")
      (fprintf o "(define fluent-icons-source ~s)\n" (format "microsoft/fluentui-system-icons ~a (MIT, Copyright (c) 2020 Microsoft Corporation)" commit))
      (fprintf o ";; name -> (mirror-in-rtl? commands), on a 20 x 20 grid; commands: (M x y) (L x y) (C x1 y1 x2 y2 x y) (Z)\n")
      (fprintf o "(define fluent-icons\n  (hasheq\n")
      (for ([i (in-list icons)])
        (fprintf o "   '~a\n   '(~a\n     ~a)\n" (car i) (if (cadr i) "#t" "#f")
                 (let ([s (open-output-string)])
                   (parameterize ([pretty-print-columns 104]) (pretty-write (caddr i) s))
                   (string-replace (string-trim (get-output-string s)) "\n" "\n     "))))
      (fprintf o "   ))\n")))
  (printf "wrote ~a: ~a icons\n" out (length icons)))

(define (list->set* xs) (for/hash ([x (in-list xs)]) (values (string-trim x) #t)))
