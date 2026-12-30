#lang racket/base
;; Names that become links (layer 4; docs/DESIGN.md section 11, "Text that recognizes things"; rally #698): what the program's recognizers find
;; in the paragraphs in sight. state.rkt has what is kept of it and moves that with each edit, which is all that a key costs. The rest is done
;; here, once the person has paused: the program's procedures run on a thread of their own, and what they gave is taken only if the text is
;; still the one they were given. A kind (rally #714) is asked for its things as they are taken, here on the interface thread, each time anew:
;; what is remembered is their keys.
;;
;; inlines.rkt loads this for the first view that has recognizers, and calls it after each layout, which every edit, scroll and new size brings.
(require racket/list "../../base/text-lib.rkt" "../../tree/element.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/recognizing.rkt" "../../mechanisms/text-flow.rkt"
         "../../mechanisms/placed-text.rkt" "../../mechanisms/text-view-state.rkt" "../../runtime/element-services.rkt"
         "state.rkt" "document.rkt" "geometry.rkt" "completions.rkt")
(provide look-for-names!)

(define pause 300)           ; ms after the last edit
(define whole-line 8000)     ; characters: a longer paragraph is looked at in pieces of
(define piece-size 4096)     ;   so many, those in sight, each read with
(define margin 256)          ;   so many on both sides, for a name that goes over an edge
(define most-looked 1000)    ; pieces: when there are more, only those in sight are kept
(define most-known 400000)   ; characters of text whose names are remembered

(define (nothing) (recognition empty-decoration-set empty-decoration-set empty-decoration-set empty-decoration-set '() -inf.0 void #f (known 0 (make-hash))))
;; What was found in a piece, by (vector its-text from to), so that scrolling back shows it at once. count: the characters in there
(struct known ([count #:mutable] table))

(define (look-for-names! el)
  (define rs (or (recognizers-of el) '()))
  (define k (or (text-state-recognition (state el)) (let ([k (nothing)]) (set-text-state-recognition! (state el) k) k)))
  (unless (eq? rs (recognition-by k)) (begin-anew! el k rs))
  (when (and (pair? rs) (element-root-of el) (laid-out? el) (not (recognition-waiting? k)) (not (text-view-state-preedit (view el))))
    (define left (- (+ (recognition-edited k) pause) (current-inexact-milliseconds)))
    (cond
      [(> left 0)
       (set-recognition-waiting?! k #t)
       (start-work (lambda () (sleep (/ left 1000)))
                   (lambda (_) (set-recognition-waiting?! k #f) (look-for-names! el)))]
      [else (look! el k rs)])))

;; Other recognizers: all is looked at again. What was found stays until then, so that nothing blinks, or goes where there are none any more.
(define (begin-anew! el k rs)
  ((recognition-cancel k))
  (set-recognition-cancel! k void)
  (set-recognition-by! k rs)
  (set-recognition-looked! k empty-decoration-set)
  (set-recognition-known! k (known 0 (make-hash)))
  (when (null? rs)
    (set-recognition-marks! k empty-decoration-set)
    (when (show-recognized! k) (invalidate! el '(arrange paint accessibility)))))

(define (look! el k rs)
  (define text (editor-state-text (text-view-document el)))
  (define wanted (pieces-wanted el k text))
  (define table (known-table (recognition-known k)))
  (define-values (there new) (partition (lambda (p) (hash-has-key? table (piece-key p))) wanted))
  (take! el k (for/list ([p (in-list there)]) (cons p (hash-ref table (piece-key p)))))
  ;; one search at a time: after it comes what is in sight by then
  (when (and (pair? new) (eq? (recognition-cancel k) void))
    (set-recognition-cancel! k
      (start-work (lambda () (for/list ([p (in-list new)]) (cons p (names-of rs p))))
                  (lambda (found)
                    (set-recognition-cancel! k void)
                    (when found            ; an edit or other recognizers would have ended the search
                      (remember! k found)
                      (take! el k found)
                      (look-for-names! el)))))))

;; ---- pieces -----------------------------------------------------------------------------------------

;; from, to: the piece in the text. key: (vector string a b), the letters that are read for it and where the piece is in them
(struct piece (from to key))
(define (pieces-wanted el k text)
  (define lines (map placed-line-line (placement-text-lines (placed-in-sight el))))
  (define looked (recognition-looked k))
  (cond
    [(null? lines) '()]
    [else
     (define n (rope-length text))
     (define-values (top bottom) (values (min n (flow-row-start (first lines))) (min n (flow-row-end (last lines)))))
     (append*
      (for/list ([l (in-list (rope-lines-in text (min top bottom) (max top bottom)))])
        (define-values (start end) (values (vector-ref l 1) (vector-ref l 2)))
        (define (wanted from to)
          (if (or (= from to) (for/or ([d (in-list (decorations-in looked from to))]) (<= (decoration-from d) from to (decoration-to d))))
              '()
              (let ([a (max start (- from margin))] [b (min end (+ to margin))])
                (list (piece from to (vector (rope-ref-string text a b) (- from a) (- to a)))))))
        (if (<= (- end start) whole-line)
            (wanted start end)
            (append* (for/list ([from (in-range (+ start (* piece-size (quotient (- (max top start) start) piece-size))) (min end (add1 bottom)) piece-size)])
                       (wanted from (min end (+ from piece-size))))))))]))
;; All that is found in the text that is read for a piece, at places in it
(define (names-of rs p) (recognize rs (vector-ref (piece-key p) 0)))
;; The things among that which start in the piece itself
(define (things-of el p names)
  (define key (piece-key p))
  (filter (lambda (f) (and (<= (vector-ref key 1) (found-from f)) (< (found-from f) (vector-ref key 2)))) (found-things names el)))

(define (remember! k found)
  (define old (recognition-known k))
  (define more (for/sum ([p+names (in-list found)]) (string-length (vector-ref (piece-key (car p+names)) 0))))
  (define now (if (> (+ (known-count old) more) most-known) (known 0 (make-hash)) old))
  (set-known-count! now (+ (known-count now) more))
  (for ([p+names (in-list found)]) (hash-set! (known-table now) (piece-key (car p+names)) (cdr p+names)))
  (set-recognition-known! k now))

;; ---- what was found ---------------------------------------------------------------------------------

;; Takes the names of some pieces in place of what the pieces had. One that was there stays the mark it is.
(define (take! el k found)
  (unless (null? found)
    (define-values (marks looked)
      (for/fold ([marks (recognition-marks k)] [looked (recognition-looked k)]) ([p+names (in-list found)])
        (define p (car p+names))
        (define-values (from to) (values (piece-from p) (piece-to p)))
        (define at (- from (vector-ref (piece-key p) 1)))
        (define-values (left had) (decoration-set-remove-starting marks from to))
        (define now
          (for/list ([f (in-list (things-of el p (cdr p+names)))])
            (define-values (a b) (values (+ at (found-from f)) (+ at (found-to f))))
            (or (for/first ([d (in-list had)]
                            #:when (and (= a (decoration-from d)) (= b (decoration-to d)) (eq? (found-value f) (recognized-value d))
                                        (equal? (found-name f) (recognized-name d))))
                  d)
                (recognized-range a b (found-value f) (found-name f)))))
        (define-values (others _gone) (decoration-set-remove-starting looked from to))
        (values (apply decoration-set-add left now) (decoration-set-add others (decoration-mark from to #f)))))
    (set-recognition-marks! k marks)
    (set-recognition-looked! k looked)
    (when (> (decoration-set-count looked) most-looked) (keep-near! k (map car found)))
    (when (show-recognized! k) (invalidate! el '(arrange paint accessibility)))))
;; Lets go of what is far from the pieces just looked at.
(define (keep-near! k pieces)
  (define-values (from to) (values (apply min (map piece-from pieces)) (apply max (map piece-to pieces))))
  (define (near? d) (and (< (- from 20000) (decoration-to d)) (< (decoration-from d) (+ to 20000))))
  (set-recognition-marks! k (decoration-set-filter (recognition-marks k) near?))
  (set-recognition-looked! k (decoration-set-filter (recognition-looked k) near?)))
