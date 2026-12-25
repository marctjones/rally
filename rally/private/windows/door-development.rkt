#lang racket/base
;; What a door does besides, for a program that is being written (layer 8; docs/DESIGN.md §13.6, rally #441): it tells how an element
;; came to look as it does, and sends a window's picture. rally/live opens such a door with --door. A program that is shipped never
;; does, and `raco rally-bundle` refuses to pack this module.
;;
;;   (open-development-door windows #:name #:directory)   as open-door does, with these operations too:
;;       {"op":"inspect","window":N,"node":ID}   -> {"ok":true,"title":S,"source":[{"file":S,"line":L}],"properties":[FACT],
;;                                                   "layout":[FACT],"accessibility":[FACT]}
;;            FACT: {"name":S,"value":S,"source":S or null}, source as an inspector has it: argument, signal, style, context, default.
;;            source: where the element was made, the innermost call first
;;       {"op":"picture","window":N[,"node":ID]} -> {"ok":true,"png":BASE64,"width":W,"height":H,"scale":R}
;;            what the window shows, or the part of it the node is in. A password's field is a plain rectangle
(require racket/contract/base racket/list net/base64
         "../base/geom.rkt" "../base/door-wire.rkt" "../drawing/gfx.rkt" "../drawing/current-backend.rkt" "../drawing/drawing-backend.rkt"
         "../mechanisms/accessibility.rkt" "../runtime/inspection.rkt" "../runtime/root.rkt" (only-in "../runtime/reload.rkt" element-sources)
         "door-operations.rkt" "door.rkt" (only-in "window.rkt" window? window-root window-width window-height))
(provide
 (contract-out
  [open-development-door (->* ((or/c (listof window?) (-> (listof window?)))) (#:name string? #:directory path-string?) door?)]
  [development-operations hash?]
  [window-png (->* (window?) (#:part (or/c #f rect?) #:hide (listof rect?) #:scale (and/c rational? (>/c 0))) (values bytes? real? real?))]))

(define (facts->json fs)
  (for/list ([f (in-list fs)])
    (hasheq 'name (fact-name f) 'value (fact-value f) 'source (let ([s (fact-source f)]) (if s (symbol->string s) 'null)))))

(define (inspect-op v m)
  (define el (request-element v m))
  (define said
    (hasheq 'title (element-title el)
            'properties (facts->json (property-facts el))
            'layout (facts->json (layout-facts el))
            'accessibility (facts->json (accessibility-facts el))
            'source (for/list ([s (in-list (element-sources el))])
                      (hasheq 'file (format "~a" (srcloc-source s)) 'line (or (srcloc-line s) 'null)))))
  ;; a password's field: what is said of it here is what the door says of it everywhere
  (if (memq 'protected (accessibility-node-states (request-node v m)))
      (hash-set* said 'title "a password's field" 'properties '() 'accessibility '())
      said))

;; What the window shows, or part of it, as a PNG: its bytes, and its size in units. Drawn anew, so nothing that covers the window is on it.
(define (window-png w #:part [part #f] #:hide [hide '()] #:scale [scale 1])
  (define wide (window-width w)) (define high (window-height w))
  (define p (or part (rect 0 0 wide high)))
  (define left (max 0 (floor (rect-x p)))) (define top (max 0 (floor (rect-y p))))
  (define right (min wide (ceiling (+ (rect-x p) (rect-w p))))) (define bottom (min high (ceiling (+ (rect-y p) (rect-h p)))))
  (unless (and (< left right) (< top bottom)) (error 'picture "nothing of it is in the window"))
  (define backend (current-drawing-backend))
  (define (pixels v) (max 1 (inexact->exact (ceiling (* scale v)))))
  (define frame ((drawing-backend-make-frame backend) (pixels wide) (pixels high) scale #t '()))
  (root-paint! (window-root w) frame)
  (define all ((drawing-backend-read-frame backend) frame))
  (define shown
    (render-picture (- right left) (- bottom top) #:scale scale
                    (lambda (g)
                      (draw-image! g all (- left) (- top))
                      (for ([r (in-list hide)])
                        (fill-rect! g "#FF808080" (- (rect-x r) left) (- (rect-y r) top) (rect-w r) (rect-h r))))))
  (values (write-picture shown) (- right left) (- bottom top)))

(define (picture-op v m)
  (define w (request-window v m))
  (define r (window-root w))
  (define node (and (hash-has-key? m 'node) (request-node v m)))
  (define hide
    (let walk ([ns (append-map accessibility-nodes (cons (root-element r) (root-overlays r)))])     ; what is under a dialog shows too
      (append-map (lambda (n) (if (memq 'protected (accessibility-node-states n)) (list (accessibility-node-bounds n)) (walk (accessibility-node-children n)))) ns)))
  ;; a line has a limit, and a picture grows with the window: one that is too large is sent smaller
  (let again ([scale 1])
    (define-values (png wide high) (window-png w #:part (and node (accessibility-node-bounds node)) #:hide hide #:scale scale))
    (cond [(< (bytes-length png) (* 5/8 most-line-bytes))
           (hasheq 'png (bytes->string/latin-1 (base64-encode png #"")) 'width wide 'height high 'scale (exact->inexact scale))]
          [else (again (/ scale 2))])))

(define development-operations
  (hash-set* door-operations
             "inspect" (operation 'read 'interface inspect-op)
             "picture" (operation 'read 'interface picture-op)))

(define (open-development-door windows #:name [name "rally"] #:directory [directory (door-directory)])
  (open-door/table development-operations windows #:name name #:directory directory))
