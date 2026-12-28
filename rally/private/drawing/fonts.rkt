#lang racket/base
;; Bundled fonts (layer 0; design §10, "Type"): Inter, shipped unmodified in drawing/fonts/ with its SIL Open
;; Font License, registered for this process only, so a theme can name it; the system font stands
;; in where registration fails or Inter lacks a script. Never installs anything for the user.
;;
;;   (register-font-file! path family)   -> #t when this process can now use the font in path, by that name
;;   (ensure-inter!)              -> "Inter" when Inter is usable (bundled and registered now, or
;;                                   installed), else #f. Registers once; later calls answer the same.
;;
;; Registering must come before the first text is laid out in that face; a theme module calls
;; ensure-inter! when it is loaded.
(require (rename-in "../base/contract.rkt" [-> -->]) racket/runtime-path "current-backend.rkt" "drawing-backend.rkt")
(provide
 (contract-out
  [register-font-file! (--> path-string? string? boolean?)]
  [font-names (--> (listof string?))]
  [ensure-inter! (--> (or/c #f string?))]
  [inter-files (listof path?)]))

(define-runtime-path fonts-dir "fonts")
(define inter-files (list (build-path fonts-dir "Inter-Regular.ttf") (build-path fonts-dir "Inter-SemiBold.ttf")))

(define (register-font-file! path family)
  (add-font-file! (path->complete-path path) family))

;; The family names text can be drawn in, in the order the drawing backend gives them, without an empty one.
(define (font-names)
  (filter (lambda (n) (not (string=? n "")))
          ((drawing-backend-families (current-drawing-backend)))))

;; by backend: the name, or #f
(define inter (make-weak-hasheq))
(define (ensure-inter!)
  (define backend (current-drawing-backend))
  (hash-ref! inter backend
             (lambda ()
               (define registered? (for/and ([f (in-list inter-files)]) (register-font-file! f "Inter")))
               (and (or registered? (member "Inter" ((drawing-backend-families backend)))) "Inter"))))
