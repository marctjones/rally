#lang racket/base
;; The drawing backend in use (layer 0): Cairo's, or Skia's when the environment variable RALLY_DRAWING says skia or a program
;; asks for it. It is chosen before the first window, picture or paragraph and stays: what one backend shaped another cannot
;; draw.
;;
;;   current-drawing-backend         a parameter
;;   (use-drawing-backend! name)     'cairo or 'skia -> the name of the one now in use. One that is not there, as Skia without its
;;                                   library, is told of in the log as an error, and the one in use stays
;;   (add-font-file! path family)    as the backend's add-font!, for the one in use and any chosen later
;;
;; Skia's modules, and its library, are loaded only when it is asked for.
(require racket/contract/base racket/lazy-require "drawing-backend.rkt" "../cairo/backend.rkt")
(lazy-require ["../skia/backend.rkt" (open-skia)])
(provide (contract-out
          [current-drawing-backend (parameter/c drawing-backend?)]
          [use-drawing-backend! (-> (or/c 'cairo 'skia) symbol?)]
          [add-font-file! (-> path? string? boolean?)]))
(define current-drawing-backend (make-parameter cairo-backend))

(define (complain! fmt . args) (log-message (current-logger) 'error 'rally (apply format fmt args) #f))

(define (use-drawing-backend! name)
  (define was (current-drawing-backend))
  (define backend (if (eq? name 'skia) (open-skia) cairo-backend))
  (cond
    [(string? backend) (complain! "Rally cannot draw with Skia: ~a. It goes on with ~a" backend (drawing-backend-name was))]
    [(not (eq? backend was))
     (current-drawing-backend backend)
     ;; a theme has its fonts read as it loads, which may be before a program can choose
     (for ([f (in-list (reverse font-files))]) ((drawing-backend-add-font! backend) (car f) (cdr f)))])
  (drawing-backend-name (current-drawing-backend)))

(define font-files '())    ; (path . family), the newest first
(define (add-font-file! path family)
  (define file (cons path family))
  (unless (member file font-files) (set! font-files (cons file font-files)))
  ((drawing-backend-add-font! (current-drawing-backend)) path family))

(let ([asked (getenv "RALLY_DRAWING")])
  (case asked
    [(#f "" "cairo") (void)]
    [("skia") (void (use-drawing-backend! 'skia))]
    [else (complain! "RALLY_DRAWING is ~s, and can be cairo or skia. Rally draws with cairo" asked)]))
