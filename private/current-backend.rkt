#lang racket/base
;; The drawing backend in use (layer 0): on macOS Skia's where its library is, and Cairo's otherwise (rally #364). The environment
;; variable RALLY_DRAWING, cairo or skia, says another, and so may a program. It is chosen before the first window, picture or paragraph and stays: what one backend shaped another cannot
;; draw.
;;
;;   current-drawing-backend         a parameter
;;   (use-drawing-backend! name)     'cairo or 'skia -> the name of the one now in use. One that is not there, as Skia without its
;;                                   library, is told of in the log as an error, and the one in use stays
;;   (add-font-file! path family)    as the backend's add-font!, for the one in use and any chosen later
;;
;; Skia's modules, and its library, are loaded only on macOS or when it is asked for. Cairo goes one release after Skia has
;; become the default everywhere.
(require racket/contract/base racket/lazy-require "drawing-backend.rkt" "../cairo/backend.rkt")
(lazy-require ["../skia/backend.rkt" (open-skia)])
(provide (contract-out
          [current-drawing-backend (parameter/c drawing-backend?)]
          [use-drawing-backend! (-> (or/c 'cairo 'skia) symbol?)]
          [add-font-file! (-> path? string? boolean?)]))
(define current-drawing-backend (make-parameter cairo-backend))

(define (say level fmt . args) (log-message (current-logger) level 'rally (apply format fmt args) #f))

(define (use-drawing-backend! name)
  (define was (current-drawing-backend))
  (define backend (if (eq? name 'skia) (open-skia) cairo-backend))
  (cond
    [(string? backend) (say 'error "Rally cannot draw with Skia: ~a. It goes on with ~a" backend (drawing-backend-name was))]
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
    [(#f "")
     (when (eq? (system-type 'os) 'macosx)
       (define skia (open-skia))
       (if (string? skia)
           (say 'warning "Rally draws with Cairo, and not Skia: ~a" skia)
           (current-drawing-backend skia)))]
    [("cairo") (void)]
    [("skia") (void (use-drawing-backend! 'skia))]
    [else (say 'error "RALLY_DRAWING is ~s, and can be cairo or skia. Rally draws with cairo" asked)]))
