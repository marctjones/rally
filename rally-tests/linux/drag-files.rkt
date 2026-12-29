#lang racket/base
;; The files that the drag checks and drag-peer.rkt give each other. They exist: where the desktop's file portal runs, GTK hands
;; files over through it, and it leaves out what it can't open. The checks make them, in the temporary folder that
;; ../temp.rkt gave them before, and the peer is told where.
(require racket/file)
(provide pear-file peer-files)

(define names '("pear 1.txt" "a b.txt" "dïr/#1.txt"))
(define folder
  (or (getenv "RALLY_DRAG_FILES")
      (let ([made (path->string (build-path (find-system-path 'temp-dir) "drag"))])
        (for ([name (in-list names)]) (make-parent-directory* (build-path made name)) (display-to-file "x" (build-path made name)))
        (putenv "RALLY_DRAG_FILES" made)
        made)))
(define files (for/list ([name (in-list names)]) (path->string (build-path folder name))))
(define pear-file (car files))
(define peer-files (cdr files))
