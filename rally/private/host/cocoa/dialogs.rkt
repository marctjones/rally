#lang racket/base
;; Alerts and file panels (layer 3, macOS only; panels.rkt has AppKit's side). The answer comes as an event.
(require "app.rkt" "../native/backend.rkt" "panels.rkt" "window-state.rkt")
(provide ask-choice! choose-file!)

;; Alerts, as a sheet on the window: the answer comes back as a host-choice-made event.
;; With no window it is one of its own, and an application whose first window that is comes to the front.
;; -> a thunk that takes it away, on the interface thread
(define (ask-choice! w message detail buttons default title token)
  (unless w (promote-to-gui!))
  (begin-alert! (and w (not (window-closed? w)) (window-ns-window w)) message detail buttons default
                (lambda (i) (queue-event! (host-choice-made w token i)))))

;; Open and save panels, as a sheet on the window: the paths come back as a host-file-chosen event.
(define (choose-file! w mode title directory name filters multiple? add-ending? token)
  (unless w (promote-to-gui!))
  (begin-file-panel! (and w (not (window-closed? w)) (window-ns-window w))
                     ;; a save panel that is told the types of its files gives a name without an ending that of the first
                     mode title directory name (if (and (eq? mode 'save) (not add-ending?)) '() filters) multiple?
                     (lambda (paths) (queue-event! (host-file-chosen w token paths)))))
