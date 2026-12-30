#lang racket/base
;; Lets an assistant such as Claude work with the stack that is open: a server of the Model Context Protocol, which the assistant's host starts.
;;
;;   claude mcp add cardstock -- racket /full/path/to/rally-demo/old-ideas/cardstock/assistant.rkt
;;
;; FOLDER after it is where the program's door is, when that is not the person's usual place (open-cardstock's #:doors).
;; It finds the program only while "Let an Assistant In" is on there. What it can do is in tools.rkt: read the stack and the slips that a person gave it, and propose.
(require "../../../rally/door-mcp.rkt" (only-in "../../../rally/door-client.rkt" door-directory) "tools.rkt")
(module+ main
  (define given (current-command-line-arguments))
  (serve-door door-name #:directory (if (zero? (vector-length given)) (door-directory) (vector-ref given 0)) #:tools (list read-tool part-tool script-tool fact-tool) #:server "cardstock" #:instructions instructions))
