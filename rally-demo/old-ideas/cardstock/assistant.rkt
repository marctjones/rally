#lang racket/base
;; Lets an assistant such as Claude work with the stack that is open: a server of the Model Context Protocol, which the assistant's host starts.
;;
;;   claude mcp add cardstock -- racket /full/path/to/rally-demo/old-ideas/cardstock/assistant.rkt
;;
;; It finds the program only while "Let an Assistant In" is on there. What it can do is in tools.rkt: read the stack and the slips that a person gave it, and propose.
(require "../../../rally/door-mcp.rkt" "tools.rkt")
(module+ main (serve-door door-name #:tools (list read-tool part-tool script-tool fact-tool) #:without (append (remove "watch" left-out) '("wait")) #:server "cardstock" #:instructions instructions))
