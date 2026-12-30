#lang racket/base
;; Lets an assistant such as Claude work with the fieldbook that is open: a server of the Model Context Protocol, which the assistant's host starts.
;;
;;   claude mcp add fieldbook -- racket /full/path/to/rally-demo/old-ideas/fieldbook/let-in.rkt
;;
;; It finds the program only while "Let an Assistant In" is on there. What it can do is in tools.rkt: read, ask and propose.
(require "../../../rally/door-mcp.rkt" "tools.rkt")
(module+ main (serve-door door-name #:tools (list read-fields-tool read-tables-tool suggest-changes-tool ask-person-tool read-answers-tool) #:without (append (remove "watch" left-out) '("wait")) #:server "fieldbook" #:instructions instructions))
