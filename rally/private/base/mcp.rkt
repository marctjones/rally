#lang racket/base
;; The Model Context Protocol, the server's side of it over standard input and output (layer 0; docs/DESIGN.md §13.6, rally #441): what a
;; model's host, such as Claude Code, starts to have tools. Only tools: no prompts, no resources. Knows nothing of Rally.
;;
;;   (serve-mcp tools #:name #:version #:instructions #:in #:out)   answers until in ends
;;   (tool name title description schema hints run)
;;       schema: the input's JSON schema, as a hash. hints: the protocol's annotations, a hash
;;       run: (arguments client) -> a string, or a list of strings and (tool-image png-bytes). arguments: a hash; client: what the host
;;            says it is called, or #f. An exn:fail is told to the model with its message. It runs on a thread of its own, which hears a
;;            break when the host cancels the call
;;
;; A message is a line of JSON (JSON-RPC 2.0), and nothing else is ever written to out. Two ways of beginning are spoken: the one of
;; 2026-07-28, where each request names the version it is in and server/discover tells what there is; and the older one,
;; which begins with initialize. A client of either finds what it knows.
(require racket/contract/base racket/list json net/base64)
(struct tool (name title description schema hints run))
(struct tool-image (png))
(provide
 (contract-out
  [struct tool ([name string?] [title string?] [description string?] [schema hash?] [hints hash?] [run (-> hash? (or/c #f string?) any)])]
  [struct tool-image ([png bytes?])]
  [serve-mcp (->* ((listof tool?) #:name string? #:version string? #:instructions string?) (#:in input-port? #:out output-port?) void?)]))

(define current-version "2026-07-28")
(define older-versions '("2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05"))
(define versions (cons current-version older-versions))
(define version-key '|io.modelcontextprotocol/protocolVersion|)
(define client-key '|io.modelcontextprotocol/clientInfo|)
(define server-key '|io.modelcontextprotocol/serverInfo|)
(define list-ttl-ms 3600000)      ; the tools do not change while the server runs

(struct exn:rpc exn:fail (code data))
(define (refuse code message [data #f]) (raise (exn:rpc message (current-continuation-marks) code data)))

(define (serve-mcp tools #:name name #:version version #:instructions instructions #:in [in (current-input-port)] #:out [out (current-output-port)])
  (define mouth (make-semaphore 1))
  (define (say! h)
    (define line (jsexpr->bytes (hash-set h 'jsonrpc "2.0")))
    ;; whole, also when this thread is broken as it writes
    (parameterize-break #f
      (call-with-semaphore mouth (lambda () (write-bytes line out) (newline out) (flush-output out)))))
  (define calls (make-hash))             ; a request's id -> its thread
  (define client #f)                     ; what initialize said
  (define me (hasheq 'name name 'version version))

  (define (client-name params)
    (define info (hash-ref (meta-of params) client-key client))
    (define n (and (hash? info) (or (hash-ref info 'title #f) (hash-ref info 'name #f))))
    (and (string? n) n))

  (define (result-of method params new?)
    (define (told h) (if new? (hash-set h 'resultType "complete") h))
    (define (kept h) (if new? (hash-set* h 'ttlMs list-ttl-ms 'cacheScope "private") h))
    (case method
      [("server/discover")
       (kept (told (hasheq 'supportedVersions versions 'capabilities (hasheq 'tools (hasheq)) 'instructions instructions '_meta (hasheq server-key me))))]
      [("initialize")
       (set! client (hash-ref params 'clientInfo #f))
       (define asked (hash-ref params 'protocolVersion #f))
       (hasheq 'protocolVersion (if (member asked older-versions) asked (car older-versions))
               'capabilities (hasheq 'tools (hasheq)) 'serverInfo me 'instructions instructions)]
      [("ping") (told (hasheq))]
      [("tools/list") (kept (told (hasheq 'tools (map tool->json tools))))]
      [("tools/call")
       (define wanted (hash-ref params 'name #f))
       (define t (or (findf (lambda (t) (equal? (tool-name t) wanted)) tools) (refuse -32602 (format "there is no tool ~a" wanted))))
       (define arguments (hash-ref params 'arguments (hasheq)))
       (unless (hash? arguments) (refuse -32602 "arguments: expected an object"))
       (told (with-handlers ([exn:fail? (lambda (e) (hasheq 'content (list (content-of (exn-message e))) 'isError #t))])
               (define said ((tool-run t) arguments (client-name params)))
               (hasheq 'content (map content-of (if (list? said) said (list said))) 'isError #f)))]
      [else (refuse -32601 (format "there is no method ~a" method))]))

  (define (answer id method params)
    (define asked (hash-ref (meta-of params) version-key #f))
    (define reply
      (with-handlers ([exn:break? (lambda (_) #f)]       ; cancelled: nothing more is said of it
                      [exn:rpc? (lambda (e) (rpc-error id (exn:rpc-code e) (exn-message e) (exn:rpc-data e)))]
                      [exn:fail? (lambda (e) (rpc-error id -32603 (exn-message e)))])
        (when (and asked (not (member asked versions)))
          (refuse -32022 "this version of the protocol is not spoken here" (hasheq 'supported versions 'requested asked)))
        (hasheq 'id id 'result (result-of method params (equal? asked current-version)))))
    (when reply (say! reply)))

  (define (hear m)
    (define id (hash-ref m 'id #f))
    (define method (hash-ref m 'method #f))
    (define params (let ([p (hash-ref m 'params #f)]) (if (hash? p) p (hasheq))))
    (cond
      [(and (string? method) (or (string? id) (exact-integer? id)))
       (define go (make-semaphore 0))
       ;; only a tool may take long
       (cond [(equal? method "tools/call")
              (hash-set! calls id (thread (lambda () (semaphore-wait go) (answer id method params) (hash-remove! calls id))))
              (semaphore-post go)]
             [else (answer id method params)])]
      [(equal? method "notifications/cancelled")
       (define t (hash-ref calls (hash-ref params 'requestId #f) #f))
       (when t (break-thread t))]
      [(string? method) (void)]                          ; another notification
      [(hash-has-key? m 'method) (say! (rpc-error (if (or (string? id) (exact-integer? id)) id 'null) -32600 "method: expected a string"))]
      [else (void)]))                                    ; a reply: nothing was asked

  (let loop ()
    (define line (read-bytes-line in 'any))
    (unless (eof-object? line)
      (unless (regexp-match? #px#"^\\s*$" line)
        (define m (with-handlers ([exn:fail? (lambda (_) #f)]) (bytes->jsexpr line)))
        (cond [(hash? m) (hear m)]
              [else (say! (rpc-error 'null -32700 "a line is not a JSON object"))]))
      (loop)))
  (for ([t (in-list (hash-values calls))]) (break-thread t)))

(define (meta-of params) (let ([m (hash-ref params '_meta #f)]) (if (hash? m) m (hasheq))))
(define (rpc-error id code message [data #f])
  (define e (hasheq 'code code 'message message))
  (hasheq 'id id 'error (if data (hash-set e 'data data) e)))
(define (tool->json t)
  (hasheq 'name (tool-name t) 'title (tool-title t) 'description (tool-description t) 'inputSchema (tool-schema t) 'annotations (tool-hints t)))
(define (content-of v)
  (if (tool-image? v)
      (hasheq 'type "image" 'mimeType "image/png" 'data (bytes->string/latin-1 (base64-encode (tool-image-png v) #"")))
      (hasheq 'type "text" 'text v)))
