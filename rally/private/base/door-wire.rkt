#lang racket/base
;; The door's wire (layer 0; docs/DESIGN.md §13.6, rally #366): what the application's side (windows/door.rkt) and a
;; client's (door-link.rkt) both know. racket/base and json only, so a script that only connects loads nothing of
;; Rally's drawing or windows.
;;
;; A connection is a stream of lines, each one JSON object, UTF-8, ended by a newline: a request from the client, then
;; one reply from the application, in order; between replies, the events a client asked for. It is not HTTP, so a page in a browser cannot speak it.
;;
;;   door-version               the format's number, an integer. It goes up when a client written for the old one
;;                              would misread the new one
;;   (door-directory)           the folder of the door files of this person's programs
;;   (write-door-file! file fields)   the file a client finds a door by, readable by its owner only from the moment
;;                              it exists. fields: a hash for JSON with the port and the token
;;   (read-door-file file)      its fields, or #f for a file that is not one
;;   (read-message in [most])   the next line as a hash, or eof; raises exn:fail for a line that is too long (most bytes) or is
;;                              not one JSON object
;;   (write-message out hash)   one line, flushed    (message->bytes hash)   that line
;;   (same-token? a b)          compares all of both, however early they differ
;;   (fresh-token)              64 hexadecimal digits from the system's random source
(require json racket/file racket/random (only-in racket/port make-limited-input-port))
(provide door-version door-directory write-door-file! read-door-file read-message write-message message->bytes same-token? fresh-token
         most-line-bytes)

(define door-version 1)

;; A request is small; a reply may hold a document's text. The limit is on what is read from the other side, and the door says
;; so in place of a reply that is longer (windows/door.rkt).
(define most-line-bytes (* 4 1024 1024))

;; Per person, and private to them where the system has such a place: the run-time folder on a desktop that names one
;; (it is the person's alone and goes when they log out), else beside the person's other application data.
(define (door-directory)
  (define (env name)
    (define v (getenv name))
    (and v (not (string=? v "")) (complete-path? v) v))
  (case (system-type 'os)
    [(macosx) (build-path (find-system-path 'home-dir) "Library" "Application Support" "Rally" "doors")]
    [(windows) (build-path (or (env "LOCALAPPDATA") (find-system-path 'home-dir)) "Rally" "doors")]
    [else (cond [(env "XDG_RUNTIME_DIR") => (lambda (d) (build-path d "rally" "doors"))]
                [else (build-path (or (env "XDG_STATE_HOME") (build-path (find-system-path 'home-dir) ".local" "state"))
                                  "rally" "doors")])]))

;; The folder is made the owner's alone, and the file is the owner's alone from its creation: there is no moment at
;; which another person could open it. On Windows the mode says nothing; the folder is in the person's profile, which
;; the system keeps from other people.
(define (write-door-file! file fields)
  (define dir (let-values ([(base _name _dir?) (split-path file)]) base))
  (make-directory* dir)
  (unless (eq? (system-type 'os) 'windows)
    (file-or-directory-permissions dir #o700))   ; raises when the folder is someone else's: then there is no door
  (when (file-exists? file) (delete-file file))  ; a mode is given to a new file only
  (call-with-output-file file #:exists 'error #:permissions #o600
    (lambda (out) (write-json fields out) (newline out))))

(define (read-door-file file)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define v (call-with-input-file file read-json))
    (and (hash? v) (eqv? (hash-ref v 'rally-door #f) door-version)
         (exact-positive-integer? (hash-ref v 'port #f)) (string? (hash-ref v 'token #f))
         v)))

(define (read-message in [most most-line-bytes])
  (define line (read-bytes-line (make-limited-input-port in most #f) 'linefeed))
  (cond
    [(eof-object? line) eof]
    [(>= (bytes-length line) most) (error 'door "a line is longer than ~a bytes" most)]
    [else
     (define v (with-handlers ([exn:fail? (lambda (_) (error 'door "a line is not JSON"))])
                 (bytes->jsexpr line)))
     (unless (hash? v) (error 'door "a line is not a JSON object"))
     v]))

(define (message->bytes h) (bytes-append (jsexpr->bytes h) #"\n"))
(define (write-message out h)
  (write-bytes (message->bytes h) out)
  (flush-output out))

(define (same-token? a b)
  (define x (string->bytes/utf-8 a)) (define y (string->bytes/utf-8 b))
  (and (= (bytes-length x) (bytes-length y))
       (zero? (for/fold ([d 0]) ([p (in-bytes x)] [q (in-bytes y)]) (bitwise-ior d (bitwise-xor p q))))))

(define (fresh-token)
  (apply string-append (for/list ([b (in-bytes (crypto-random-bytes 32))])
                         (string-append (if (< b 16) "0" "") (number->string b 16)))))
