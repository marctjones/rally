#lang racket/base
;; Signatures beside an item, in minisign's format, so that they can be checked without this program:   minisign -Vm FILE -P KEY
;; Ed25519 over BLAKE2b, both by the libcrypto that Racket has.
(require (rename-in racket/contract/base [-> c->]) racket/match racket/random net/base64 ffi/unsafe openssl/libcrypto)
(provide
 (contract-out
  [struct secret ([id (bytes-len/c 8)] [seed (bytes-len/c 32)])]
  [new-secret (c-> secret?)]
  [public-key (c-> secret? string?)]
  [sign (c-> secret? bytes? string? bytes?)]            ; the comment is signed as well
  [verify (c-> string? bytes? bytes? (or/c #f string?))]))   ; the comment, or #f
(define ((bytes-len/c n) v) (and (bytes? v) (= n (bytes-length v))))
(struct secret (id seed))
(define (new-secret) (secret (crypto-random-bytes 8) (crypto-random-bytes 32)))

(define-syntax-rule (define-crypto name type) (define name (get-ffi-obj 'name libcrypto type)))
(define ed25519 1087)
(define-crypto EVP_PKEY_new_raw_private_key (_fun _int (_pointer = #f) _bytes _size -> _pointer))
(define-crypto EVP_PKEY_new_raw_public_key (_fun _int (_pointer = #f) _bytes _size -> _pointer))
(define-crypto EVP_PKEY_get_raw_public_key (_fun _pointer (out : (_bytes o 32)) (_n : (_ptr i _size) = 32) -> (ok : _int) -> (and (= 1 ok) out)))
(define-crypto EVP_PKEY_free (_fun _pointer -> _void))
(define-crypto EVP_MD_CTX_new (_fun -> _pointer))
(define-crypto EVP_MD_CTX_free (_fun _pointer -> _void))
(define-crypto EVP_blake2b512 (_fun -> _pointer))
(define-crypto EVP_Digest (_fun (b : _bytes) (_size = (bytes-length b)) (out : (_bytes o 64)) (_pointer = #f) _pointer (_pointer = #f) -> (ok : _int) -> (if (= 1 ok) out (error 'sign "BLAKE2b failed"))))
(define-crypto EVP_DigestSignInit (_fun _pointer (_pointer = #f) (_pointer = #f) (_pointer = #f) _pointer -> _int))
(define-crypto EVP_DigestVerifyInit (_fun _pointer (_pointer = #f) (_pointer = #f) (_pointer = #f) _pointer -> _int))
(define-crypto EVP_DigestSign (_fun _pointer (out : (_bytes o 64)) (_n : (_ptr i _size) = 64) (b : _bytes) (_size = (bytes-length b)) -> (ok : _int) -> (and (= 1 ok) out)))
(define-crypto EVP_DigestVerify (_fun _pointer (s : _bytes) (_size = (bytes-length s)) (b : _bytes) (_size = (bytes-length b)) -> _int))

(define (with-key key use)
  (unless key (error 'sign "libcrypto does not take the key"))
  (define ctx (EVP_MD_CTX_new))
  (dynamic-wind void (lambda () (use key ctx)) (lambda () (EVP_MD_CTX_free ctx) (EVP_PKEY_free key))))
(define (sign-bytes s b)
  (with-key (EVP_PKEY_new_raw_private_key ed25519 (secret-seed s) 32)
    (lambda (key ctx) (or (and (= 1 (EVP_DigestSignInit ctx key)) (EVP_DigestSign ctx b)) (error 'sign "signing failed")))))
(define (signed-by? key signature b)
  (with-key (EVP_PKEY_new_raw_public_key ed25519 key 32)
    (lambda (key ctx) (and (= 1 (EVP_DigestVerifyInit ctx key)) (= 1 (EVP_DigestVerify ctx signature b))))))
(define (blake b) (EVP_Digest b (EVP_blake2b512)))
(define (64-of b) (base64-encode b #""))

(define (public-key s)
  (define key (with-key (EVP_PKEY_new_raw_private_key ed25519 (secret-seed s) 32) (lambda (key _) (EVP_PKEY_get_raw_public_key key))))
  (bytes->string/latin-1 (64-of (bytes-append #"Ed" (secret-id s) key))))
(define (sign s b comment)
  (define signature (sign-bytes s (blake b)))
  (define said (string->bytes/utf-8 comment))
  (bytes-append #"untrusted comment: check with minisign\n" (64-of (bytes-append #"ED" (secret-id s) signature))
                #"\ntrusted comment: " said #"\n" (64-of (sign-bytes s (bytes-append signature said))) #"\n"))
(define (verify public b signature)
  (define key (base64-decode (string->bytes/utf-8 public)))
  (match (regexp-match #px#"^untrusted comment: [^\n]*\n([A-Za-z0-9+/=]+)\ntrusted comment: ([^\n]*)\n([A-Za-z0-9+/=]+)\n?$" signature)
    [(list _ (app base64-decode main) comment (app base64-decode over))
     (and (= 42 (bytes-length key)) (= 74 (bytes-length main)) (= 64 (bytes-length over))
          (equal? #"ED" (subbytes main 0 2))
          (equal? (subbytes key 2 10) (subbytes main 2 10))
          (signed-by? (subbytes key 10) (subbytes main 10) (blake b))
          (signed-by? (subbytes key 10) over (bytes-append (subbytes main 10) comment))
          (bytes->string/utf-8 comment #\?))]
    [_ #f]))
