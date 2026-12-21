#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/credentials))
@(define ev (make-base-eval '(require rally/platform/credentials)))

@title[#:tag "credentials"]{Credentials}
@defmodule[rally/platform/credentials]

Secrets such as an API key, kept in the system's own store and never in a file of the program's.
A secret is found by a service name and an account.

@itemlist[
 @item{macOS: a generic password in the default keychain (the login keychain), labelled
       @tt{service (account)}.}
 @item{Windows: a generic credential in Credential Manager, persisted for the user on this machine.
       Its target name is @tt{service:account}, with @litchar{\} and @litchar{:} in the service
       escaped by @litchar{\}; the secret is stored as UTF-16.}
 @item{Linux: an item in the Secret Service's default collection (GNOME Keyring, KWallet,
       KeePassXC) through libsecret, with the schema @tt{org.racket-lang.rally.Credential} and the
       attributes @tt{service} and @tt{account}. It needs @filepath{libsecret-1.so.0} and a running
       secret service.}]

@defproc[(credential-set! [service credential-name?] [account account?] [secret secret?]) void?]{
Stores @racket[secret], replacing any stored before for @racket[service] and @racket[account].
Raises @racket[exn:fail] if the store refuses, for example when it is locked and the user
declines to unlock it.}

@defproc[(credential-ref [service credential-name?] [account account?]) (or/c #f secret?)]{
The secret stored for @racket[service] and @racket[account], or @racket[#f].}

@defproc[(credential-remove! [service credential-name?] [account account?]) boolean?]{
Removes the secret; @racket[#t] if there was one.
@examples[#:eval ev
  (parameterize ([current-credentials-backend (make-test-credentials-backend)])
    (credential-set! "org.example.assistant" "api" "sk-123")
    (list (credential-ref "org.example.assistant" "api")
          (credential-remove! "org.example.assistant" "api")
          (credential-ref "org.example.assistant" "api")))]}

@defproc[(credential-name? [v any/c]) boolean?]{A non-empty string with no NUL.}
@defproc[(account? [v any/c]) boolean?]{A string with no NUL, the empty string included.}
@defproc[(secret? [v any/c]) boolean?]{A string with no NUL.}

@section{Credentials Backends}

@defproc[(credentials-backend? [v any/c]) boolean?]{Recognizes a backend.}
@defproc[(make-credentials-backend [#:name name symbol?]
                                   [#:set! set (-> credential-name? account? secret? any)]
                                   [#:ref ref (-> credential-name? account? (or/c #f secret?))]
                                   [#:remove! remove (-> credential-name? account? any/c)])
         credentials-backend?]{A backend from its procedures; @racket[remove] returns true when it
removed something.}
@defproc[(credentials-backend-name [b credentials-backend?]) symbol?]{The backend's name.}
@defparam[current-credentials-backend backend (or/c #f credentials-backend?)]{
The backend in use; @racket[#f] means @racket[(system-credentials-backend)].}
@defproc[(system-credentials-backend) credentials-backend?]{The backend for the running system,
made once.}
@defproc[(make-test-credentials-backend) credentials-backend?]{A backend that keeps secrets in
memory, in a store of its own.}
