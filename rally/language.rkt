#lang racket/base
;; The language of `#lang rally` (docs/LANGUAGE.md, rally #597): racket/base with racket/list and racket/string, rally, and the forms of
;; private/language/syntax.rkt. A module of plain Racket and one of this language require each other as any two do.
(require racket/list racket/string "private/language/background.rkt" (only-in "private/tree/kind.rkt" kind)
         (except-in "main.rkt" action action-with items-filter items-sort items-count items-ref items->list open-window icon)
         (except-in "private/language/syntax.rkt" #%app #%module-begin)
         (rename-in (only-in "private/language/syntax.rkt" #%app #%module-begin) [#%app app] [#%module-begin module-begin]))
(provide kind
         (except-out (all-from-out racket/base) #%app #%module-begin)
         (all-from-out racket/list racket/string "main.rkt" "private/language/background.rkt" "private/language/syntax.rkt")
         (rename-out [app #%app] [module-begin #%module-begin]))
