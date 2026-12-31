#lang racket/base
;; rally-tools/foreign-check.rkt can read all that the sources say of foreign functions (#987). Whether it is right, only each system's compiler says: .github/workflows/foreign.yml.
(require "temp.rkt" rackunit racket/file racket/string "../rally-tools/foreign-check.rkt")

(define folder (make-temporary-directory "rally-foreign-~a"))
;; the least that is told of whole: what cannot be is named in the tool's report
(for ([system (in-list systems)])
  (test-case (format "~a: what the sources say is read, and nearly all of it told whole" system)
    (define-values (entries left file) (emit system folder))
    (define text (file->string file))
    (define lines (length (regexp-match* #rx"(?m:^#line )" text)))
    (define partly (length (regexp-match* #rx"(?m:^RALLY_[^\n]*Unknown)" text)))
    (check-true (> lines 30) (format "~a found" lines))
    (check-equal? (length entries) lines)
    (check-true (< (* 10 partly) lines) (format "~a of ~a have a type that is not told" partly lines))))

(test-case "a function's type, a COM method and a structure become what the compiler compares"
  (define-values (entries left file) (emit 'windows folder))
  (define text (file->string file))
  (for ([said '("RALLY_FUNCTION(PostMessageW, -1, Int<int>, Pointer, Int<uint32_t>,"
                "RALLY_METHOD(ITaskbarList3, SetProgressValue, 9, Int<int32_t>, Pointer, Pointer, Int<uint64_t>, Int<uint64_t>);"
                "RALLY_MIRROR(MSG, of_ffi_MSG);"
                "RALLY_NUMBER((sizeof(NONCLIENTMETRICSW)), 504LL);")])
    (check-true (string-contains? text said) said)))
