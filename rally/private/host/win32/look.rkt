#lang racket/base
;; What Windows says of how things look (layer 3; rally #306), as system-look.rkt's value.
;;
;;   (read-look) -> system-look: all of it, read now
;;   (light-taskbar?) -> whether the taskbar is light, which has a setting apart from that for programs
;;
;; A contrast theme has colours of its own and no scheme: whether its window colour is dark says which it is, and the colour of
;; what is selected is its accent, since the person's accent is not shown under one.
(require ffi/unsafe "ffi.rkt" (only-in "../../drawing/system-look.rkt" make-system-look unit-rgb->hex))
(provide read-look light-taskbar?)

(define SPI_GETNONCLIENTMETRICS #x0029) (define SPI_GETHIGHCONTRAST #x0042) (define SPI_GETCLIENTAREAANIMATION #x1042)
(define COLOR_WINDOW 5) (define COLOR_HIGHLIGHT 13)
(define-abi-fact HIGHCONTRAST-SIZE 16 #:c "sizeof(HIGHCONTRASTW)")
(define-abi-fact HIGHCONTRAST-FLAGS 4 #:c "offsetof(HIGHCONTRASTW, dwFlags)")
(define-abi-fact NONCLIENTMETRICS-SIZE 504 #:c "sizeof(NONCLIENTMETRICSW)")
(define-abi-fact MESSAGE-FACE 436 #:c "offsetof(NONCLIENTMETRICSW, lfMessageFont) + offsetof(LOGFONTW, lfFaceName)")

;; What (get memory) gives, with n bytes that stay in place, zeroed; the first number in them is their size, as Windows asks.
(define (call-with-sized n get)
  (define p (malloc n 'atomic-interior))
  (memset p 0 n)
  (ptr-set! p _uint32 n)
  (get p))
(define (parameter? which n p) (not (zero? (SystemParametersInfoW which n p 0))))

;; A number the person's settings hold, or #f.
(define (user-setting path name)
  (define v (malloc _DWORD 'atomic-interior))
  (call-with-sized 4
    (lambda (n)
      (ptr-set! n _uint32 4)
      (and (zero? (RegGetValueW HKEY_CURRENT_USER (string-append "Software\\Microsoft\\" path) name RRF_RT_REG_DWORD #f v n))
           (ptr-ref v _uint32)))))
(define (personal name) (user-setting "Windows\\CurrentVersion\\Themes\\Personalize" name))
(define (light-taskbar?) (eqv? 1 (personal "SystemUsesLightTheme")))

(define (high-contrast?)
  (call-with-sized HIGHCONTRAST-SIZE
    (lambda (p) (and (parameter? SPI_GETHIGHCONTRAST HIGHCONTRAST-SIZE p)
                     (bitwise-bit-set? (ptr-ref p _uint32 'abs HIGHCONTRAST-FLAGS) 0)))))   ; HCF_HIGHCONTRASTON
;; "Animation effects" is off
(define (still?)
  (call-with-sized 4 (lambda (p) (and (parameter? SPI_GETCLIENTAREAANIMATION 0 p) (zero? (ptr-ref p _int))))))
(define (interface-face)
  (call-with-sized NONCLIENTMETRICS-SIZE
    (lambda (p)
      (define face (and (parameter? SPI_GETNONCLIENTMETRICS NONCLIENTMETRICS-SIZE p) (wide-z->string (ptr-add p MESSAGE-FACE))))
      (and face (not (string=? face "")) face))))

;; A colour as Windows has it, #x00BBGGRR, as red, green and blue from 0 to 1.
(define (channels c) (for/list ([shift '(0 -8 -16)]) (/ (bitwise-and (arithmetic-shift c shift) 255) 255)))
(define (dark? c) (< (apply + (map * '(0.299 0.587 0.114) (channels c))) 1/2))

(define (read-look)
  (define contrast? (high-contrast?))
  (define accent (if contrast? (GetSysColor COLOR_HIGHLIGHT) (user-setting "Windows\\DWM" "AccentColor")))
  (define percent (user-setting "Accessibility" "TextScaleFactor"))              ; 100 to 225
  (make-system-look #:scheme (if (if contrast? (dark? (GetSysColor COLOR_WINDOW)) (eqv? 0 (personal "AppsUseLightTheme"))) 'dark 'light)
                    #:high-contrast? contrast?
                    #:accent (and accent (apply unit-rgb->hex (channels accent)))
                    #:font-face (interface-face)
                    #:text-scale (if (and percent (<= 100 percent 225)) (/ percent 100) 1)
                    #:reduced-motion? (still?)
                    #:reduced-transparency? (eqv? 0 (personal "EnableTransparency"))))
