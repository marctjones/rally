#lang rally
;; A registration with a slow server. What is wrong with a field follows from what is in the fields; it shows once the field has been left, or
;; when the person sends
(require racket/date racket/match "countries.rkt")
(provide open-registration (struct-out person) (struct-out refused))

(struct person (name email born country password) #:transparent)
;; What a server answers when a field is not to its liking; anything else is success. A connection that fails raises an exception
(struct refused (field message) #:transparent)

(define (slow-server p)
  (sleep (+ 2 (* 3 (random))))
  (when (< (random) 1/3) (raise (exn:fail:network "The server did not answer." (current-continuation-marks))))
  (if (member (person-email p) '("ada@example.com" "taken@example.com")) (refused 'email "This e-mail is taken") 'registered))

(define (text->day s)      ; a date, or #f
  (match (regexp-match #px"^\\s*(\\d{4})-(\\d{1,2})-(\\d{1,2})\\s*$" s)
    [(list _ y m d) (with-handlers ([exn:fail? (lambda (_) #f)])
                      (seconds->date (find-seconds 0 0 12 (string->number d) (string->number m) (string->number y))))]
    [_ #f]))
(define (born-problem d)
  (cond [(not d) "Enter a day as yyyy-mm-dd"]
        [(> (date->seconds d) (current-seconds)) "This day is still to come"]
        [(< (date-year d) 1900) "Enter a year from 1900"]
        [else #f]))

;; A control beside its label, with what is wrong under it
(part (entry label problem control)
  (column #:gap 2
    (row #:gap 12 #:align 'center (text label #:width 130) control)
    (when problem (text problem #:foreground 'error #:live 'polite))))
(part (line label value problem #:all? all? #:obscured? [obscured? #f] #:hint [hint ""])
  (state left? #f)
  (derived shown (and (or left? all?) problem))
  (entry label shown (text-field value #:name label #:grow 1 #:problem shown #:obscured? obscured? #:placeholder hint #:on-leave (lambda () (set! left? #t)))))

(window (open-registration #:server [server slow-server]) "Registration" #:width 480 #:height 520
        #:on-close (lambda () (stop!)) #:follow-appearance (lambda (_) (if dark? dark-theme light-theme))
  (state dark? #f)
  (state name "") (state email "") (state day "") (state country "") (state password "") (state again "") (state agreed? #f)
  (derived born (text->day day))
  (state taken '())        ; the e-mails that the server refused, each with its message
  (state all? #f)          ; whether to show what is wrong with every field
  (state status 'editing)  ; or 'sending, the message of a failure, or the person who was registered
  (derived sending? (eq? status 'sending))

  ;; -- what is wrong, a message or #f --
  (derived name-problem (and (string=? (string-trim name) "") "Enter your name"))
  (derived email-problem
    (cond [(not (regexp-match? #px"^[^@\\s]+@[^@\\s]+\\.[^@\\s.]+$" (string-trim email))) "Enter an address such as ann@example.com"]
          [(assoc email taken) => cdr]
          [else #f]))
  (derived country-problem (and (not (member country countries)) "Choose a country from the list"))
  (derived password-problem (and (< (string-length password) 8) "Use at least 8 characters"))
  (derived again-problem (cond [(string=? again "") "Enter the password again"] [(not (string=? again password)) "The two passwords are not the same"] [else #f]))
  (derived terms-problem (and (not agreed?) "Accept the terms to go on"))
  (derived problems (list name-problem email-problem (born-problem born) country-problem password-problem again-problem terms-problem))

  ;; -- sending --
  (define stop! void)
  (define (send!)
    (set! all? #t)
    (define wrong (index-where problems values))
    (cond [wrong (focus! (list-ref controls wrong) this-window)]
          [(not sending?)
           (define p (person name email born country password))
           (set! status 'sending)
           (set! stop! (in-background (lambda () (server p)) #:done (lambda (answer) (answered! p answer)) #:failed (lambda (e) (set! status (exn-message e)))))]))
  (define (cancel!) (when sending? (stop!) (set! status 'editing)))
  (define (answered! p answer)
    (match answer
      [(refused 'email message) (set! taken (cons (cons (person-email p) message) taken)) (set! status 'editing) (send!)]
      [(refused _ message) (set! status message)]
      [_ (set! status p)]))

  ;; -- what is shown --
  (state country-left? #f)
  (derived country-shown (and (or country-left? all?) country-problem))
  (define country-box
    (combo-box country countries #:name "Country" #:placeholder "Type to search" #:grow 1 #:problem country-shown #:on-leave (lambda () (set! country-left? #t))))
  (define controls
    (list (line "Name" name name-problem #:all? all?)
          (line "E-mail" email email-problem #:all? all?)
          (line "Date of birth" day (born-problem born) #:all? all? #:hint "yyyy-mm-dd")
          (entry "Country" country-shown country-box)
          (line "Password" password password-problem #:all? all? #:obscured? #t)
          (line "Password again" again again-problem #:all? all? #:obscured? #t)
          (column #:gap 2 (checkbox "I accept the terms" #:checked? agreed?)
                  (when (and all? terms-problem) (text terms-problem #:foreground 'error #:live 'polite)))))
  (define form-page
    (column #:gap 12 #:grow 1 #:keys (hash 'enter send! 'escape cancel!)
      (scroll-area #:grow 1 (column #:padding 4 #:gap 8 controls))
      (cond [sending? (row #:gap 8 #:align 'center (text "Sending..." #:live 'polite) (progress #:name "Sending" #:value #f #:grow 1) (button "Cancel" #:action cancel!))]
            [(string? status) (row #:gap 8 #:align 'center (text status #:wrap? #t #:grow 1 #:foreground 'error #:live 'assertive) (button "Try again" #:action send!))]
            [else (row)])
      (button "Send" #:style-class 'accent #:align-self 'end #:enabled? (not sending?) #:action send!)))
  (column #:padding 16 #:gap 12
    (row (text "Registration" #:font 'title #:grow 1) (switch "Dark" #:checked? dark?))
    (if (person? status) (summary status) form-page)))

(part (summary p)
  (column #:gap 12 #:grow 1
    (text "You are registered" #:font 'title #:live 'polite)
    (for/list ([label '("Name" "E-mail" "Date of birth" "Country")]
               [value (list (person-name p) (person-email p) (format-date (person-born p) 'long) (person-country p))])
      (row #:gap 12 (text label #:foreground 'text-2 #:width 130) (text value)))))

(module+ main
  (set-app-name! "Registration")
  (void (open-registration))
  (wait-for-windows))
