#lang rally
;; A settings window: what a person chooses is kept on the disk and shows at once, in the preview beside it
(require (only-in rally/draw font))
(provide settings size line-numbers? family reset!)

(define families '("Sans" "Serif" "Mono"))
(define looks '((system . "As the system") (light . "Light") (dark . "Dark")))
(define usual (hash 'size 14 'spacing 1.2 'letters "Sans" 'appearance 'system 'numbers #t 'wrap #t 'author "" 'every 5 'keep-copies #t))
(define (kept key) (setting key (hash-ref usual key)))

(state size #:from (kept 'size))
(state spacing #:from (kept 'spacing))
(state family #:from (kept 'letters))
(state look #:from (kept 'appearance))
(state line-numbers? #:from (kept 'numbers))
(state wrap? #:from (kept 'wrap))
(state author #:from (kept 'author))
(state every #:from (kept 'every))
(state copies? #:from (kept 'keep-copies))

(define (reset!)
  (set! size 14) (set! spacing 1.2) (set! family "Sans") (set! look 'system) (set! line-numbers? #t)
  (set! wrap? #t) (set! author "") (set! every 5) (set! copies? #t))
(derived changed? (not (equal? (list size spacing family look line-numbers? wrap? author every copies?) (list 14 1.2 "Sans" 'system #t #t "" 5 #t))))

;; One line of a page: what it is, and the control
(part (setting-row label control #:note [note #f])
  (column #:gap 2
    (row #:gap 12 #:align 'center (text label #:width 130) control)
    (when note (text note #:foreground 'text-2 #:wrap? #t))))

(part (preview)
  (define (numbered i line) (if line-numbers? (format "~a  ~a" i line) line))
  (column #:gap (* size (- spacing 1)) #:padding 12
    (text (numbered 1 (string-append "Written in " family)) #:font (font #:size size))
    (text (numbered 2 (if (string=? author "") "by nobody yet" (string-append "by " author))) #:font (font #:size size))))

(window (settings) "Settings" #:width 520 #:height 480 #:follow-appearance chosen-theme
  (define (chosen-theme given)
    (case look [(light) light-theme] [(dark) dark-theme] [else (system-theme given)]))
  (define looks-page
    (column #:padding 12 #:gap 12
      (setting-row "Look" (radio-group (map car looks) #:label (lambda (l) (cdr (assq l looks))) #:selected look #:name "Look"))
      (setting-row "Letters" (choice families #:selected family #:name "Letters"))
      (setting-row "Size" (number-field size #:min 8 #:max 40 #:name "Size" #:width 80))
      (setting-row "Line spacing" (slider #:value spacing #:min 1 #:max 2 #:step 0.1 #:width 160 #:name "Line spacing"))
      (switch "Line numbers" #:checked? line-numbers?)
      (preview)))
  (define files-page
    (column #:padding 12 #:gap 12
      (setting-row "Author" (text-field author #:name "Author" #:width 200) #:note "Goes into each new file")
      (checkbox "Wrap long lines" #:checked? wrap?)
      (checkbox "Keep copies of what is not saved" #:checked? copies?)
      (when copies?
        (setting-row "Every" (row #:gap 6 #:align 'center (number-field every #:min 1 #:max 60 #:name "Minutes" #:width 70) (text (if (= every 1) "minute" "minutes")))))))
  (column
    (tabs (list (tab 'look "Look" looks-page) (tab 'files "Files" files-page)) #:name "Pages" #:grow 1)
    (row #:padding 12 #:gap 8
      (button "Reset" #:enabled? changed? #:action reset!)
      (text (if changed? "Changed from what comes with it" "") #:grow 1)
      (button "Done" #:style-class 'accent #:action (lambda () (window-close! this-window))))))

(module+ main
  (set-app-name! "Settings")
  (keep-settings! "Rally language settings")
  (void (settings))
  (wait-for-windows))
