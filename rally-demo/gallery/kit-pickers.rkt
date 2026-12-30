#lang racket/base
;; The gallery's page of rally-kit's pickers: a colour (rally #240), a date (rally #239), a time (rally #589), a font (rally #588), a theme, a key profile (rally #691), an accent and a page of settings (rally #362).
(require racket/contract/base racket/list racket/string
         "example.rkt" "example-tabs.rkt" "page.rkt" "../../rally/main.rkt" "../../rally/system.rkt" "../../rally/objects.rkt" "../../rally/element.rkt" "../../rally-kit/main.rkt" "../controls/accent-picker.rkt" (only-in "../../rally/editor.rkt" editor-state-string text-document text-style text-view text-view-document text-view-run!)
         (only-in "../../rally/test.rkt" element-theme headless-click! headless-frame! headless-key! headless-root root-overlays shortcut-mod)
         (only-in "../../rally/draw.rkt" font font-families font-names font-size font-slant font-weight))
(provide (contract-out [kit-picker-pages (listof page?)]))

(define color
  (example
   (define ink (signal "#0F6CBD"))
   (column #:gap 10 #:align 'start
           (color-picker #:key 'picker #:value ink #:width 260 #:on-change (lambda (hex) (signal-set! ink hex)))
           (text (signal-map (lambda (hex) (string-append "Ink " hex)) ink) #:key 'ink))))

(define files
  (example
   (define asking? (signal #f))
   (define opened (signal "Nothing opened"))
   (define (name-of file) (cadr (regexp-match #rx"([^/]*)$" file)))
   (define (folder-of file) (substring file 0 (- (string-length file) (string-length (name-of file)) 1)))
   (define (open-in file how) (signal-set! opened (string-append (name-of file) ", " how)))
   ;; the second question, once a file is chosen
   (define (how-to-open file)
     (picker-step '("to read" "to edit") #:title (string-append "Open " (name-of file)) #:on-choose (lambda (how) (open-in file how))))
   (define (which-file)
     (define found (arriving-items))   ; a program reads its folders here, a part at a time
     (items-fetch! found (lambda (arrive!)
                           (for ([folder 100])
                             (apply arrive! (for/list ([n 1000]) (format "letters/box ~a/letter ~a.txt" folder (+ (* folder 1000) n)))))))
     (picker-step found #:title "Open a file" #:label name-of #:detail folder-of #:on-choose how-to-open
                  #:row-actions (lambda (file)
                                  (list (action 'beside "Open beside" #:keys '((meta enter)) #:run (lambda () (open-in file "beside")))))))
   (column #:gap 8 #:align 'start
           (button "Open a file" #:key 'ask #:action (lambda () (signal-set! asking? #t)))
           (text opened #:key 'opened)
           (picker which-file #:key 'finder #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))))))

(define accents
  (example
   (define look (make-system-look))
   (define accent (signal #f))
   (define theme (signal-map (lambda (c) (accented-theme look c)) accent #:equal? eq?))
   (column #:gap 10 #:align 'start
           (accent-picker #:key 'accents #:value accent #:on-change (lambda (hex) (signal-set! accent hex)))
           (theme-preview theme #:key 'preview #:width 260)
           (text (signal-map (lambda (hex) (or hex "The usual one")) accent) #:key 'accent))))

;; a program's windows take the theme in the same way: #:follow-appearance (lambda (look) ...), where the signal is read
(define kinds
  (example
   (define chosen (signal 'paper))   ; (setting 'theme 'rally) keeps it from one run to the next
   (define look (make-system-look))
   (define theme (signal-map (lambda (id) (system-theme look #:family (find-theme-family id))) chosen #:equal? eq?))
   (column #:gap 10 #:align 'start
           (theme-picker #:key 'themes #:value chosen #:width 460 #:on-change (lambda (id) (signal-set! chosen id)))
           (theme-preview theme #:key 'preview #:width 260)
           (text (signal-map (lambda (id) (theme-family-name (find-theme-family id))) chosen) #:key 'theme))))

;; The whole program has the keys that are chosen here, the gallery's own menus with it.
(define shortcuts
  (example
   (define mine   ; a program's own: Emacs's, and one more way to save
     (key-profile 'mine "Emacs, and Ctrl-C S saves" #:from emacs-key-profile
                  #:commands (hasheq 'save '((sequence (control #\c) #\s) (sequence (control #\x) (control #\s))))))
   (define profiles (append key-profiles (list mine)))
   (define chosen (signal (key-profile-id (current-key-profile))))   ; (setting 'keys 'system) keeps it from one run to the next
   (define saved (signal 0))
   (define save (command 'save "Save" #:keys '((meta #\s)) #:run (lambda () (signal-update! saved add1))))
   (column #:gap 10 #:align 'start #:commands (list save)
           (key-profile-picker #:key 'profiles #:value chosen #:profiles profiles
                               #:on-change (lambda (id)
                                             (signal-set! chosen id)
                                             (set-key-profile! (findf (lambda (p) (eq? (key-profile-id p) id)) profiles))))
           (text-view (text-document "Cut a line here, paste it, and save.\nWith Emacs keys Ctrl-Space sets the mark.") #:key 'note #:name "Note" #:width 420 #:height 90)
           (hint-line #:width 420)
           (text (signal-map (lambda (n) (format "Saved ~a times" n)) saved) #:key 'saved))))

(define kept
  (example
   ;; an application calls (keep-settings! "Its name") once, and these are found again
   (define font-size (setting 'gallery-font-size 14 #:contract (integer-in 6 72)))
   (define wrap? (setting 'gallery-wrap #t #:contract boolean?))
   (column #:gap 10
           (property-list #:key 'settings #:width 300
                          (list (property-row "Font size" font-size #:min 6 #:max 72 #:on-change (lambda (n) (signal-set! font-size n)))
                                (property-row "Wrap lines" wrap? #:on-change (lambda (on?) (signal-set! wrap? on?)))))
           (text "A line in that size" #:font (signal-map (lambda (n) (text-style #:size (/ n 14))) font-size)))))

(define dates
  (example
   (define due (signal (day 2026 12 22)))
   (define (choose! d) (signal-set! due d))
   (column #:gap 10 #:align 'start
           (date-picker #:key 'due #:name "Due" #:value due #:on-change choose!)
           (calendar #:key 'month #:value due #:on-change choose!)
           (text (signal-map (lambda (d) (format "Day ~a" (date-day d))) due) #:key 'day))))

(define fonts
  (example
   (define chosen (signal (font #:family "Inter" #:size 16)))   ; a name in its place, "Inter", leaves out all but the family
   (define (in-words f)
     (format "~a, ~a, ~a~a" (car (font-families f)) (inexact->exact (font-size f)) (font-weight f) (if (eq? (font-slant f) 'normal) "" ", italic")))
   (column #:gap 10 #:align 'start
           (font-picker #:key 'fonts #:value chosen #:width 330 #:on-change (lambda (f) (signal-set! chosen f)))
           (text (signal-map in-words chosen) #:key 'font))))

(define times
  (example
   (define at (signal (date 0 30 14 26 12 2026 0 0 #f 0)))
   (column #:gap 10 #:align 'start
           (time-picker #:key 'when #:name "Starts" #:value at #:on-change (lambda (d) (signal-set! at d)))
           (text (signal-map (lambda (d) (format "Hour ~a, minute ~a" (date-hour d) (date-minute d))) at) #:key 'at))))

(define entries
  (list (list 'color "Color picker" "Swatches, sliders and the hexadecimal value show one colour." color)
        (list 'dates "Date picker" "The arrows go by day and week, and Page Up and Page Down by month." dates)
        (list 'times "Time picker" "The hour and the minute, written as the person's locale writes a time." times)
        (list 'fonts "Font picker" "The families this program can draw, found by typing, with the size, the weight and the slant." fonts)
        (list 'files "Picker" "A file among 100,000, found by typing while they arrive, and then how to open it. Backspace in the empty field goes back." files)
        (list 'themes "Theme picker" "The themes that come with Rally, each light and dark, with a preview in the one chosen." kinds)
        (list 'shortcuts "Key profile picker" "The computer's own shortcuts, those of Emacs, and a profile that the program adds. The choice holds for the whole gallery." shortcuts)
        (list 'accents "Accent picker" "An example to copy: rally-demo/controls/accent-picker.rkt. The colour of a program's main buttons, with a preview in a theme of its own." accents)
        (list 'kept "Settings" "Signals that are kept on disk, on a page of their own." kept)))

(define pickers-page
  (page 'kit-pickers "Kit: pickers" #:icon 'edit #:about "A colour picker, a date picker, a time picker, a font picker, a picker of files, a theme picker, a key profile picker, an accent picker and a page of settings, from rally-kit, with their code."
        #:view (lambda () (example-tabs entries))
        #:exercise example-exercise
        #:checks
        (list
         (check "a swatch is chosen by the pointer, and the field shows it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'color))
                  (define all (element-descendants (part x 'picker)))
                  (click! hl (findf (lambda (e) (and (button? e) (equal? (property e 'name) "Black"))) all)) (headless-frame! hl)
                  (expect "chosen" (said x 'ink) "Ink #000000")
                  (headless-key! hl 'right) (headless-frame! hl) (expect "by a key" (said x 'ink) "Ink #767676")))
         (check "a file is found among those that arrive, and the picker asks how to open it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'files))
                  (define (open?) (popup-shown? (part x 'finder)))
                  (click! hl (part x 'ask)) (headless-frame! hl)
                  (type! hl "letter 99999")
                  (define (there) (list-view-rows (findf list-view? (append-map element-descendants (root-overlays (headless-root hl))))))
                  (wait-for hl "the last file" (lambda () (= (rows-count (there)) 1)))
                  (headless-key! hl 'enter) (headless-frame! hl) (expect "the next question" (open?) #t)
                  (headless-key! hl 'down) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "opened" (said x 'opened) "letter 99999.txt, to edit") (expect "closed" (open?) #f)
                  (click! hl (part x 'ask)) (headless-frame! hl)
                  (wait-for hl "the first file" (lambda () (positive? (rows-count (there)))))
                  (headless-key! hl 'enter #:mods (list (shortcut-mod))) (headless-frame! hl)
                  (expect "by the row's own key" (said x 'opened) "letter 0.txt, beside")))
         (check "an accent is chosen, and the preview's theme has it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'accents))
                  (define (accent-now) (theme-color (element-theme (part x 'preview)) 'accent))
                  (define before (accent-now))
                  (click! hl (findf (lambda (e) (and (button? e) (equal? (property e 'name) "Green"))) (element-descendants (part x 'accents))))
                  (headless-frame! hl)
                  (expect "chosen" (said x 'accent) "#107C10")
                  (expect "in the preview" (equal? (accent-now) before) #f)))
         (check "a theme is chosen by the pointer and by keys, and the preview has it"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'themes))
                  (define (family-now) (theme-axis (element-theme (part x 'preview)) 'family))
                  (click! hl (findf (lambda (e) (and (button? e) (equal? (property e 'name) "Harbor"))) (element-descendants (part x 'themes))))
                  (headless-frame! hl)
                  (expect "chosen" (said x 'theme) "Harbor") (expect "in the preview" (family-now) 'harbor)
                  (headless-key! hl 'right) (headless-frame! hl) (expect "by a key" (family-now) 'graphite)))
         (check "with the keys of Emacs, a line is cut and pasted, and Ctrl-X Ctrl-S saves"
                (lambda (hl el)
                  (define before (current-key-profile))
                  (define x (show-example! hl el entries 'shortcuts))
                  (define (keys! . ks) (for ([k (in-list ks)]) (headless-key! hl k #:mods '(control)) (headless-frame! hl)))
                  (define (note) (editor-state-string (text-view-document (part x 'note))))
                  (define whole (note))
                  (dynamic-wind
                   void
                   (lambda ()
                     (click! hl (findf (lambda (e) (and (button? e) (equal? (button-text e) "Emacs"))) (element-descendants (part x 'profiles)))) (headless-frame! hl)
                     (focus-on! hl (part x 'note)) (text-view-run! (part x 'note) 'text-start) (headless-frame! hl)
                     (keys! #\k) (expect "cut" (note) (substring whole (string-length "Cut a line here, paste it, and save.")))
                     (keys! #\y) (expect "pasted" (note) whole)
                     (keys! #\x #\s) (expect "saved" (said x 'saved) "Saved 1 times"))
                   (lambda () (set-key-profile! before)))))
         (check "a day is chosen by the pointer and by keys"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'dates))
                  (define (numbered n) (findf (lambda (e) (and (button? e) (equal? (button-text e) n))) (element-descendants (part x 'month))))
                  (click! hl (numbered "10")) (headless-frame! hl) (expect "by the pointer" (said x 'day) "Day 10")
                  (focus-on! hl (numbered "10")) (headless-key! hl 'down) (headless-frame! hl) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "a week on" (said x 'day) "Day 17")))
         (check "an hour and a minute are chosen, and the time is shown"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'times))
                  (define fields (filter number-field? (element-descendants (part x 'when))))
                  (define hour (car fields))
                  (focus-on! hl (number-field-text-field hour)) (headless-key! hl #\a #:mods (list (shortcut-mod))) (type! hl "9")
                  (headless-key! hl 'enter) (headless-frame! hl)
                  ;; 14:30 is in the second half of the day, which the hour keeps where the locale counts to 12
                  (define halves? (ormap (lambda (e) (and (button? e) (eq? (property e 'role) 'radio-button))) (element-descendants (part x 'when))))
                  (expect "the hour" (said x 'at) (if halves? "Hour 21, minute 30" "Hour 9, minute 30"))))
         (check "a font is found by typing and chosen"
                (lambda (hl el)
                  (define x (show-example! hl el entries 'fonts))
                  (define field (findf text-field? (element-descendants (part x 'fonts))))
                  (define piece "a")
                  (define name (findf (lambda (n) (string-contains? (string-downcase n) piece)) (font-names)))
                  (focus-on! hl field) (type! hl piece) (headless-frame! hl)
                  (define list (findf list-view? (element-descendants (part x 'fonts))))
                  (define r (list-view-row-rect list 0))
                  (define b (element-absolute-bounds list))
                  (headless-click! hl (+ (rect-x b) (rect-x r) 10) (+ (rect-y b) (rect-y r) 5))
                  (headless-frame! hl)
                  (expect "chosen" (said x 'font) (string-append name ", 16, 400"))
                  (click! hl (findf (lambda (e) (and (button? e) (eq? (property e 'role) 'checkbox))) (element-descendants (part x 'fonts)))) (headless-frame! hl)
                  (expect "slanted" (said x 'font) (string-append name ", 16, 400, italic"))))
         (example-code-check entries))))

(define kit-picker-pages (list pickers-page))
