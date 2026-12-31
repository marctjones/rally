#lang racket/base
;; Rally's own drawing values (#364): colours, fonts, paths and pictures are immutable, equal when they say the same, and
;; owe nothing to racket/draw; and a name that racket/draw's objects had says what replaced it.
(require rackunit (only-in "pixels.rkt" get-argb-pixels) file/convertible file/sha1 syntax/macro-testing
         "../rally/draw.rkt" "../rally/editor.rkt" (except-in "../rally/private/drawing/fonts.rkt" font-names register-font-file!) (submod "../rally/private/drawing/gfx.rkt" recording) (only-in "../rally/private/host/native/clip-parts.rkt" picture-from) "../rally-tools/surface.rkt")

(test-case "colours: strings and numbers say the same, names in any case and with spaces"
  (check-equal? (parse-color "#1A73E8") (rgba 26 115 232))
  (check-equal? (parse-color "#001A73E8") (rgba 26 115 232 0))
  (check-equal? (parse-color "Light Gray") (parse-color "lightgray"))
  (check-equal? (color-with-alpha "red" 1/2) (rgba 255 0 0 0.5))
  (check-exn #rx"a colour" (lambda () (parse-color "no such colour")))
  (check-exn #rx"byte" (lambda () (rgba 256 0 0))))

(test-case "fonts: defaults, names for weights, a list of families, and a change of one part"
  (check-equal? (font #:family "Inter" #:weight 'bold) (font #:family '("Inter") #:size 14.0 #:weight 700))
  (check-equal? (font-with (font #:family '("Inter" system) #:size 12) #:slant 'italic) (font #:family '("Inter" system) #:size 12 #:slant 'italic))
  (check-exn #rx"contract" (lambda () (font #:family "one, two")))
  (check-exn #rx"contract" (lambda () (font #:size 0))))

(test-case "a text takes the first of its font's families there is, and the features it asks for"
  (define inter (ensure-inter!))
  (define (width f [s "1171 Wave"]) (text-layout-width (lay-out-text (list (styled-run s f "black")))))
  (check-= (width (font #:family (list "No Such Family" inter))) (width (font #:family inter)) 0.01)
  ;; Inter's 1 is narrow but in figures of one width
  (define tabular (font #:family inter #:features (hash "tnum" 1)))
  (check-= (width tabular "1111") (width tabular "0000") 0.01))

(test-case "paths: a part starts with a move, and scaling makes another"
  (define p (path '((move 1 2) (curve 1 2 3 4 5 6) (line 0 0) (close))))
  (check-equal? (path-steps (path-scale p 2 10)) '((move 2 20) (curve 2 20 6 40 10 60) (line 0 0) (close)))
  (check-exn #rx"move" (lambda () (path '((line 1 2)))))
  (check-exn #rx"move" (lambda () (path '((move 1 2) (close) (line 1 2)))))
  ;; it fills what it goes round, on a recording as on a picture
  (define (draw g) (fill-path! g "blue" (path '((move 0 0) (line 8 0) (line 8 8) (line 0 8) (close))) 1 1))
  (define-values (w h bs) (picture-pixels (render-picture 10 10 draw)))
  (define (at x y) (bytes->list (subbytes bs (* 4 (+ x (* y w))) (* 4 (+ 1 x (* y w))))))
  (check-equal? (list (at 5 5) (at 0 0)) '((0 0 255 255) (0 0 0 0))))

(test-case "a picture's colours are those its file's profile means (#761)"
  (define (colour file) (define-values (w h bs) (picture-pixels (read-picture file))) (bytes->list (subbytes bs 0 4)))
  (define file (write-picture (render-picture 4 4 (lambda (g) (fill-rect! g "#d2503c" 0 0 4 4)))))
  (check-equal? (colour file) '(210 80 60 255) "without one, as it is written")
  ;; the parts gAMA and cHRM, with the primaries of Display P3, after the 33 bytes that a PNG file starts with
  (define p3 (hex-string->bytes "0000000467414d410000b18f0bfc6105000000206348524d00007a2600008084000109a000007d000000678400010d8800003a9800001770f1f8ca57"))
  (for ([is (colour (bytes-append (subbytes file 0 33) p3 (subbytes file 33)))] [due '(229 66 45 255)]) (check-= is due 3)))

(test-case "pictures: drawn at a scale, drawn from, kept as they were, and refused when they are no picture"
  (define p (render-picture 4 3 #:scale 2 (lambda (g) (fill-rect! g "red" 0 0 2 3))))
  (check-equal? (call-with-values (lambda () (picture-size p)) list) '(4 3))
  (define again (render-picture 4 3 #:scale 2 (lambda (g) (draw-image! g p 0 0))))
  (check-equal? again p)
  (define-values (w h bs) (picture-pixels p))
  (check-equal? (list w h) '(8 6))
  (check-equal? (pixels->picture w h bs #:scale 2) p)
  (check-equal? (read-picture (open-input-bytes (write-picture p 'png)) #:scale 2) p)
  (check-equal? (read-picture (convert p 'png-bytes) #:scale 2) p "as a manual shows it")
  (check-true (picture? (read-picture (write-picture p 'jpeg))))
  (check-false (read-picture #"GIF?")))

(test-case "a picture's file says its scale, and is read at it when asked (#614)"
  (define (scale-of bs) (picture-scale (read-picture bs #:scale 'file)))
  (define (drawn scale) (render-picture 4 3 #:scale scale (lambda (g) (fill-rect! g "red" 0 0 2 3))))
  (for* ([scale '(1 2 3)] [format '(png jpeg)]) (check-equal? (scale-of (write-picture (drawn scale) format)) scale (symbol->string format)))
  (check-equal? (read-picture (write-picture (drawn 2)) #:scale 'file) (drawn 2))
  (check-equal? (picture-scale (read-picture (write-picture (drawn 2)))) 1 "not asked")
  ;; a bitmap of one pixel, as Windows' clipboard has it: pixels to a metre
  (define (bmp metre)
    (define (u32 n) (integer->integer-bytes n 4 #t #f))
    (bytes-append #"BM" (u32 58) (u32 0) (u32 54) (u32 40) (u32 1) (u32 1) #"\1\0\30\0" (u32 0) (u32 4) (u32 metre) (u32 metre) (u32 0) (u32 0) (bytes 0 0 255 0)))
  (check-equal? (map (lambda (m) (scale-of (bmp m))) '(0 2835 3780 5669 7559 11811)) '(1 1 1 2 2 1) "nothing, 72, 96, 144, 192, and a scan of 300")
  ;; a file that is cut off, or says a part longer than itself
  (define file (write-picture (drawn 2)))
  (for ([n (in-range (bytes-length file))]) (check-not-exn (lambda () (read-picture (subbytes file 0 n) #:scale 'file))))
  (check-not-exn (lambda () (read-picture (bytes-append (subbytes file 0 33) #"\377\377\377\377pHYs" (make-bytes 20 1)) #:scale 'file)))
  (check-equal? (picture-from file) (drawn 2) "as the clipboard's"))

(test-case "a picture with more pixels than the limit is told apart from a file that holds none (#410)"
  (define file (write-picture (render-picture 6 4 void)))
  (define (read most [from file]) (parameterize ([current-picture-limit most]) (read-picture from #:too-large list)))
  (check-pred picture? (read 24) "as many as it may have")
  (check-pred picture? (read #f))
  (check-equal? (read 23) '(6 4))
  (check-equal? (read 23 (open-input-bytes file)) '(6 4))
  (check-false (read 23 #"GIF?") "none is not one that is too large")
  (check-false (parameterize ([current-picture-limit 23]) (read-picture file)) "as before, where nobody asks")
  (check-equal? (current-picture-limit) 100000000)
  (check-exn exn:fail:contract? (lambda () (current-picture-limit 0)))
  ;; what every host reads the clipboard's and a drag's with
  (parameterize ([current-picture-limit 23])
    (check-false (picture-from file))
    (check-false (picture-from '(50000 . 50000)) "found too large by the host"))
  (check-pred picture? (picture-from file))
  ;; a file is read no further than one of so many pixels can be long (#440)
  (define endless (make-input-port 'endless (lambda (bs) (bytes-fill! bs 65) (bytes-length bs)) #f void))
  (check-false (read 1000 endless)))

(test-case "a name that is gone says what to write instead"
  (check-exn #rx"use path, with the step" (lambda () (convert-syntax-error (path-move-to! 1 2))))
  (check-exn #rx"use render-picture" (lambda () (convert-syntax-error (make-image 1 2))))
  (check-exn #rx"use inline-image-picture" (lambda () (convert-syntax-error (inline-image-bitmap 1))))
  (check-true (> (length (gone-names (read-table) 'rally/draw)) 5)))
