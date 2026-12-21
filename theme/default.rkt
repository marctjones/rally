#lang racket/base
;; Rally's default theme, light and dark (layer 5; design §6 and §10). The colours follow the Fluent
;; design language's neutral and accent ramps as Avalonia's Fluent theme (MIT licence, Copyright
;; (c) .NET Foundation and Contributors) publishes them, flattened to opaque colours on the window
;; ground; the control themes below are Rally's own rules.
;;
;;   light-theme  dark-theme   (theme values: colours, fonts, metrics and one control theme per class)
;;
;; A theme requires no host and no control module: it names control classes and parts by symbol.
(require racket/draw "../theme.rkt" "../style.rkt")
(provide light-theme dark-theme default-control-themes)

;; One control theme per class, in the order the rules apply (the last match wins).
(define default-control-themes
  (hasheq
   'label
   (list (rule* 'foreground 'text)
         (rule* #:class 'secondary 'foreground 'text-2)
         (rule* #:class 'heading 'font 'bold)
         (rule* #:states '(disabled) 'foreground 'text-disabled))
   'button
   (list (rule* 'background 'control 'border 'stroke 'foreground 'text 'radius 'radius-md)
         (rule* #:states '(hover) 'background 'control-hover)
         (rule* #:states '(pressed) 'background 'control-pressed 'foreground 'text-2)
         (rule* #:class 'accent 'background 'accent 'border 'accent 'foreground 'on-accent)
         (rule* #:class 'accent #:states '(hover) 'background 'accent-hover 'border 'accent-hover)
         (rule* #:class 'accent #:states '(pressed) 'background 'accent-pressed 'border 'accent-pressed)
         (rule* #:states '(disabled) 'background 'control-disabled 'border 'stroke 'foreground 'text-disabled))
   'checkbox
   (list (rule* 'foreground 'text)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'box 'background 'control 'border 'stroke-strong 'foreground 'on-accent
                'radius 'radius-sm 'focus 'accent)
         (rule* #:part 'box #:states '(hover) 'background 'control-hover)
         (rule* #:part 'box #:states '(pressed) 'background 'control-pressed)
         (rule* #:part 'box #:states '(checked) 'background 'accent 'border 'accent)
         (rule* #:part 'box #:states '(checked hover) 'background 'accent-hover 'border 'accent-hover)
         (rule* #:part 'box #:states '(checked pressed) 'background 'accent-pressed 'border 'accent-pressed)
         (rule* #:part 'box #:states '(disabled) 'background 'control-disabled 'border 'stroke)
         (rule* #:part 'box #:states '(checked disabled) 'background 'text-disabled 'border 'text-disabled))
   'text-input
   (list (rule* 'background 'surface 'border 'stroke 'foreground 'text 'radius 'radius-sm)
         (rule* #:states '(hover) 'border 'stroke-strong)
         (rule* #:states '(focused) 'border 'stroke)
         (rule* #:states '(disabled) 'background 'control-disabled 'foreground 'text-disabled)
         (rule* #:part 'selection 'background 'selection)
         (rule* #:part 'placeholder 'foreground 'text-2))
   'chooser
   (list (rule* 'background 'control 'border 'stroke 'foreground 'text 'radius 'radius-sm)
         (rule* #:states '(hover) 'background 'control-hover)
         (rule* #:states '(pressed) 'background 'control-pressed)
         (rule* #:states '(disabled) 'background 'control-disabled 'foreground 'text-disabled))
   'choice-menu
   (list (rule* 'background 'surface 'border 'stroke 'foreground 'text 'radius 'radius-md)
         (rule* #:part 'highlight 'background 'accent 'foreground 'on-accent))
   'scroll-view
   (list (rule* 'border 'stroke-strong))
   'list-view
   (list (rule* 'background 'surface 'border 'stroke 'foreground 'text)
         (rule* #:states '(disabled) 'foreground 'text-disabled)
         (rule* #:part 'selected-row 'background 'line-highlight 'foreground 'text)
         (rule* #:part 'selected-row #:states '(focused) 'background 'accent 'foreground 'on-accent))))

(define font (make-font #:size 13 #:family 'system))

(define light-theme
  (make-theme
   #:font font
   #:controls default-control-themes
   #:colors (hasheq 'window "#F3F3F3" 'surface "#FFFFFF"
                    'control "#FBFBFB" 'control-hover "#F6F6F6" 'control-pressed "#F5F5F5" 'control-disabled "#F5F5F5"
                    'text "#1B1B1B" 'text-2 "#5D5D5D" 'text-disabled "#A0A0A0"
                    'stroke "#E5E5E5" 'stroke-strong "#8A8A8A" 'line-highlight "#EDEDED" 'selection "#CCE4F7"
                    'accent "#005FB8" 'accent-hover "#1A6FBF" 'accent-pressed "#3381C7" 'on-accent "#FFFFFF"
                    'success "#0F7B0F" 'error "#C42B1C")))

(define dark-theme
  (make-theme
   #:font font
   #:controls default-control-themes
   #:colors (hasheq 'window "#202020" 'surface "#2B2B2B"
                    'control "#2D2D2D" 'control-hover "#323232" 'control-pressed "#272727" 'control-disabled "#2A2A2A"
                    'text "#FFFFFF" 'text-2 "#C5C5C5" 'text-disabled "#787878"
                    'stroke "#3A3A3A" 'stroke-strong "#9A9A9A" 'line-highlight "#2F2F2F" 'selection "#1F4A6E"
                    'accent "#60CDFF" 'accent-hover "#5AB9E6" 'accent-pressed "#52A6CF" 'on-accent "#000000"
                    'success "#6CCB5F" 'error "#FF99A4")))
