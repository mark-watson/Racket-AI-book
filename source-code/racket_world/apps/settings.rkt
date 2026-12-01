#lang racket/base
;; apps/settings: a front end to the theme's table. Whatever it does can be
;; done with a call at the REPL, which its tooltips give.

(require "common.rkt" "../core/loader.rkt" "../core/theme.rkt"
         "../desktop-ui/actions.rkt" "../core/windows.rkt")
(provide settings save-style-as!)

(define accents '(#x7aa2f7 #x9ece6a #xff9e64 #xbb9af7 #x7dcfff #xf7768e #xe0af68 #x73daca #x3584e4))

(define (settings-icon x y s flags)
  (ui-icon-grid (x y s)
    (for ([i 8])
      (define a (* i (/ pi 4)))
      (draw-line (+ 12 (* 6 (cos a))) (+ 12 (* 6 (sin a)))
                 (+ 12 (* 10 (cos a))) (+ 12 (* 10 (sin a))) (icon-ink flags 'text-dim) 3.6))
    (fill-circle 12 12 7.5 (icon-ink flags 'text-dim))
    (fill-circle 12 12 3.2 (icon-ink flags 'bg-1))))

;; Writes the changes made to the chosen style as a style of its own, a file
;; in ~/racket_world.d/styles, and chooses it.
(define (save-style-as! name title)
  (define file (build-path (world-home) "styles" (format "~a.rkt" name)))
  (define plist (style-changes))
  (define dir (build-path (world-home) "styles"))
  (unless (directory-exists? dir) (make-dirs dir))
  (call-with-output-file file #:exists 'truncate
    (lambda (o)
      (fprintf o ";; Saved by Settings.\n(define-style ~s ~s\n  'parent '~s" name title (current-style))
      (let loop ([p plist])
        (unless (null? p)
          (define v (cadr p))
          (fprintf o "\n  '~s ~s" (car p) (if (symbol? v) `(quote ,v) v))
          (loop (cddr p))))
      (fprintf o ")\n")))
  (load-app-file! file)
  (set-style! name)
  file)
(define (make-dirs d) (let-values ([(up n x) (split-path d)])
                        (unless (directory-exists? up) (make-dirs up))
                        (make-directory d)))

;; A picture of a style: a small window drawn by its own parts.
(define (draw-miniature style x y w h)
  (with-style style
    (lambda ()
      (with-clip (x y w h 6)
        ((wallpaper-proc (theme 'wallpaper)) x y w h (theme 'desktop-top) (theme 'desktop-bottom))
        (define win (sample-window))
        (when win
          (define k 0.62)
          (with-translation (x y)
            (with-scale (k)
              (define fw (round (/ (- w 22) k)))
              (define fh (round (/ (- h 20) k)))
              (define fx (/ 11 k))
              (define fy (/ 9 k))
              (with-sample-size win fw fh
                (lambda ()
                  ((theme-part 'frame-under) win fx fy fw fh #t #f #f)
                  (define-values (l t r b) ((theme-part 'frame-insets) win))
                  (define rad ((theme-part 'frame-radius) win))
                  (with-clip (fx fy fw fh rad)
                    (with-clip ((+ fx l) (+ fy t) (- fw l r) (- fh t b))
                      (fill-box (+ fx l) (+ fy t) (- fw l r) (- fh t b) 'window-bg)
                      (draw-text (+ fx l 10) (+ fy t 8) "(define x 42)" 'text 'mono)
                      (draw-text (+ fx l 10) (+ fy t 26) "x" 'accent 'mono)))
                  ((theme-part 'frame-over) win fx fy fw fh #t #f #f))))))))))
;; The parts need a window to ask: the Settings window itself, its box and
;; title lent for the moment.
(define (sample-window) (current-window))
(define (with-sample-size win w h thunk)
  (call-with-window-box win w h thunk))

(define pages '(("Style" . style) ("Colors" . colors) ("Fonts and sizes" . fonts)
                ("Behavior" . feel) ("Your files" . files)))

(define-app (settings [page 'style]) "Settings" 'icon settings-icon
  (or (let ([w (find-window 'settings)])
        (and w (begin (window-set! w 'page page) (focus-window! w) w)))
      (let ([ui (make-ui)])
        (apply open-window "Settings" 'size '(760 . 520) 'min-size '(520 . 320)
          'page page 'new-name ""
          'draw (lambda (win w h) (settings-draw ui win w h))
          (ui-handlers ui)))))

(define (settings-draw ui win w h)
  (ui-begin! ui)
  (define nav 160)
  (fill-box 0 0 nav h (mix 'bg-1 'bg-0 0.5))
  (ui-nav ui 'nav 8 10 (- nav 16) pages (window-ref win 'page)
          (lambda (v) (window-set! win 'page v) (ui-scroll-to! ui 'body 0)))
  (define x (+ nav 20))
  (define iw (- w nav 40))
  (ui-scroll ui 'body nav 0 (- w nav) h
    (lambda (top)
      (+ 16
         (case (window-ref win 'page)
           [(style) (style-page ui win x (+ top 16) iw)]
           [(colors) (colors-page ui win x (+ top 16) iw)]
           [(fonts) (fonts-page ui win x (+ top 16) iw)]
           [(feel) (feel-page ui win x (+ top 16) iw)]
           [else (files-page ui win x (+ top 16) iw)]))))
  (ui-end! ui w h))

(define (style-page ui win x y w)
  (draw-text x y "Style" 'text 'heading)
  (define y0 (+ y 30))
  (define cols (max 1 (quotient (round->int (+ w 12)) 176)))
  (define cw (/ (- w (* 12 (sub1 cols))) cols))
  (define ch 140)
  (define bottom
    (for/fold ([b y0]) ([s (styles)] [i (in-naturals)])
      (define cx (+ x (* (remainder i cols) (+ cw 12))))
      (define cy (+ y0 (* (quotient i cols) (+ ch 12))))
      (define on? (eq? s (current-style)))
      (define id (list 'style s))
      (draw-miniature s cx cy cw (- ch 26))
      (stroke-box cx cy cw (- ch 26) (cond [on? (theme 'accent)] [(ui-hover? ui id) (theme 'text-dim)] [else (alpha 'text 0.15)])
                  (if on? 2.5 1) 6)
      (text-draw-centered cx (+ cy (- ch 25)) cw 22 (style-title s) (if on? 'accent 'text)
                          (if on? 'ui-bold 'ui))
      (ui-region! ui id cx cy cw ch 'press (lambda () (set-style! s))
                  'tip (format "(set-style! '~a)" s))
      (+ cy ch 12)))
  (define rows
    (list
     (list "Forget my changes to this style" "Back to how the style came" 90
           (lambda (x y w h) (ui-button ui 'forget x y w h "Reset" (lambda () (reset-style!))
                                        'disabled (null? (style-changes)))))
     (list "Save as a new style" "A file in ~/racket_world.d/styles" 260
           (lambda (x y w h)
             (ui-text-field ui 'new-name x y 160 h (window-ref win 'new-name)
                            (lambda (s) (window-set! win 'new-name s)) 'placeholder "Name")
             (ui-button ui 'save (+ x 168) y 92 h "Save"
                        (lambda ()
                          (define title (window-ref win 'new-name))
                          (define name (string->symbol
                                        (regexp-replace* #rx"[^a-z0-9]+" (string-downcase title) "-")))
                          (save-style-as! name title)
                          (window-set! win 'new-name "")
                          (notify (format "Saved the style ~a" title) 'green))
                        'disabled (string=? "" (window-ref win 'new-name)))))))
  (ui-rows ui 'style-rows x (+ bottom 4) w rows))

(define (colors-page ui win x y w)
  (draw-text x y "Palette" 'text 'heading)
  (define y0 (+ y 30))
  (define cols (max 1 (quotient (round->int (+ w 10)) 130)))
  (define cw (/ (- w (* 10 (sub1 cols))) cols))
  (define ch 62)
  (define bottom
    (for/fold ([b y0]) ([p (palettes)] [i (in-naturals)])
      (define cx (+ x (* (remainder i cols) (+ cw 10))))
      (define cy (+ y0 (* (quotient i cols) (+ ch 10))))
      (define on? (eq? p (theme 'palette)))
      (define id (list 'palette p))
      (define colors (palette-colors p))
      (define (c k) (plist-ref colors k (if (null? colors) (tokyo k) #x808080)))
      (fill-box cx cy cw ch (c 'bg-1) 7)
      (for ([k '(accent red yellow green cyan accent-2)] [j (in-naturals)])
        (fill-circle (+ cx 16 (* j 17)) (+ cy 18) 6 (c k)))
      (draw-text (+ cx 10) (+ cy 34) (text-fit (palette-title p) (- cw 20) 'ui) (c 'text) 'ui)
      (stroke-box cx cy cw ch (cond [on? (theme 'accent)] [(ui-hover? ui id) (theme 'text-dim)] [else (alpha 'text 0.15)])
                  (if on? 2.5 1) 7)
      (ui-region! ui id cx cy cw ch 'press (lambda () (set-theme! 'palette p))
                  'tip (format "(set-theme! 'palette '~a)" p))
      (+ cy ch 10)))
  (draw-text x (+ bottom 8) "Accent" 'text 'heading)
  (ui-swatches ui 'accent x (+ bottom 38) accents (theme 'accent) set-accent!)
  (ui-button ui 'accent-reset (+ x (* 32 (length accents)) 12) (+ bottom 36) 110
             (ui-control-height) "Palette's own"
             (lambda () (reset-style! 'accent)) 'tip "(reset-style! 'accent)")
  (ui-rows ui 'paper x (+ bottom 84) w
    (list (ui-choice-row ui 'wallpaper "Wallpaper"
                         (for/list ([p (wallpapers)]) (cons (wallpaper-title p) p))
                         (theme 'wallpaper) (lambda (v) (set-theme! 'wallpaper v))))))
(define (tokyo k)
  (case k [(bg-1) #x1a1b26] [(accent) #x7aa2f7] [(red) #xf7768e] [(yellow) #xe0af68] [(green) #x9ece6a]
    [(cyan) #x7dcfff] [(accent-2) #xbb9af7] [else #xc0caf5]))

(define (size-row ui key title lo hi)
  (list title (format "'~a" key) 260
        (lambda (x y w h)
          (ui-slider ui key x (+ y (/ (- h (ui-slider-height)) 2)) (- w 40) (theme key) lo hi
                     (lambda (v) (set-theme! key v)))
          (text-draw-right (+ x w -40) (+ y (/ (- h (font-line-height 'ui)) 2)) 36
                           (format "~a" (theme key)) 'text-dim 'ui))))
(define (font-row ui key title faces)
  (ui-choice-row ui key title (for/list ([f faces]) (cons f f)) (theme key)
                 (lambda (v) (set-theme! key v))))

(define (fonts-page ui win x y w)
  (define y1
    (ui-rows ui 'fonts x y w
      (list (font-row ui 'ui-font "Typeface"
                      '("sans-serif" "serif" "Helvetica" "Helvetica Neue" "Avenir Next" "Lucida Grande"
                        "Georgia" "Verdana" "Menlo" "monospace"))
            (size-row ui 'ui-font-size "Text size" 9 28)
            (font-row ui 'mono-font "Code typeface"
                      '("monospace" "Menlo" "Monaco" "Courier New" "SF Mono" "JetBrains Mono" "Fira Code" "PT Mono"))
            (size-row ui 'mono-font-size "Code size" 9 28))
      'title "Fonts"))
  (ui-rows ui 'sizes x (+ y1 18) w
    (list (size-row ui 'corner-radius "Corner radius" 0 20)
          (size-row ui 'title-height "Title bar" 22 44)
          (size-row ui 'shadow "Window shadow" 0 32)
          (size-row ui 'topbar-height "Top bar" 0 40)
          (size-row ui 'taskbar-height "Taskbar" 28 56))
    'title "Sizes"))

(define (feel-page ui win x y w)
  (define (choice key title . vs)
    (ui-choice-row ui key title (for/list ([v vs]) (cons (string-titlecase (symbol->string v)) v))
                   (theme key) (lambda (v) (set-theme! key v)) 'subtitle (format "'~a" key)))
  (ui-rows ui 'feel x y w
    (list (choice 'title-double-click "A double click on the title" 'maximize 'shade 'none)
          (choice 'title-wheel "The wheel on the title" 'none 'shade)
          (choice 'drag-feedback "While a window is dragged" 'live 'outline)
          (choice 'scrollbar-show "Scroll bars" 'always 'hover)
          (choice 'scrollbar-side "Scroll bars' side" 'right 'left)
          (ui-switch-row ui 'raise "A click in a window raises it" (theme 'raise-on-click)
                         (lambda (v) (set-theme! 'raise-on-click v))))
    'title "How it feels"))

(define (files-page ui win x y w)
  (define files (loaded-files))
  (define y1
    (ui-paragraph ui x y w
      (string-append "One file is one app: drop it into " (path->string (build-path (world-home) "apps"))
                     " and it is in the launcher within a second. Change it and it reloads; remove it and it is gone.")))
  (define y2 (+ 12 (ui-toolbar ui 'tools x (+ y1 8) w
                    (list (list 'open "Open the folder"
                                (lambda () (open-folder! (build-path (world-home) "apps"))) 'primary)
                          (list 'reload "Reload all" (lambda () (notify (format "Reloaded ~a files" (reload!)))))))))
  (if (null? files)
      (begin (draw-text x (+ y2 8) "No files yet." 'text-faint 'ui) (+ y2 40))
      (ui-rows ui 'files x y2 w
        (for/list ([l files])
          (define-values (dir name d?) (split-path (loaded-path l)))
          (define e (loaded-error l))
          (list (path->string name)
                (cond [e (car (string-split (if (exn? e) (exn-message e) (format "~a" e)) "\n"))]
                      [(pair? (loaded-apps l))
                       (string-append "apps: " (string-join (map symbol->string (loaded-apps l)) ", "))]
                      [else (path->string dir)])
                90
                (lambda (x y w h)
                  (if (or e (null? (loaded-apps l)))
                      (ui-button ui (list 'load (loaded-path l)) x y w h "Reload"
                                 (lambda () (load-app-file! (loaded-path l))))
                      (ui-button ui (list 'run (loaded-path l)) x y w h "Open"
                                 (lambda () (app-launch! (car (loaded-apps l)))))))))
        'title "Loaded")))
