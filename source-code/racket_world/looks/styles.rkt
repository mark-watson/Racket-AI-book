#lang racket/base
;; looks/styles: how a window's frame is drawn. A style is settings, and six
;; of them are the frame's parts: frame-insets, frame-radius, frame-regions,
;; frame-under, frame-over. A part may be a procedure or the name of one of
;; the world's, which a REPL may redefine.
;;
;; After Schevana's styles of the same names (MIT, (c) 2026 Pavel Uvarov).

(require racket/list
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt"
         "../core/apps.rkt")
(provide (all-defined-out))

;; ------------------------------------------------------------------- shared

(define (focus-color f? a b) (if f? a b))

;; ×, −, □ (or two overlapping squares, to restore) in a box of side 2a.
(define (frame-glyph win kind cx cy a ink [lw 1.5])
  (case kind
    [(close)
     (draw-line (- cx a) (- cy a) (+ cx a) (+ cy a) ink lw)
     (draw-line (- cx a) (+ cy a) (+ cx a) (- cy a) ink lw)]
    [(minimize) (draw-line (- cx a) cy (+ cx a) cy ink lw)]
    [(maximize)
     (cond
       [(maximized? win)
        (stroke-box (- cx a) (- cy a -2) (- (* 2 a) 2) (- (* 2 a) 2) ink lw)
        (draw-polyline (list (cons (- cx a -2.5) (- cy a)) (cons (+ cx a) (- cy a))
                             (cons (+ cx a) (+ cy a -2.5)))
                       ink lw)]
       [else (stroke-box (- cx a) (- cy a) (* 2 a) (* 2 a) ink lw)])]))

(define (border win x y w h focused? [r 0])
  (stroke-box x y w h (if focused? 'window-border-focus 'window-border) 1 r))

(define (title-y y h f) (+ y (/ (- h (font-line-height f)) 2)))

;; ---------------------------------------------------------------------- Mac

(define (mac-radius win) (if (maximized? win) 0 (theme 'corner-radius)))
(define (mac-regions win)
  (define cy (/ (title-height) 2))
  (for/list ([k '(close minimize maximize)] [cx '(18 38 58)])
    (list k (- cx 9) (- cy 9) 18 18)))
(define (mac-draw-under win x y w h focused? hover pressed)
  (define th (title-height))
  (define r (mac-radius win))
  (define glyphs? (memq hover '(close minimize maximize)))
  (window-shadow win x y w h r focused?)
  (fill-box x y w h (window-bg win) r)
  (with-clip (x y w h r)
    (fill-gradient x y w th
                   (if focused? (mix 'title-bg-focus 'text 0.04) 'title-bg)
                   (if focused? 'title-bg-focus 'title-bg))
    (fill-box x (+ y th -1) w 1 (alpha 0 0.35)))
  (for ([cx '(18 38 58)] [c '(button-close button-min button-max)]
        [k '(close minimize maximize)])
    (define cy (+ y (/ th 2)))
    (fill-circle (+ x cx) cy 6
                 (cond [(eq? pressed k) (mix c 0 0.25)]
                       [(or focused? glyphs?) c]
                       [else 'button-idle]))
    (when glyphs?
      (define ink (mix c 0 0.6))
      (case k
        [(close) (frame-glyph win k (+ x cx) cy 2.5 ink)]
        [(minimize) (frame-glyph win k (+ x cx) cy 3 ink)]
        [else (draw-line (+ x cx -3) cy (+ x cx 3) cy ink 1.5)
              (draw-line (+ x cx) (- cy 3) (+ x cx) (+ cy 3) ink 1.5)])))
  (define icon (window-app win))
  (define t (text-fit (window-title win) (max 0 (- w 170)) 'title))
  (define tw (+ 20 (text-width t 'title)))
  (define tx (+ x 70 (/ (- w 140 tw) 2)))
  (with-opacity ((if focused? 1.0 0.55))
    (draw-window-icon win tx (+ y (/ (- th 15) 2)) 15))
  (draw-text (+ tx 20) (title-y y th 'title) t
             (if focused? 'title-text 'title-text-dim) 'title))
(define (mac-draw-over win x y w h focused? hover pressed)
  (border win x y w h focused? (mac-radius win))
  (unless (or (maximized? win) (shaded? win))
    (for ([d '(7 11)])
      (draw-line (- (+ x w) d) (- (+ y h) 3) (- (+ x w) 3) (- (+ y h) d)
                 (alpha 'text 0.2) 1))))

(define-style mac "Mac"
  'frame-radius 'mac-radius 'frame-regions 'mac-regions
  'frame-under 'mac-draw-under 'frame-over 'mac-draw-over)

;; ------------------------------------------------------------------ Windows

(define (windows-radius win) (if (maximized? win) 0 (min 8 (theme 'corner-radius))))
(define (windows-regions win)
  (define w (window-w win))
  (define th (title-height))
  (for/list ([k '(close maximize minimize)] [i '(1 2 3)])
    (list k (- w (* 46 i)) 0 46 th)))
(define (windows-draw-under win x y w h focused? hover pressed)
  (define th (title-height))
  (define r (windows-radius win))
  (window-shadow win x y w h r focused?)
  (fill-box x y w h (window-bg win) r)
  (with-clip (x y w h r)
    (fill-box x y w th (if focused? 'title-bg-focus 'title-bg))
    (draw-window-icon win (+ x 10) (+ y (/ (- th 16) 2)) 16)
    (draw-text (+ x 34) (title-y y th 'ui)
               (text-fit (window-title win) (max 0 (- w 34 150)) 'ui)
               (if focused? 'title-text 'title-text-dim) 'ui)
    (for ([b (in-list (windows-regions win))])
      (define k (car b))
      (define down? (eq? pressed k))
      (define hot? (or down? (eq? hover k)))
      (when hot?
        (fill-box (+ x (cadr b)) y 46 th
                  (if (eq? k 'close)
                      (if down? #xf1707a #xe81123)
                      (alpha 'text (if down? 0.16 0.09)))))
      (frame-glyph win k (+ x (cadr b) 23) (+ y (/ th 2)) 5
                   (cond [(and hot? (eq? k 'close)) #xffffff]
                         [focused? 'title-text]
                         [else 'title-text-dim])
                   1))))
(define (windows-draw-over win x y w h focused? hover pressed)
  (border win x y w h focused? (windows-radius win)))

(define-style windows "Windows"
  'frame-radius 'windows-radius 'frame-regions 'windows-regions
  'frame-under 'windows-draw-under 'frame-over 'windows-draw-over)

;; -------------------------------------------------------------------- Spine
;; A window as a book: the title runs up the spine at its left, in the app's
;; color.

(define (spine-width) (- (title-height) 2))
(define (spine-cell) (round->int (* (spine-width) 5/7)))
(define (spine-radius win) (if (maximized? win) 0 (min 10 (theme 'corner-radius))))
(define (spine-insets win) (values (spine-width) 0 0 0))
(define (spine-regions win)
  (define s (spine-width))
  (define c (spine-cell))
  (list (list 'close 2 4 s c) (list 'minimize 2 (+ 4 c) s c)
        (list 'maximize 2 (+ 4 c c) s c)))
(define (spine-rules x y s ink)
  (fill-box x y (- s 1) 1 ink)
  (fill-box x (+ y 3) (- s 1) 1 ink))
(define (spine-draw-under win x y w h focused? hover pressed)
  (define s (spine-width))
  (define c (spine-cell))
  (define r (spine-radius win))
  (define cx (+ x (/ s 2)))
  (define app (app-color (window-app win)))
  (define band (if focused? app (mix 'title-bg app 0.24)))
  (define ink (if focused? (color-readable-on app) (mix band 'title-text 0.5)))
  (define head (+ y 7 (* 3 c)))
  (define tail (+ y h -11 (- c)))
  (window-shadow win x y w h r focused?)
  (fill-box x y w h (window-bg win) r)
  (with-clip (x y w h r)
    (fill-box x y s h band)
    (fill-box (+ x s -1) y 1 h (alpha 0 0.18))
    (for ([b (in-list (spine-regions win))])
      (define k (car b))
      (define hot? (or (eq? hover k) (eq? pressed k)))
      (define cy (+ y (caddr b) (/ c 2)))
      (when hot?
        (fill-circle cx cy 9 (if (eq? k 'close) 'button-close (alpha ink 0.16))))
      (frame-glyph win k cx cy 4
                   (cond [(and hot? (eq? k 'close)) (color-readable-on 'button-close)]
                         [hot? ink]
                         [else (alpha ink (if focused? 0.7 0.55))])
                   1.2))
    (define foot? (> (- tail head) 80))
    (define end (if foot? tail (+ y h -4)))
    (when foot?
      (spine-rules x tail s (alpha ink 0.35))
      (text-draw-centered x (+ tail 6) s c "λ" ink 'title))
    (spine-rules x head s (alpha ink 0.35))
    (define t (text-fit (window-title win) (max 0 (- end head 12)) 'title))
    (unless (string=? t "…")
      (draw-text-up (+ x (/ (- s (font-line-height 'title)) 2))
                    (/ (+ head 4 end (text-width t 'title)) 2)
                    t ink 'title))))
(define (spine-draw-over win x y w h focused? hover pressed)
  (stroke-box x y w h
              (if focused?
                  (mix (app-color (window-app win)) 'window-border-focus 0.5)
                  'window-border)
              1 (spine-radius win)))

(define-style spine "Spine"
  'title-double-click 'maximize
  'frame-insets 'spine-insets 'frame-radius 'spine-radius
  'frame-regions 'spine-regions
  'frame-under 'spine-draw-under 'frame-over 'spine-draw-over)

;; --------------------------------------------------------------------- Slab
;; A card that stands on a slab of color; the one with the focus stands higher.

(define slab-line 2)
(define slab-lift 8)
(define (slab-room win) (if (maximized? win) 0 slab-lift))
(define (slab-insets win)
  (define t (if (maximized? win) 0 slab-line))
  (define r (slab-room win))
  (values t (title-height) (+ t r) (+ t r)))
(define (slab-regions win)
  (define x0 (- (window-w win) (slab-room win) 6))
  (for/list ([k '(close maximize minimize)] [i '(1 2 3)])
    (list k (- x0 (* 23 i)) 3 22 (- (title-height) 6))))
(define (slab-under x y w h o c)
  (fill-box (+ x w) (+ y o) o h c)
  (fill-box (+ x o) (+ y h) (- w o) o c))
(define (slab-draw-under win x y w h focused? hover pressed)
  (define t slab-line)
  (define max? (maximized? win))
  (define cw (- w (slab-room win)))
  (define ch (- h (slab-room win)))
  (define ink (if focused? 'text 'text-faint))
  (define under (if focused? 'accent ink))
  (define o (cond [(eq? pressed 'move) slab-lift] [focused? 6] [else 2]))
  (define th (title-height))
  (unless max? (slab-under x y cw ch o under))
  (fill-box x y cw ch ink)
  (fill-box (+ x t) (+ y t) (- cw t t) (- th t t) (if focused? 'title-bg-focus 'title-bg))
  (draw-text (+ x 12) (title-y y th 'title)
             (text-fit (window-title win) (max 0 (- cw 110)) 'title)
             (if focused? 'title-text 'title-text-dim) 'title)
  (for ([b (in-list (slab-regions win))])
    (define k (car b))
    (define hot? (eq? hover k))
    (define down? (eq? pressed k))
    (define s 17)
    (define kx (+ x (cadr b) (if down? t 0)))
    (define ky (+ y (/ (- th s 2) 2) (if down? t 0)))
    (define face (cond [(not hot?) (window-bg win)]
                       [(eq? k 'close) 'button-close]
                       [(eq? k 'minimize) 'button-min]
                       [else 'button-max]))
    (unless down? (slab-under kx ky s s t under))
    (fill-box kx ky s s ink)
    (fill-box (+ kx 1.5) (+ ky 1.5) (- s 3) (- s 3) face)
    (frame-glyph win k (+ kx (/ s 2)) (+ ky (/ s 2)) 3.5
                 (if hot? (color-readable-on face) ink) 1.5)))

(define (slab-radius win) 0)
(define-style slab "Slab"
  'corner-radius 0 'shadow 0
  'frame-insets 'slab-insets 'frame-regions 'slab-regions
  'frame-radius 'slab-radius
  'frame-under 'slab-draw-under)

;; ------------------------------------------------------------------- Lambda
;; The title is a tab with a λ's slant, standing on the window's top edge.

(define lambda-slant 0.55)
(define (lambda-tab-height) (- (title-height) 2))
(define (lambda-insets win)
  (define e (if (maximized? win) 0 1))
  (values e (title-height) e e))
(define (lambda-tab win)               ; (values title where-it-starts buttons-start)
  (define room (- (window-w win) 34 14 72 (* 2 lambda-slant (lambda-tab-height))))
  (define t (text-fit (window-title win) (max 0 room) 'title))
  (values t 34 (round (+ 34 (text-width t 'title) 14))))
(define (lambda-regions win)
  (define-values (t tx bx) (lambda-tab win))
  (for/list ([k '(minimize maximize close)] [i (in-naturals)])
    (list k (+ bx (* i 24)) 0 24 (lambda-tab-height))))
(define (lambda-mark x y s c)
  (define hx (+ x (* 0.22 s)))
  (define mx (+ hx (* lambda-slant s 0.45)))
  (draw-polyline (list (cons x y) (cons hx y) (cons (+ hx (* lambda-slant s)) (+ y s)))
                 c (* 0.17 s))
  (draw-line mx (+ y (* 0.45 s)) (- mx (* 0.33 s)) (+ y s) c (* 0.17 s)))
(define (lambda-draw-under win x y w h focused? hover pressed)
  (define th (lambda-tab-height))
  (define-values (t tx bx) (lambda-tab win))
  (define end (+ x bx 72))
  (define tab (if focused? 'accent 'window-border))
  (define ink (if focused? 'accent-ink (mix 'title-text-dim 'title-text 0.3)))
  (window-shadow win x (+ y th) w (- h th) 0 focused?)
  (when (maximized? win) (fill-box x y w th 'title-bg))
  (fill-box x (+ y th) w (- h th) (window-bg win))
  (fill-box x (+ y th) w 2 tab)
  (stroke-box x (+ y th) w (- h th) tab)
  (with-clip (x y w h)
    (fill-polygon (list (cons x y) (cons end y)
                        (cons (+ end (* lambda-slant th)) (+ y th)) (cons x (+ y th)))
                  tab)
    (lambda-mark (+ x 12) (+ y (/ (- th 13) 2)) 13 ink)
    (draw-text (+ x tx) (title-y y th 'title) t ink 'title)
    (for ([b (in-list (lambda-regions win))])
      (define k (car b))
      (define hot? (or (eq? hover k) (eq? pressed k)))
      (define cx (+ x (cadr b) 12))
      (define cy (+ y (/ th 2)))
      (when hot?
        (fill-circle cx cy 9 (if (eq? k 'close) 'button-close (alpha ink 0.18))))
      (frame-glyph win k cx cy 4
                   (if (and hot? (eq? k 'close)) (color-readable-on 'button-close) ink)
                   1.5))))
(define-style lambda "Lambda"
  'corner-radius 0 'title-wheel 'shade
  'frame-insets 'lambda-insets 'frame-regions 'lambda-regions
  'frame-radius 'slab-radius 'frame-under 'lambda-draw-under)

;; --------------------------------------------------------------------- Halo
;; The title and the buttons are pills astride the window's top edge, and the
;; window with the focus glows.

(define (halo-pill) (* 2 (ceil->int (/ (max 20 (+ (font-line-height 'ui) 6)) 2))))
(define (halo-top) (max (title-height) (+ (halo-pill) 4)))
(define (halo-edge win) (if (maximized? win) 0 (quotient (halo-pill) 2)))
(define (halo-insets win) (values 0 (halo-top) 0 0))
(define (halo-radius win)
  (if (maximized? win) 0 (min (theme 'corner-radius) 14)))
(define (halo-regions win)
  (define ph (halo-pill))
  (for/list ([k '(minimize maximize close)] [i (in-naturals)])
    (list k (+ (- (window-w win) 18 (* 3 ph)) (* i ph)) 0 ph ph)))
(define (halo-ink x y w h focused? a)
  (linear-gradient x y (+ x w) (+ y h)
                   (alpha (if focused? 'accent 'window-border) a)
                   (alpha (if focused? 'accent-2 'window-border) a)))
(define (halo-draw-under win x y w h focused? hover pressed)
  (define e (halo-edge win))
  (define r (halo-radius win))
  (window-shadow win x (+ y e) w (- h e) r focused?)
  (when (and focused? (not (maximized? win)))
    (for ([d '(1 2 3 4 5)])
      (fill-box (- x d) (- (+ y e) d) (+ w d d) (+ (- h e) d d)
                (halo-ink x y w h #t 0.06) (+ r d))))
  (fill-box x (+ y e) w (- h e) (window-bg win) r))
(define (halo-draw-over win x y w h focused? hover pressed)
  (define ph (halo-pill))
  (define e (halo-edge win))
  (define edge (if focused? (mix 'accent 'accent-2 0.4) 'window-border))
  (define t (text-fit (window-title win) (max 10 (- w 36 (* 3 ph) 50)) 'ui))
  (define tw (+ (text-width t 'ui) ph))
  (unless (maximized? win)
    (stroke-box x (+ y e) w (- h e) edge 1.5 (halo-radius win)))
  (for ([p (list (list (+ x 18) tw) (list (+ x (- w 18 (* 3 ph))) (* 3 ph)))])
    (fill-box (car p) y (cadr p) ph (window-bg win) (/ ph 2))
    (stroke-box (car p) y (cadr p) ph edge 1.5 (/ ph 2)))
  (text-draw-centered (+ x 18) y tw ph t
                      (if focused? 'title-text 'title-text-dim) 'ui)
  (define bloom? (memq hover '(close minimize maximize)))
  (for ([b (in-list (halo-regions win))])
    (define k (car b))
    (define cx (+ x (cadr b) (/ ph 2)))
    (define cy (+ y (/ ph 2)))
    (cond
      [(not bloom?) (fill-circle cx cy 2 (if focused? 'text-dim 'text-faint))]
      [else
       (define hot? (eq? hover k))
       (when hot?
         (fill-circle cx cy (- (/ ph 2) 3)
                      (if (eq? k 'close) 'button-close (alpha 'text 0.14))))
       (frame-glyph win k cx cy 3.5
                    (if (and hot? (eq? k 'close))
                        (color-readable-on 'button-close)
                        (if hot? 'title-text 'text-dim))
                    1.25)])))
(define-style halo "Halo"
  'scrollbar-show 'hover
  'frame-insets 'halo-insets 'frame-radius 'halo-radius
  'frame-regions 'halo-regions
  'frame-under 'halo-draw-under 'frame-over 'halo-draw-over)

;; ------------------------------------------------------------------- Adwaita

(define (adwaita-radius win) (if (maximized? win) 0 13))
(define (adwaita-height) (max 40 (title-height)))
(define (adwaita-insets win) (values 0 (adwaita-height) 0 0))
(define (adwaita-regions win)
  (list (list 'close (- (window-w win) 34) (/ (- (adwaita-height) 24) 2) 24 24)))
(define (adwaita-draw-under win x y w h focused? hover pressed)
  (define th (adwaita-height))
  (define r (adwaita-radius win))
  (window-shadow win x y w h r focused?)
  (fill-box x y w h (window-bg win) r)
  (with-clip (x y w h r)
    (fill-box x y w th (if focused? 'title-bg-focus 'title-bg))
    (text-draw-centered (+ x 40) y (- w 80) th
                        (text-fit (window-title win) (max 0 (- w 90)) 'title)
                        (if focused? 'title-text 'title-text-dim) 'title)
    (define hot? (eq? hover 'close))
    (define cx (+ x w -22))
    (define cy (+ y (/ th 2)))
    (fill-circle cx cy 12 (alpha 'text (cond [(eq? pressed 'close) 0.25]
                                             [hot? 0.16] [else 0.09])))
    (frame-glyph win 'close cx cy 4 (if focused? 'title-text 'title-text-dim) 1.5)))
(define (adwaita-draw-over win x y w h focused? hover pressed)
  (stroke-box x y w h 'window-border 1 (adwaita-radius win)))
(define-style adwaita "Adwaita"
  'palette 'adwaita-dark
  'control-radius 8
  'frame-insets 'adwaita-insets 'frame-radius 'adwaita-radius
  'frame-regions 'adwaita-regions
  'frame-under 'adwaita-draw-under 'frame-over 'adwaita-draw-over)

;; -------------------------------------------------------------------- Genera
;; Ink on paper: a thick border, and the window's label at its bottom left,
;; by which it is dragged. A window another covers is grayed over.

(define (genera-label-height) (+ 6 (ceil->int (font-line-height 'title))))
(define (genera-insets win)
  (values 4 4 4 (+ 3 (genera-label-height))))
(define (genera-regions win) '())
(define (genera-draw-under win x y w h focused? hover pressed)
  (define lh (genera-label-height))
  (fill-box x y w h 'text)
  (fill-box (+ x 2) (+ y 2) (- w 4) (- h 4) (window-bg win))
  (with-clip (x y w h)
    (draw-text (+ x 6) (+ y (- h lh 1) 3)
               (text-fit (window-title win) (max 0 (- w 12)) 'title)
               'text 'title)))
(define (genera-draw-over win x y w h focused? hover pressed)
  (when (window-covered? win)
    (fill-box x y w h (stipple 'text #f "#..." "...." "..#." "...."))))
(define-style genera "Genera"
  'palette 'p4 'wallpaper 'flat 'corner-radius 0 'shadow 0
  'topbar-height 0 'title-double-click 'none 'drag-feedback 'outline
  'ui-font "Helvetica" 'control-radius 0 'scrollbar-side 'left 'scrollbar-full #t
  'mouse-doc #t
  'frame-insets 'genera-insets 'frame-radius 'slab-radius
  'frame-regions 'genera-regions
  'frame-under 'genera-draw-under 'frame-over 'genera-draw-over)

;; ----------------------------------------------------------------- Interlisp
;; Medley's: a border of ink and paper, and a title strip in reverse video.

(define (interlisp-title) (+ 4 (ceil->int (font-line-height 'title))))
(define (interlisp-insets win) (values 4 (+ 2 (interlisp-title)) 4 4))
(define (interlisp-draw-under win x y w h focused? hover pressed)
  (fill-box x y w h 'text)
  (fill-box (+ x 2) (+ y 2 (interlisp-title) -2) (- w 4) (- h (interlisp-title) 2)
            (window-bg win))
  (draw-text (+ x 6) (+ y 3) (text-fit (window-title win) (max 0 (- w 12)) 'title)
             'bg-0 'title))
(define-style interlisp "Interlisp"
  'palette 'interlisp 'wallpaper 'shade 'corner-radius 0 'shadow 0
  'topbar-height 0 'ui-font "Helvetica" 'control-radius 0
  'title-double-click 'shade 'drag-feedback 'outline
  'desktop-bottom #x000000 'desktop-top #xffffff
  'frame-insets 'interlisp-insets 'frame-radius 'slab-radius
  'frame-regions 'genera-regions
  'frame-under 'interlisp-draw-under)

;; ----------------------------------------------------------------- OPEN LOOK

(define (open-look-insets win) (values 5 (+ 3 (title-height)) 5 5))
(define (open-look-regions win)
  (list (list 'minimize 8 (/ (- (title-height) 14) 2) 20 18)))
(define (bevel x y w h up? [face 'bg-1])
  (define hi (mix face #xffffff 0.7))
  (define lo (mix face #x000000 0.5))
  (fill-box x y w h face)
  (fill-box x y w 1 (if up? hi lo))
  (fill-box x y 1 h (if up? hi lo))
  (fill-box x (+ y h -1) w 1 (if up? lo hi))
  (fill-box (+ x w -1) y 1 h (if up? lo hi)))
(define (open-look-draw-under win x y w h focused? hover pressed)
  (define th (title-height))
  (fill-box x y w h 'window-border)
  (bevel (+ x 1) (+ y 1) (- w 2) (- h 2) #t)
  (when focused? (bevel (+ x 4) (+ y 4) (- w 8) (- th 4) #f 'bg-2))
  (define by (+ y (/ (- th 12) 2)))
  (bevel (+ x 9) by 18 16 (not (eq? pressed 'minimize)))
  (fill-polygon (list (cons (+ x 13) (+ by 5)) (cons (+ x 23) (+ by 5))
                      (cons (+ x 18) (+ by 12)))
                'text-faint)
  (text-draw-centered (+ x 30) (+ y 1) (- w 60) th
                      (text-fit (window-title win) (max 0 (- w 70)) 'title)
                      'text 'title)
  (unless (maximized? win)
    (for ([p (list (list x y) (list (+ x w -12) y) (list x (+ y h -12))
                   (list (+ x w -12) (+ y h -12)))])
      (stroke-box (car p) (cadr p) 12 12 (alpha 'window-border 0.6) 1))))
(define-style open-look "OPEN LOOK"
  'palette 'open-look 'wallpaper 'flat 'corner-radius 0 'shadow 0
  'ui-font "Lucida Grande" 'control-radius 8
  'frame-insets 'open-look-insets 'frame-radius 'slab-radius
  'frame-regions 'open-look-regions 'frame-under 'open-look-draw-under)

;; -------------------------------------------------------------------- Curses
;; A terminal's windows: lines of characters' width, the title let into the top.

(define (curses-insets win) (values 8 (+ 2 (ceil->int (font-line-height 'mono))) 8 8))
(define (curses-regions win)
  (define cw (font-char-width 'mono))
  (define lh (font-line-height 'mono))
  (for/list ([k '(close maximize minimize)] [i '(1 2 3)])
    (list k (- (window-w win) 10 (* i 3.4 cw)) 0 (* 3 cw) lh)))
(define (curses-draw-under win x y w h focused? hover pressed)
  (define lh (font-line-height 'mono))
  (define ink (if focused? 'accent 'text-faint))
  (fill-box x y w h (window-bg win))
  (define top (+ y (/ lh 2)))
  (stroke-box (+ x 3) top (- w 6) (- h (/ lh 2) 3) ink 1)
  (when focused? (stroke-box (+ x 5) (+ top 2) (- w 10) (- h (/ lh 2) 7) ink 1))
  (define t (string-append " " (text-fit (window-title win) (max 0 (- w 150)) 'mono) " "))
  (fill-box (+ x 14) y (text-width t 'mono) lh (window-bg win))
  (draw-text (+ x 14) y t ink (if focused? 'mono-bold 'mono))
  (for ([b (in-list (curses-regions win))])
    (define hot? (eq? hover (car b)))
    (fill-box (+ x (cadr b)) y (cadddr b) lh (if hot? ink (window-bg win)))
    (draw-text (+ x (cadr b)) y
               (case (car b) [(close) "[x]"] [(maximize) "[+]"] [else "[_]"])
               (if hot? 'bg-0 ink) 'mono)))
(define-style curses "Curses"
  'palette 'phosphor 'wallpaper 'flat 'corner-radius 0 'shadow 0
  'ui-font "Menlo" 'control-radius 0
  'frame-insets 'curses-insets 'frame-radius 'slab-radius
  'frame-regions 'curses-regions 'frame-under 'curses-draw-under)
