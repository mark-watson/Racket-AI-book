#lang racket/base
;; looks/wallpapers: fills for the desktop. Each is (lambda (x y w h top
;; bottom) ...), drawn once and kept until the look or the screen changes.

(require "../core/theme.rkt" "../core/draw.rkt" "../core/base.rkt")

(define-wallpaper gradient "Gradient"
  (lambda (x y w h top bottom)
    (fill-box x y w h (linear-gradient x y (+ x (* 0.55 w)) (+ y h) top bottom))
    (fill-circle (+ x (* 0.78 w)) (+ y (* 0.2 h)) (* 0.5 h)
                 (radial-gradient (+ x (* 0.78 w)) (+ y (* 0.2 h)) (* 0.5 h)
                                  (alpha 'accent-2 0.10) (alpha 'accent-2 0.0)))
    (fill-circle (+ x (* 0.18 w)) (+ y (* 0.82 h)) (* 0.55 h)
                 (radial-gradient (+ x (* 0.18 w)) (+ y (* 0.82 h)) (* 0.55 h)
                                  (alpha 'accent 0.09) (alpha 'accent 0.0)))))

(define-wallpaper flat "Flat"
  (lambda (x y w h top bottom) (fill-box x y w h top)))

;; Medley's desktop gray: dashes two pixels tall, shifted every two rows.
(define-wallpaper shade "Shade"
  (lambda (x y w h top bottom)
    (fill-box x y w h (stipple bottom top "#..." "#..." "..#." "..#."))))

(define-wallpaper dots "Dots"
  (lambda (x y w h top bottom)
    (fill-box x y w h (linear-gradient x y x (+ y h) top bottom))
    (define c (alpha 'text 0.10))
    (for* ([i (in-range 0 w 28)] [j (in-range 0 h 28)])
      (fill-box (+ x i 13) (+ y j 13) 2 2 c))))

;; Cons cells: pairs of boxes, each cdr pointing at the next.
(define-wallpaper cells "Cons cells"
  (lambda (x y w h top bottom)
    (fill-box x y w h (linear-gradient x y (+ x w) (+ y h) top bottom))
    (define c (alpha 'text 0.07))
    (for* ([row (in-range 0 (add1 (quotient (round->int h) 90)))]
           [col (in-range 0 (add1 (quotient (round->int w) 130)))])
      (define cx (+ x 20 (* col 130) (if (odd? row) 65 0)))
      (define cy (+ y 30 (* row 90)))
      (stroke-box cx cy 60 26 c 1.5 4)
      (draw-line (+ cx 30) cy (+ cx 30) (+ cy 26) c 1.5)
      (fill-circle (+ cx 15) (+ cy 13) 3 c)
      (fill-circle (+ cx 45) (+ cy 13) 3 c)
      (draw-line (+ cx 45) (+ cy 13) (+ cx 122) (+ cy 13) c 1.5)
      (fill-polygon (list (cons (+ cx 130) (+ cy 13)) (cons (+ cx 122) (+ cy 9))
                          (cons (+ cx 122) (+ cy 17)))
                    c))))
