#lang racket/base
;; apps/clock: an analog clock, an example of a timer and a 'draw handler.

(require "common.rkt" racket/date)
(provide clock draw-clock-face)

(define (pad n) (~r n #:min-width 2 #:pad-string "0"))

(define (draw-clock-face d w h)
  (define hh (date-hour d)) (define mm (date-minute d)) (define ss (date-second d))
  (define digital-h (max 34 (round (+ (font-line-height 'mono) 18))))
  (define size (min w (- h digital-h)))
  (define r (max 10 (- (/ size 2) 16)))
  (define cx (/ w 2))
  (define cy (+ 8 (/ size 2)))
  (define (hand angle len color width)
    (draw-line cx cy (+ cx (* len (sin angle))) (- cy (* len (cos angle))) color width))
  (fill-box 0 0 w h 'bg-1)
  (fill-glow cx cy (* r 1.6) (alpha 'accent 0.10))
  (fill-circle cx cy (+ r 8) 'bg-2)
  (stroke-circle cx cy (+ r 8) 'window-border 2)
  (for ([i 60])
    (define a (* i (/ pi 30)))
    (define major? (zero? (modulo i 5)))
    (define r1 (if major? (- r 10) (- r 4)))
    (draw-line (+ cx (* r1 (sin a))) (- cy (* r1 (cos a)))
               (+ cx (* r (sin a))) (- cy (* r (cos a)))
               (if major? 'text 'text-faint) (if major? 2.5 1)))
  (hand (* (+ (modulo hh 12) (/ mm 60)) (/ pi 6)) (* r 0.52) 'text 5)
  (hand (* (+ mm (/ ss 60)) (/ pi 30)) (* r 0.78) 'text-dim 3.5)
  (hand (* ss (/ pi 30)) (* r 0.86) 'red 1.5)
  (fill-circle cx cy 5 'red)
  (text-draw-centered 0 (- h digital-h) w digital-h
                      (format "~a:~a:~a" (pad hh) (pad mm) (pad ss)) 'text-dim 'mono))

(define (clock-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-circle 12 12 10.5 (icon-ink flags 'orange))
    (fill-circle 12 12 8.5 (icon-ink flags 'bg-1))
    (draw-line 12 12 12 6.5 (icon-ink flags 'text) 1.8)
    (draw-line 12 12 16 13.5 (icon-ink flags 'red) 1.8)))

(define-app (clock) "Clock" 'icon clock-icon
  (define (tick win)
    (when (window-open? win)
      (invalidate! win)
      (after (- 1005 (modulo (round->int (now-ms)) 1000)) (lambda () (tick win)))))
  (open-window "Clock" 'size '(260 . 290) 'min-size '(120 . 140)
    'open tick
    'draw (lambda (win w h) (draw-clock-face (current-date) w h))))
