#lang racket/base
;; demo/rings: paints, procedures that give a color for each pixel. Four run
;; at once: ripples, plasma, a Julia set and metaballs. The mouse moves the
;; ripples' second source and a ball. Click a tile to see it alone.

(require "../apps/common.rkt" racket/flonum)
(provide rings)

(define (rings-icon x y s flags)
  (ui-icon-grid (x y s)
    (for ([r '(10 7 4)] [c '(accent-2 accent cyan)])
      (stroke-circle 12 12 r (icon-ink flags c) 2))))

(define-syntax-rule (wave v d) (fl+ 0.5 (fl* 0.5 (flcos (fl* 6.2831853 (fl+ v d))))))
(define-syntax-rule (dist ax ay bx by) (let ([dx (fl- ax bx)] [dy (fl- ay by)]) (flsqrt (fl+ (fl* dx dx) (fl* dy dy)))))

(define-paint (ripples x y w h t mx my)
  (define a (dist x y (fl* 0.5 w) (fl* 0.5 h)))
  (define b (dist x y mx my))
  (define v (fl+ (flsin (fl- (fl* 0.12 a) (fl* 4.0 t))) (flsin (fl- (fl* 0.12 b) (fl* 4.0 t)))))
  (define k (fl* 0.25 (fl+ 2.0 v)))
  (values (fl* 0.25 k) (fl* 0.62 k) (fl+ 0.12 (fl* 0.85 k))))

(define-paint (plasma x y w h t mx my)
  (define v (fl+ (fl+ (flsin (fl+ (fl* 0.03 x) t)) (flsin (fl+ (fl* 0.025 y) (fl* 1.3 t))))
                 (flsin (fl+ (fl* 0.02 (fl+ x y)) (fl* 0.7 t)))))
  (define q (fl* 0.17 v))
  (values (wave q 0.0) (wave q 0.33) (wave q 0.67)))

(define-paint (julia x y w h t mx my)
  (define cr (fl* 0.7885 (flcos (fl* 0.25 t))))
  (define ci (fl* 0.7885 (flsin (fl* 0.25 t))))
  (define k (fl/ 3.0 (flmin w h)))
  (let loop ([zr (fl* k (fl- x (fl* 0.5 w)))] [zi (fl* k (fl- y (fl* 0.5 h)))] [n 0.0])
    (define r2 (fl+ (fl* zr zr) (fl* zi zi)))
    (cond
      [(fl> r2 4.0) (define v (fl/ n 36.0)) (values (wave v 0.55) (wave v 0.45) (wave v 0.3))]
      [(fl> n 36.0) (values 0.02 0.02 0.06)]
      [else (loop (fl+ (fl- (fl* zr zr) (fl* zi zi)) cr) (fl+ (fl* 2.0 (fl* zr zi)) ci) (fl+ n 1.0))])))

(define-paint (metaballs x y w h t mx my)
  (define-syntax-rule (ball bx by r) (let ([d (fl+ 1.0 (dist x y bx by))]) (fl/ r d)))
  (define s (flmin w h))
  (define v (fl+ (fl+ (ball (fl+ (fl* 0.5 w) (fl* (fl* 0.3 s) (flsin t))) (fl+ (fl* 0.5 h) (fl* (fl* 0.3 s) (flcos (fl* 1.3 t)))) (fl* 0.16 s))
                      (ball (fl+ (fl* 0.5 w) (fl* (fl* 0.35 s) (flcos (fl* 0.8 t)))) (fl+ (fl* 0.5 h) (fl* (fl* 0.25 s) (flsin (fl* 1.1 t)))) (fl* 0.13 s)))
                 (ball mx my (fl* 0.14 s))))
  (cond [(fl> v 1.0) (define k (flmin 1.0 (fl* 0.7 (fl- v 0.6)))) (values (fl+ 0.5 (fl* 0.5 k)) (fl* 0.75 k) (fl+ 0.25 (fl* 0.3 k)))]
        [else (values (fl* 0.22 v) (fl* 0.12 v) (fl* 0.35 v))]))

(define paints (list ripples plasma julia metaballs))
(define names '("Ripples" "Plasma" "Julia" "Metaballs"))

(define-app (rings) "Rings" 'icon rings-icon
  (define alone #f)
  (define mx 100.0) (define my 100.0)
  (define t 0.0)
  (define (tiles w h)
    (if alone (list (list alone 0 0 w h))
        (for/list ([i 4]) (list i (* (remainder i 2) (/ w 2)) (* (quotient i 2) (/ h 2)) (/ w 2) (/ h 2)))))
  (open-window "Rings" 'size '(440 . 340) 'min-size '(160 . 140) 'bg 'bg-0
    'open (lambda (win) (window-frame-soon! win))
    'frame (lambda (win ns)
             (set! t (/ ns 1e9))
             (invalidate! win)
             (window-frame-soon! win))
    'mouse-move (lambda (win x y) (set! mx (exact->inexact x)) (set! my (exact->inexact y)))
    'mouse-down (lambda (win x y b c)
                  (define-values (w h) (window-content-size win))
                  (set! alone (and (not alone)
                                   (for/first ([q (tiles w h)] #:when (and (>= x (cadr q)) (< x (+ (cadr q) (cadddr q)))
                                                                           (>= y (caddr q)) (< y (+ (caddr q) (list-ref q 4)))))
                                     (car q)))))
    'draw (lambda (win w h)
            ;; the coarser, the bigger the window, so that a frame's work stays level
            (define grain (max 2 (round (sqrt (/ (* w h) 13000)))))
            (for ([q (tiles w h)])
              (define-values (i x y tw th) (apply values q))
              (fill-paint x y (- tw 1) (- th 1) (list-ref paints i) grain
                          (exact->inexact tw) (exact->inexact th) (real->double-flonum (- t (* 1000.0 (floor (/ t 1000.0)))))
                          (exact->inexact (- mx x)) (exact->inexact (- my y)))
              (draw-text (+ x 8) (+ y 6) (list-ref names i) (alpha #xffffff 0.75) 'ui-small)))))
