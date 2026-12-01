#lang racket/base
;; demo/boids: Craig Reynolds' flocking simulation (1987): cohesion,
;; alignment and separation. R random rules · D the defaults · S scatter ·
;; Space pause · H the rules window, which closes with the flock.
;;
;; A flock is an flvector with four numbers per boid: its position and its
;; velocity. (window-ref win 'rules) is the rules, a hash.

(require "../apps/common.rkt" racket/flonum)
(provide boids)

(define (boids-icon x y s flags)
  (ui-icon-grid (x y s)
    (for ([p '((4 4 cyan) (13 8 accent) (6 14 green))])
      (define a (car p)) (define b (cadr p))
      (fill-polygon (list (cons (+ a 8) (+ b 4)) (cons a b) (cons (+ a 2) (+ b 4)) (cons a (+ b 8)))
                    (icon-ink flags (caddr p))))))

(define defaults (hash 'count 140 'cohesion 0.5 'alignment 0.8 'separation 1.2 'radius 60.0 'speed 130.0))

(define (random-flock n w h)
  (define f (make-flvector (* 4 n)))
  (for ([i n])
    (define a (* 2 pi (random)))
    (flvector-set! f (* 4 i) (* (random) (exact->inexact w)))
    (flvector-set! f (+ 1 (* 4 i)) (* (random) (exact->inexact h)))
    (flvector-set! f (+ 2 (* 4 i)) (* 100.0 (cos a)))
    (flvector-set! f (+ 3 (* 4 i)) (* 100.0 (sin a))))
  f)

;; The flock dt seconds later, in a w by h torus.
(define (step flock rules w h dt)
  (define n (quotient (flvector-length flock) 4))
  (define out (make-flvector (* 4 n)))
  (define W (exact->inexact w)) (define H (exact->inexact h))
  (define r (exact->inexact (hash-ref rules 'radius)))
  (define r2 (fl* r r))
  (define near2 (fl* 0.12 r2))
  (define coh (exact->inexact (hash-ref rules 'cohesion)))
  (define ali (exact->inexact (hash-ref rules 'alignment)))
  (define sep (exact->inexact (hash-ref rules 'separation)))
  (define speed (exact->inexact (hash-ref rules 'speed)))
  (define (wrap d size) (cond [(fl> d (fl* 0.5 size)) (fl- d size)] [(fl< d (fl* -0.5 size)) (fl+ d size)] [else d]))
  (for ([i (in-range n)])
    (define x (flvector-ref flock (* 4 i))) (define y (flvector-ref flock (+ 1 (* 4 i))))
    (define vx (flvector-ref flock (+ 2 (* 4 i)))) (define vy (flvector-ref flock (+ 3 (* 4 i))))
    (define-values (k sx sy ax ay px py)
      (for/fold ([k 0.0] [sx 0.0] [sy 0.0] [ax 0.0] [ay 0.0] [px 0.0] [py 0.0]) ([j (in-range n)] #:unless (eq? i j))
        (define dx (wrap (fl- (flvector-ref flock (* 4 j)) x) W))
        (define dy (wrap (fl- (flvector-ref flock (+ 1 (* 4 j))) y) H))
        (define d2 (fl+ (fl* dx dx) (fl* dy dy)))
        (cond
          [(fl< d2 r2)
           (define near? (fl< d2 near2))
           (define q (if near? (fl/ 1.0 (fl+ 4.0 d2)) 0.0))
           (values (fl+ k 1.0) (fl+ sx dx) (fl+ sy dy)
                   (fl+ ax (flvector-ref flock (+ 2 (* 4 j)))) (fl+ ay (flvector-ref flock (+ 3 (* 4 j))))
                   (fl- px (fl* q dx)) (fl- py (fl* q dy)))]
          [else (values k sx sy ax ay px py)])))
    (define-values (gx gy)
      (if (fl> k 0.0)
          (values (fl+ (fl+ (fl* coh (fl/ sx k)) (fl* ali (fl- (fl/ ax k) vx))) (fl* (fl* sep 1800.0) px))
                  (fl+ (fl+ (fl* coh (fl/ sy k)) (fl* ali (fl- (fl/ ay k) vy))) (fl* (fl* sep 1800.0) py)))
          (values 0.0 0.0)))
    (define nx (fl+ vx (fl* dt (fl* 2.0 gx)))) (define ny (fl+ vy (fl* dt (fl* 2.0 gy))))
    (define s (flmax 1.0 (flsqrt (fl+ (fl* nx nx) (fl* ny ny)))))
    (define want (fl+ s (fl* 0.08 (fl- speed s))))
    (define fx (fl/ (fl* nx want) s)) (define fy (fl/ (fl* ny want) s))
    (define (mod v m) (let ([q (fl- v (fl* m (flfloor (fl/ v m))))]) q))
    (flvector-set! out (* 4 i) (mod (fl+ x (fl* dt fx)) W))
    (flvector-set! out (+ 1 (* 4 i)) (mod (fl+ y (fl* dt fy)) H))
    (flvector-set! out (+ 2 (* 4 i)) fx)
    (flvector-set! out (+ 3 (* 4 i)) fy))
  out)

(define (random-rules)
  (hash-set* defaults 'cohesion (* 2 (random)) 'alignment (* 2 (random)) 'separation (* 3 (random))
             'radius (+ 25 (* 80 (random))) 'speed (+ 60 (* 160 (random)))))

(define (rules-window win)
  (define ui (make-ui))
  (define (draw w2 w h)
    (define rules (window-ref win 'rules))
    (ui-begin! ui)
    (define (row key label lo hi)
      (list label (ui-slider-height)
            (lambda (x y w)
              (ui-slider ui key x y (- w 44) (hash-ref rules key) lo hi
                         (lambda (v) (window-set! win 'rules (hash-set rules key v)) (invalidate! w2)))
              (text-draw-right (+ x w -44) (+ y 3) 42
                               (let ([v (hash-ref rules key)]) (if (exact-integer? v) (number->string v) (~r v #:precision 1)))
                               'text-dim 'ui-small))))
    (define end
      (ui-form ui 'rules 14 14 (- w 28)
               (list (row 'count "Boids" 10 400) (row 'cohesion "Cohesion" 0.0 2.0) (row 'alignment "Alignment" 0.0 2.0)
                     (row 'separation "Separation" 0.0 3.0) (row 'radius "Radius" 20.0 120.0) (row 'speed "Speed" 40.0 260.0))))
    (ui-toolbar ui 'tools 14 (+ end 4) (- w 28)
      (list (list 'random "Random" (lambda () (window-set! win 'rules (random-rules)) (invalidate! w2)))
            (list 'defaults "Defaults" (lambda () (window-set! win 'rules defaults) (invalidate! w2)))))
    (ui-end! ui w h))
  (apply open-window "Boids' rules" 'size '(320 . 270) 'above win 'app 'boids
         'pos (cons (min (+ (window-x win) (window-w win) 8) (max 0 (- (screen-w) 324))) (window-y win))
         'draw draw (ui-handlers ui)))

(define-app (boids) "Boids" 'icon boids-icon
  (define last-t #f)
  (define running? #t)
  (open-window "Boids" 'size '(620 . 420) 'min-size '(200 . 150) 'bg 'bg-0
    'rules defaults 'flock (random-flock 140 620 420)
    'open (lambda (win) (window-frame-soon! win))
    'frame (lambda (win t)
             (define dt (if last-t (min 0.04 (/ (- t last-t) 1e9)) 0.016))
             (set! last-t t)
             (define-values (w h) (window-content-size win))
             (define rules (window-ref win 'rules))
             (define flock (window-ref win 'flock))
             (define n (hash-ref rules 'count))
             (define have (quotient (flvector-length flock) 4))
             (define sized
               (if (= n have) flock
                   (let ([f (random-flock n w h)])
                     (for ([i (* 4 (min n have))]) (flvector-set! f i (flvector-ref flock i)))
                     f)))
             (when running?
               (window-set! win 'flock (step sized rules (max 50 w) (max 50 h) (exact->inexact dt)))
               (window-frame-soon! win)))
    'key (lambda (win key mods)
           (case key
             [(#\space) (set! running? (not running?)) (set! last-t #f) (when running? (window-frame-soon! win))]
             [(#\r) (window-set! win 'rules (random-rules))]
             [(#\d) (window-set! win 'rules defaults)]
             [(#\s) (define-values (w h) (window-content-size win))
                    (window-set! win 'flock (random-flock (hash-ref (window-ref win 'rules) 'count) w h))]
             [(#\h) (rules-window win)]))
    'draw (lambda (win w h)
            (fill-box 0 0 w h (linear-gradient 0 0 0 h 'bg-0 'bg-1))
            (define f (window-ref win 'flock))
            (define colors (vector (resolve-color 'accent) (resolve-color 'cyan) (resolve-color 'green) (resolve-color 'accent-2)))
            (for ([i (in-range (quotient (flvector-length f) 4))])
              (define x (flvector-ref f (* 4 i))) (define y (flvector-ref f (+ 1 (* 4 i))))
              (define vx (flvector-ref f (+ 2 (* 4 i)))) (define vy (flvector-ref f (+ 3 (* 4 i))))
              (define s (flmax 1.0 (flsqrt (fl+ (fl* vx vx) (fl* vy vy)))))
              (define c (fl/ vx s)) (define d (fl/ vy s))
              (fill-polygon (list (cons (+ x (* 8 c)) (+ y (* 8 d)))
                                  (cons (- x (* 5 c) (* 3.6 d)) (+ (- y (* 5 d)) (* 3.6 c)))
                                  (cons (- x (* 2.5 c)) (- y (* 2.5 d)))
                                  (cons (+ (- x (* 5 c)) (* 3.6 d)) (- y (* 5 d) (* 3.6 c))))
                            (vector-ref colors (modulo i 4))))
            (draw-text 10 (- h 22) "space pause · r random rules · d defaults · s scatter · h rules" 'text-faint 'ui-small))))
