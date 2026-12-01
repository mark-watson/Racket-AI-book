#lang racket/base
;; demo/springies: masses joined by springs, falling, bouncing and wobbling.
;; 1 2 3 ball, net, snake · R start over · K kick · G gravity · Space pause ·
;; drag: pull a mass.
;;
;; A model is a vector of particles and a list of springs; a step makes new
;; particles.

(require "../apps/common.rkt")
(provide springies)

(struct p (x y vx vy m fixed?) #:transparent)
(struct spring (a b rest k d))

(define (springies-icon x y s flags)
  (ui-icon-grid (x y s)
    (draw-polyline '((5 . 5) (9 . 7) (7 . 10) (14 . 10) (10 . 14) (17 . 15) (19 . 19)) (icon-ink flags 'text-faint) 1.6)
    (fill-circle 5 5 3.4 (icon-ink flags 'accent))
    (fill-circle 19 19 3.4 (icon-ink flags 'orange))))

(define (link ps i j [k 90.0] [d 2.2])
  (define a (vector-ref ps i)) (define b (vector-ref ps j))
  (spring i j (sqrt (+ (sqr (- (p-x a) (p-x b))) (sqr (- (p-y a) (p-y b))))) k d))

(define (ball)                         ; a rim, and spokes from its hub
  (define n 14)
  (define ps (list->vector
              (cons (p 220.0 110.0 60.0 0.0 1.4 #f)
                    (for/list ([i n])
                      (define a (* 2 pi (/ i n)))
                      (p (+ 220 (* 62 (cos a))) (+ 110 (* 62 (sin a))) 60.0 0.0 1.0 #f)))))
  (define (rim i) (add1 (modulo i n)))
  (values ps (append (for/list ([i n]) (link ps 0 (rim i) 70.0))
                     (for/list ([i n]) (link ps (rim i) (rim (add1 i)) 120.0))
                     (for/list ([i n]) (link ps (rim i) (rim (+ i 3)) 60.0)))))
(define (net)
  (define c 11) (define r 7)
  (define ps (for*/vector ([j r] [i c])
               (p (+ 70.0 (* i 34)) (+ 40.0 (* j 30)) 0.0 0.0 0.7 (and (= j 0) (memv i '(0 5 10)) #t))))
  (define (at i j) (+ i (* j c)))
  (values ps (append (for*/list ([j r] [i (sub1 c)]) (link ps (at i j) (at (add1 i) j) 110.0 1.4))
                     (for*/list ([j (sub1 r)] [i c]) (link ps (at i j) (at i (add1 j)) 110.0 1.4)))))
(define (snake)
  (define n 12)
  (define ps (for*/vector ([i n] [j 2]) (p (+ 60.0 (* i 26)) (+ 90.0 (* j 26)) (* 20.0 i) 0.0 1.0 #f)))
  (define (at i j) (+ j (* 2 i)))
  (values ps (append (for/list ([i n]) (link ps (at i 0) (at i 1)))
                     (for*/list ([i (sub1 n)] [j 2]) (link ps (at i j) (at (add1 i) j)))
                     (for*/list ([i (sub1 n)] [j 2]) (link ps (at i j) (at (add1 i) (- 1 j)))))))

(define (forces ps springs gravity pull)
  (define n (vector-length ps))
  (define fx (make-vector n 0.0)) (define fy (make-vector n 0.0))
  (define (add! i x y) (vector-set! fx i (+ x (vector-ref fx i))) (vector-set! fy i (+ y (vector-ref fy i))))
  (for ([i n]) (define q (vector-ref ps i))
    (add! i (* -0.12 (p-vx q)) (- (* gravity (p-m q)) (* 0.12 (p-vy q)))))
  (for ([s springs])
    (define a (vector-ref ps (spring-a s))) (define b (vector-ref ps (spring-b s)))
    (define dx (- (p-x b) (p-x a))) (define dy (- (p-y b) (p-y a)))
    (define len (max 0.01 (sqrt (+ (* dx dx) (* dy dy)))))
    (define ux (/ dx len)) (define uy (/ dy len))
    (define rel (+ (* ux (- (p-vx b) (p-vx a))) (* uy (- (p-vy b) (p-vy a)))))
    (define f (+ (* (spring-k s) (- len (spring-rest s))) (* (spring-d s) rel)))
    (add! (spring-a s) (* f ux) (* f uy))
    (add! (spring-b s) (* -1 f ux) (* -1 f uy)))
  (when pull
    (define q (vector-ref ps (car pull)))
    (add! (car pull) (- (* 60 (- (cadr pull) (p-x q))) (* 4 (p-vx q))) (- (* 60 (- (caddr pull) (p-y q))) (* 4 (p-vy q)))))
  (values fx fy))

(define (radius q) (* 4.0 (sqrt (p-m q))))
(define (step ps springs gravity pull w h dt)
  (define-values (fx fy) (forces ps springs gravity pull))
  (for/vector #:length (vector-length ps) ([q ps] [x fx] [y fy])
    (cond
      [(p-fixed? q) q]
      [else
       (define vx (+ (p-vx q) (* dt (/ x (p-m q))))) (define vy (+ (p-vy q) (* dt (/ y (p-m q)))))
       (define r (radius q))
       (define nx (+ (p-x q) (* dt vx))) (define ny (+ (p-y q) (* dt vy)))
       (define hit-x? (or (and (< nx r) (< vx 0)) (and (> nx (- w r)) (> vx 0))))
       (define hit-y? (or (and (< ny r) (< vy 0)) (and (> ny (- h r)) (> vy 0))))
       (p (max r (min (- w r) nx)) (max r (min (- h r) ny))
          (cond [hit-x? (* -0.75 vx)] [hit-y? (* 0.985 vx)] [else vx])
          (cond [hit-y? (* -0.75 vy)] [hit-x? (* 0.985 vy)] [else vy])
          (p-m q) #f)])))

(define-app (springies) "Springies" 'icon springies-icon
  (define running? #t)
  (define gravity? #t)
  (define model ball)
  (define pull #f)
  (define (start! win)
    (define-values (ps ss) (model))
    (window-set! win 'particles ps)
    (window-set! win 'springs ss))
  (open-window "Springies" 'size '(520 . 400) 'min-size '(220 . 180) 'bg 'bg-0
    'open (lambda (win) (start! win) (window-frame-soon! win))
    'frame (lambda (win t)
             (define-values (w h) (window-content-size win))
             (when running?
               (window-set! win 'particles
                 (for/fold ([ps (window-ref win 'particles)]) ([i 6])
                   (step ps (window-ref win 'springs) (if gravity? 420.0 0.0) pull w (- h 26) 0.0027)))
               (window-frame-soon! win)))
    'key (lambda (win key mods)
           (case key
             [(#\1) (set! model ball) (start! win)] [(#\2) (set! model net) (start! win)] [(#\3) (set! model snake) (start! win)]
             [(#\r) (start! win)]
             [(#\g) (set! gravity? (not gravity?))]
             [(#\space) (set! running? (not running?)) (when running? (window-frame-soon! win))]
             [(#\k) (define kx (* 900 (- (random) 0.5))) (define ky (* -700 (random)))
                    (window-set! win 'particles
                      (for/vector ([q (window-ref win 'particles)])
                        (struct-copy p q [vx (+ kx (p-vx q))] [vy (+ ky (p-vy q))])))]))
    'mouse-down (lambda (win x y b c)
                  (define ps (window-ref win 'particles))
                  (define i (argmin (lambda (i) (define q (vector-ref ps i)) (+ (sqr (- x (p-x q))) (sqr (- y (p-y q)))))
                                    (range (vector-length ps))))
                  (set! pull (list i x y)))
    'mouse-move (lambda (win x y) (when pull (set! pull (list (car pull) x y))))
    'mouse-up (lambda (win x y b) (set! pull #f))
    'draw (lambda (win w h)
            (define ps (window-ref win 'particles))
            (for ([s (window-ref win 'springs)])
              (define a (vector-ref ps (spring-a s))) (define b (vector-ref ps (spring-b s)))
              (define len (sqrt (+ (sqr (- (p-x a) (p-x b))) (sqr (- (p-y a) (p-y b))))))
              (define strain (max -1 (min 1 (* 4 (- (/ len (spring-rest s)) 1)))))
              (draw-line (p-x a) (p-y a) (p-x b) (p-y b)
                         (if (> strain 0) (mix 'text-faint 'red strain) (mix 'text-faint 'cyan (- strain))) 1.5))
            (when pull
              (define q (vector-ref ps (car pull)))
              (draw-line (p-x q) (p-y q) (cadr pull) (caddr pull) (alpha 'yellow 0.7) 2))
            (for ([q ps]) (fill-circle (p-x q) (p-y q) (radius q) (if (p-fixed? q) 'orange 'accent)))
            (fill-box 0 (- h 26) w 26 'bg-1)
            (draw-text 10 (- h 21) "1 ball · 2 net · 3 snake · r again · k kick · g gravity · space pause · drag" 'text-dim 'ui-small))))
