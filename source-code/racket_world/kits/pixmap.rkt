#lang racket/base
;; kits/pixmap: images made pixel by pixel. A pixmap is a block of ARGB bytes
;; an app sets and draws scaled up in one call. A paint is a procedure of x
;; and y that gives each pixel's color.

(require racket/class racket/draw racket/flonum racket/fixnum
         "../core/base.rkt" "../core/theme.rkt" "../core/draw.rkt")
(provide make-pixmap pixmap? pixmap-w pixmap-h pixmap-set! pixmap-ref pixmap-fill!
         pixmap-draw pixmap-bytes pixmap-touch! color->pixel
         define-paint fill-paint)

(struct pixmap (w h bytes bitmap [dirty? #:mutable]))

(define (color->pixel c)               ; #xAARRGGBB
  (define-values (r g b a) (color-parts c))
  (bitwise-ior (arithmetic-shift (round->int (* 255 a)) 24)
               (arithmetic-shift r 16) (arithmetic-shift g 8) b))

(define (make-pixmap w h [fill #f])
  (define pm (pixmap w h (make-bytes (* 4 w h) 0) (make-bitmap w h #t) #t))
  (when fill (pixmap-fill! pm fill))
  pm)

(define (put! bs i px)
  (bytes-set! bs i (fxand 255 (fxrshift px 24)))
  (bytes-set! bs (fx+ i 1) (fxand 255 (fxrshift px 16)))
  (bytes-set! bs (fx+ i 2) (fxand 255 (fxrshift px 8)))
  (bytes-set! bs (fx+ i 3) (fxand 255 px)))

;; c is a color, or a pixel made with color->pixel.
(define (pixmap-set! pm x y c)
  (when (and (>= x 0) (< x (pixmap-w pm)) (>= y 0) (< y (pixmap-h pm)))
    (put! (pixmap-bytes pm) (* 4 (+ x (* y (pixmap-w pm))))
          (if (and (fixnum? c) (> c #xffffff)) c (color->pixel c)))
    (set-pixmap-dirty?! pm #t)))
(define (pixmap-ref pm x y)
  (define i (* 4 (+ x (* y (pixmap-w pm)))))
  (define bs (pixmap-bytes pm))
  (for/fold ([v 0]) ([k (in-range 4)]) (+ (* 256 v) (bytes-ref bs (+ i k)))))
(define (pixmap-fill! pm c)
  (define px (color->pixel c))
  (for ([i (in-range 0 (bytes-length (pixmap-bytes pm)) 4)])
    (put! (pixmap-bytes pm) i px))
  (set-pixmap-dirty?! pm #t))
;; Says that its bytes were changed directly.
(define (pixmap-touch! pm) (set-pixmap-dirty?! pm #t))

(define (pixmap-draw pm x y [w (pixmap-w pm)] [h (pixmap-h pm)] #:smooth? [smooth? #f])
  (when (pixmap-dirty? pm)
    (send (pixmap-bitmap pm) set-argb-pixels 0 0 (pixmap-w pm) (pixmap-h pm) (pixmap-bytes pm))
    (set-pixmap-dirty?! pm #f))
  (draw-image (pixmap-bitmap pm) x y w h #:smooth? smooth?))

;; ---------------------------------------------------------------------- paints
;; (define-paint (name x y arg ...) body ...): body returns (values r g b),
;; flonums from 0.0 to 1.0, for the pixel at x, y (flonums).

(struct paint (proc))
(define-syntax-rule (define-paint (name x y arg ...) body ...)
  (define name (paint (lambda (x y arg ...) body ...))))

(define buffers (make-weak-hasheq))    ; paint -> pixmap

(define (byte v)
  (cond [(fl< v 0.0) 0] [(fl< 1.0 v) 255]
        [else (fl->fx (fl* 255.0 v))]))

;; Fills a box with a paint. Each of the paint's pixels is grain pixels
;; across: it runs on the CPU, so a moving paint wants 3 or more.
(define (fill-paint x y w h p grain . args)
  (define pw (max 1 (ceil->int (/ w grain))))
  (define ph (max 1 (ceil->int (/ h grain))))
  (define old (hash-ref buffers p #f))
  (define pm (if (and old (= (pixmap-w old) pw) (= (pixmap-h old) ph))
                 old
                 (let ([n (make-pixmap pw ph)]) (hash-set! buffers p n) n)))
  (define bs (pixmap-bytes pm))
  (define f (paint-proc p))
  (define g (exact->inexact grain))
  (define call
    (case (length args)
      [(0) (lambda (x y) (f x y))]
      [(1) (let ([a (car args)]) (lambda (x y) (f x y a)))]
      [(2) (let ([a (car args)] [b (cadr args)]) (lambda (x y) (f x y a b)))]
      [(3) (let ([a (car args)] [b (cadr args)] [c (caddr args)])
             (lambda (x y) (f x y a b c)))]
      [else (lambda (x y) (apply f x y args))]))
  (for* ([py (in-range ph)] [px (in-range pw)])
    (define-values (r gr b) (call (fl* g (fx->fl px)) (fl* g (fx->fl py))))
    (define i (fx* 4 (fx+ px (fx* py pw))))
    (bytes-set! bs i 255)
    (bytes-set! bs (fx+ i 1) (byte r))
    (bytes-set! bs (fx+ i 2) (byte gr))
    (bytes-set! bs (fx+ i 3) (byte b)))
  (pixmap-touch! pm)
  (pixmap-draw pm x y w h #:smooth? #t))
