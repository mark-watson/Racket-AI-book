#lang racket/base
;; desktop-ui/toasts: short notices at a corner of the screen.

(require racket/list
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt" "../core/world.rkt")
(provide notify draw-toasts draw-toasts* toast-text toast-color)

(struct toast (text color until))
(define *toasts* '())
(define ms 4200)

;; Shows text for a few seconds, marked with a theme color.
(define (notify text [color 'accent])
  (define t (toast (format "~a" text) color (+ (now-ms) ms)))
  (atomically (set! *toasts* (let ([l (append *toasts* (list t))])
                               (if (> (length l) 5) (take-right l 5) l))))
  (after (+ 30 ms) request-redraw!)
  (request-redraw!))

;; ((toast x y w h) ...)
(define (toast-boxes)
  (define now (now-ms))
  (set! *toasts* (filter (lambda (t) (> (toast-until t) now)) *toasts*))
  (define-values (dx dy dw dh) (desktop-rect))
  (define lh (+ 2 (font-line-height 'ui)))
  (define-values (y out)
    (for/fold ([y (+ dy 12)] [out '()]) ([t (in-list *toasts*)])
      (define lines (text-wrap (toast-text t) 300 'ui))
      (define w (+ 40 (text-widest lines 'ui)))
      (define h (+ 18 (* lh (length lines))))
      (values (+ y h 8) (cons (list t (- (+ dx dw) w 14) y w h) out))))
  (reverse out))

(define-part (draw-toasts draw-toasts* boxes)
  (for ([b (in-list boxes)])
    (apply (lambda (t x y w h)
             (draw-shadow x y w h 8 12 0.35)
             (fill-box x y w h 'popup-bg 8)
             (stroke-box x y w h (alpha 'text 0.14) 1 8)
             (fill-box (+ x 10) (+ y 9) 4 (- h 18) (toast-color t) 2)
             (for ([l (in-list (text-wrap (toast-text t) 300 'ui))] [i (in-naturals)])
               (draw-text (+ x 24) (+ y 9 (* i (+ 2 (font-line-height 'ui)))) l 'text 'ui)))
           b)))

(register-surface! 'toasts 90
  #:draw (lambda (w h) (draw-toasts (toast-boxes)))
  #:hit (lambda (x y)
          (for/first ([b (in-list (toast-boxes))]
                      #:when (and (>= x (cadr b)) (< x (+ (cadr b) (cadddr b)))
                                  (>= y (caddr b)) (< y (+ (caddr b) (list-ref b 4)))))
            (car b)))
  #:event (lambda (ev t)
            (when (eq? (car ev) 'down)
              (set! *toasts* (remq t *toasts*))
              (request-redraw!))))

(on-error! (lambda (e)
             (notify (format "~a: ~a" (err-who e)
                             (car (regexp-split #rx"\n" (condition->string (err-exn e)))))
                     'red)))
