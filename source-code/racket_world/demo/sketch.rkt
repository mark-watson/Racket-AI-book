#lang racket/base
;; demo/sketch: freehand drawing. The strokes are plain data:
;; (window-ref win 'strokes) is ((color width (x . y) ...) ...).

(require "../apps/common.rkt")
(provide sketch)

(define palette '(text red orange yellow green teal accent accent-2))

(define (sketch-icon x y s flags)
  (ui-icon-grid (x y s)
    (draw-polyline '((2.5 . 20.5) (4.5 . 16.5) (6.5 . 19.5) (9 . 17)) (icon-ink flags 'accent) 1.75)
    (fill-polygon '((10.27 . 12.61) (18.44 . 4.44) (21.56 . 7.56) (13.39 . 15.73)) (icon-ink flags 'orange))
    (fill-polygon '((17.38 . 5.5) (18.44 . 4.44) (21.56 . 7.56) (20.5 . 8.62)) (icon-ink flags 'red))
    (fill-polygon '((9 . 17) (10.27 . 12.61) (13.39 . 15.73)) (icon-ink flags 'text))))

(define-app (sketch) "Sketch" 'icon sketch-icon
  (define ui (make-ui))
  (define hs (ui-handlers ui))
  (define (h k) (plist-ref hs k))
  (define bar 44)
  (define current #f)                  ; the stroke being drawn, newest point first
  (define (undo! win)
    (define s (window-ref win 'strokes))
    (when (pair? s) (window-set! win 'strokes (reverse (cdr (reverse s))))))
  (open-window "Sketch" 'size '(600 . 420) 'min-size '(380 . 160) 'bg 'bg-0
    'strokes '() 'color 'accent 'width 3 'ui ui
    'mouse-down (lambda (win x y b c)
                  (if (< y bar)
                      ((h 'mouse-down) win x y b c)
                      (set! current (list (cons x y)))))
    'mouse-move (lambda (win x y)
                  (cond [current (set! current (cons (cons x y) current)) (invalidate! win)]
                        [else ((h 'mouse-move) win x y)]))
    'mouse-up (lambda (win x y b)
                (cond
                  [current
                   (define pts (if (null? (cdr current)) (list (cons (+ 0.1 x) y) (cons x y)) current))
                   (set! current #f)
                   (window-set! win 'strokes
                                (append (window-ref win 'strokes)
                                        (list (list* (window-ref win 'color) (window-ref win 'width) (reverse pts)))))]
                  [else ((h 'mouse-up) win x y b)]))
    'mouse-leave (h 'mouse-leave)
    'key (lambda (win key mods)
           (cond [(and (eqv? key #\z) (or (memq 'ctrl mods) (memq 'super mods))) (undo! win)]
                 [else ((h 'key) win key mods)]))
    'draw (lambda (win w h)
            (for ([s (window-ref win 'strokes)]) (draw-polyline (cddr s) (car s) (cadr s)))
            (when current (draw-polyline current (window-ref win 'color) (window-ref win 'width)))
            (ui-begin! ui)
            (fill-box 0 0 w bar 'bg-2)
            (ui-swatches ui 'color 12 10 palette (window-ref win 'color) (lambda (c) (window-set! win 'color c)))
            (ui-slider ui 'width 278 11 (max 40 (- w 278 170)) (window-ref win 'width) 1 24
                       (lambda (v) (window-set! win 'width v)) 'tip "Width")
            (ui-button ui 'undo (- w 158) 8 70 28 "Undo" (lambda () (undo! win)))
            (ui-button ui 'clear (- w 82) 8 70 28 "Clear" (lambda () (window-set! win 'strokes '())))
            (ui-end! ui w h))))
