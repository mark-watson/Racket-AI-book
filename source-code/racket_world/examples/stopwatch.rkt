;; An app of plain forms, with no #lang: what it defines belongs to the world,
;; so redefining stopwatch-text at a REPL changes the open window at once.

(define (stopwatch-text ms)
  (define tenths (quotient (exact-round ms) 100))
  (format "~a.~a s" (quotient tenths 10) (remainder tenths 10)))

(define (stopwatch-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-box 10 1.5 4 3 (icon-ink flags 'accent) 1)
    (stroke-circle 12 13.5 8.5 (icon-ink flags 'accent) 2)
    (draw-line 12 13.5 15.5 9.5 (icon-ink flags 'text) 2)))

(define-app (stopwatch) "Stopwatch" #:icon stopwatch-icon
  (define start (now-ms))
  (define stopped #f)
  (open-window "Stopwatch" #:size '(240 . 100)
    #:open window-frame-soon!
    #:frame (lambda (win t)
              (unless stopped
                (invalidate! win)
                (window-frame-soon! win)))
    #:mouse-down (lambda (win x y button clicks)
                   (if stopped
                       (begin (set! start (now-ms)) (set! stopped #f) (window-frame-soon! win))
                       (set! stopped (- (now-ms) start)))
                   (invalidate! win))
    #:draw (lambda (win w h)
             (text-draw-centered 0 0 w h (stopwatch-text (or stopped (- (now-ms) start)))
                                 (if stopped 'green 'text) 'big))))
