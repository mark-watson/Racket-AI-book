#lang racket_world
;; Any Racket library works in an app: here the plot library draws into the
;; window. Drag sideways to change the frequency.

(require plot/no-gui)

(define-app (sine-plot) "Plot"
  (define freq 1.0)
  (define bitmap #f)
  (define key #f)
  (open-window "Plot" #:size '(460 . 320) #:min-size '(200 . 160)
    #:mouse-move (lambda (win x y)
                   (when (memq 'left (buttons-down))
                     (set! freq (/ (max 10 x) 100.0))
                     (invalidate! win)))
    #:draw (lambda (win w h)
             (define k (list w h freq))
             (unless (equal? k key)
               (set! key k)
               (set! bitmap
                     (plot-bitmap (function (lambda (x) (sin (* freq x))) -10 10)
                                  #:width w #:height h
                                  #:title (format "sin(~a x)" freq)
                                  #:x-label #f #:y-label #f)))
             (draw-image bitmap 0 0))))
