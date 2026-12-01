#lang racket_world
;; The smallest app. Copy it to ~/racket_world.d/apps/ while the desktop runs:
;; it is in the launcher within a second.

(define-app (counter) "Counter"
  (open-window "Counter" #:size '(240 . 100)
    #:count 0
    #:draw (lambda (win w h)
             (text-draw-centered 0 0 w h
                                 (number->string (window-ref win 'count 0))
                                 'accent 'big))
    #:mouse-down (lambda (win x y button clicks)
                   (window-set! win 'count (add1 (window-ref win 'count 0))))
    #:key (lambda (win key mods)
            (when (eqv? key #\0) (window-set! win 'count 0)))))
