#lang racket/base
;; The demos. What each one exports is the world's.
(require "life.rkt" "boids.rkt" "sketch.rkt" "springies.rkt" "rings.rkt" "widgets.rkt")
(provide (all-from-out "life.rkt" "boids.rkt" "sketch.rkt" "springies.rkt" "rings.rkt" "widgets.rkt"))
