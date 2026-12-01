#lang info
(define collection "racket_world")
(define deps '("base" "gui-lib" "draw-lib" "sandbox-lib" "syntax-color-lib"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "A Lisp Machine-style desktop, live, in Racket")
(define license 'MIT)
(define compile-omit-paths '("examples"))
