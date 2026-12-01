#lang racket/base
;; What a file in #lang racket_world has: Racket, its GUI library and the
;; world's API.
(require racket racket/draw racket/gui/base "../main.rkt")
(provide (all-from-out racket racket/draw racket/gui/base "../main.rkt"))
