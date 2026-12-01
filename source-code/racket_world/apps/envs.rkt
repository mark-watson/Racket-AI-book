#lang racket/base
;; apps/envs: the tree of environments, and what each one defines.

(require "common.rkt")
(provide environments)

(define (envs-icon x y s flags)
  (ui-icon-grid (x y s)
    (draw-line 12 8 6 15 (icon-ink flags 'text-faint) 1.6)
    (draw-line 12 8 18 15 (icon-ink flags 'text-faint) 1.6)
    (fill-circle 12 6 4 (icon-ink flags 'accent))
    (fill-circle 6 17 4 (icon-ink flags 'green))
    (fill-circle 18 17 4 (icon-ink flags 'orange))))

(define (kind-text k)
  (case k
    [(root) "the running world"] [(private) "private: reads the world"]
    [(world) "world: every name, its own defines"] [(pure) "plain Racket"]
    [(sandbox) "a sandbox"] [(module) "inside a module"] [else (format "~a" k)]))

(define-app (environments) "Environments" 'icon envs-icon
  (define ui (make-ui))
  (define win
    (apply open-window "Environments" 'size '(640 . 400) 'min-size '(400 . 220)
      'env "/" 'filter "" 'all #f 'kind 'private
      'draw (lambda (win w h) (envs-draw ui win w h))
      (ui-handlers ui)))
  (on-envs-change! (lambda () (when (window-open? win) (invalidate! win))))
  win)

(define (value-text e n)
  (define ns (env-namespace e))
  (with-handlers ([exn:fail? (lambda (x) "syntax")])
    (define v (namespace-variable-value n #t #f (if (string=? "/" (env-path e)) (world-namespace) ns)))
    (parameterize ([error-print-width 60]) (format "~.s" v))))

(define (envs-draw ui win w h)
  (ui-begin! ui)
  (define path (window-ref win 'env))
  (define e (or (env-find path) (env-find "/")))
  (define top 8)
  (define tools
    (ui-toolbar ui 'tools 8 top (- w 16)
      (list (list 'new "New" (lambda ()
                               (define n (env-make! (window-ref win 'kind)))
                               (window-set! win 'env (env-path n))) 'primary)
            (list 'repl "REPL" (lambda () (app-launch! 'repl (env-path e))) 'tip "(repl path)")
            (list 'drop "Drop" (lambda () (env-drop! e) (window-set! win 'env "/"))
                  'disabled (string=? "/" (env-path e)) 'tip "(env-drop! env)"))))
  (ui-segmented ui 'kind 210 top (max 150 (- w 218)) (ui-control-height)
                (for/list ([k env-kinds]) (cons (string-titlecase (symbol->string k)) k))
                (window-ref win 'kind) (lambda (k) (window-set! win 'kind k)))
  (define y (+ tools 8))
  (define lw (ui-split ui 'split 0 y w (- h y) 200))
  (ui-tree ui 'tree 0 y (- lw 2) (- h y) '((name "Environment" 0))
           (list "/")
           (lambda (p) (if (string=? p "/") (map env-path (cdr (envs))) '()))
           (env-path e) (lambda (p) (window-set! win 'env p))
           (lambda (p key cx cy cw ch flags) p)
           'on-open (lambda (p) (app-launch! 'repl p)))
  (define rx (+ lw 12))
  (define rw (- w lw 20))
  (draw-text rx y (env-path e) 'text 'heading)
  (draw-text rx (+ y 24) (kind-text (env-kind e)) 'text-dim 'ui)
  (define fy (+ y 46))
  (ui-text-field ui 'filter rx fy (- rw 130) (ui-control-height) (window-ref win 'filter)
                 (lambda (s) (window-set! win 'filter s)) 'placeholder "Filter names")
  (ui-checkbox ui 'all (- (+ rx rw) 120) fy 120 (ui-control-height) "All names" (window-ref win 'all)
               (lambda (v) (window-set! win 'all v)))
  (define names
    (for/list ([n (if (window-ref win 'all) (env-names e) (env-own-names e))]
               #:when (string-contains-ci? (symbol->string n) (window-ref win 'filter)))
      n))
  (define ty (+ fy (ui-control-height) 8))
  (if (null? names)
      (ui-status-page ui 'none rx ty rw (- h ty) "∅" "No names of its own" "What you define there shows here")
      (ui-table ui 'names rx ty (- w rx) (- h ty) '((name "Name" 190) (value "Value" 0))
                names (window-ref win 'name) (lambda (n) (window-set! win 'name n))
                (lambda (n key cx cy cw ch flags)
                  (case key [(name) (symbol->string n)] [else (value-text e n)]))))
  (ui-end! ui w h))
