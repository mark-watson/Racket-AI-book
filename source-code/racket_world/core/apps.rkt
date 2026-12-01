#lang racket/base
;; core/apps: an app is a procedure that opens windows, with a name, a title
;; and an icon.

(require (for-syntax racket/base)
         "base.rkt" "theme.rkt" "draw.rkt" "windows.rkt" "world.rkt")
(provide define-app register-app! unregister-app! apps app-launch! app-title
         app-icon app-color app-source app-procedure on-apps-change!
         current-app-source
         draw-app-icon draw-window-icon draw-app-tile ui-icon-grid icon-ink)

(struct entry (name title proc icon source))
(define *apps* '())
(define *hooks* '())
(define (on-apps-change! p) (set! *hooks* (cons p *hooks*)))
(define (changed!) (for ([p (in-list *hooks*)]) (p)))

(define current-app-source (make-parameter #f))   ; the file being loaded

(define (apps) (map entry-name *apps*))
(define (get name)
  (for/first ([a (in-list *apps*)] #:when (eq? (entry-name a) name)) a))
(define (app-title name)
  (define a (get name))
  (if a (entry-title a) (format "~a" (or name "World"))))
(define (app-icon name) (let ([a (get name)]) (and a (entry-icon a))))
(define (app-source name) (let ([a (get name)]) (and a (entry-source a))))
(define (app-procedure name) (let ([a (get name)]) (and a (entry-proc a))))

(define (register-app! name title proc icon)
  (atomically
   (set! *apps* (registry-add *apps*
                              (entry name title proc icon (current-app-source))
                              entry-name)))
  (world-define! name proc)
  (changed!))

(define (unregister-app! name)
  (atomically
   (set! *apps* (filter* (lambda (a) (not (eq? (entry-name a) name))) *apps*)))
  (world-undefine! name)
  (changed!))
(define (filter* ok? l) (for/list ([x (in-list l)] #:when (ok? x)) x))

;; Opens an app as the launcher does. A redefinition at "/" is what opens.
(define (app-launch! name . args)
  (define p (let ([v (world-value name)])
              (if (procedure? v) v (app-procedure name))))
  (unless p (error 'app-launch! "no app named ~s; (apps) lists them" name))
  (with-handlers ([exn:fail? (lambda (e) (report-error! name e) #f)])
    (apply p args)))

;; (define-app (name arg ...) "Title" body ...)
;; (define-app (name arg ...) "Title" 'icon draw body ...)   or #:icon
(define-syntax (define-app stx)
  (syntax-case stx (quote)
    [(_ head title (quote key) i body ...)
     (eq? (syntax-e #'key) 'icon)
     #'(define-app* head title i body ...)]
    [(_ head title kw i body ...)
     (eq? (syntax-e #'kw) '#:icon)
     #'(define-app* head title i body ...)]
    [(_ head title body ...)
     #'(define-app* head title #f body ...)]))
(define-syntax-rule (define-app* (name . args) title icon body ...)
  (begin
    (define (name . args)
      (parameterize ([current-app 'name]) body ...))
    (register-app! 'name title name
                   icon)))

;; --------------------------------------------------------------------- icons

(define app-colors '(accent green orange accent-2 cyan yellow red teal magenta))
(define (app-color name)
  ;; by the order they were registered, so that neighbors differ
  (define i (for/first ([a (in-list *apps*)] [i (in-naturals)]
                        #:when (eq? (entry-name a) name))
              i))
  (resolve-color (list-ref app-colors (modulo (or i 0) (length app-colors)))))

;; Draws in a square 24 units across, at any size.
(define-syntax-rule (ui-icon-grid (x y s) body ...)
  (with-translation (x y)
    (with-scale ((/ s 24.0)) body ...)))
(define (icon-ink flags c)
  (if (or (memq 'dim flags) (memq 'disabled flags)) (alpha c 0.5) c))

;; What an app without an icon gets: a tile with its title's first letter.
(define (draw-app-tile x y s flags name title)
  (define c (icon-ink flags (app-color name)))
  (fill-box x y s s c (* 0.25 s))
  (text-draw-centered x y s s
                      (if (string=? title "") "·"
                          (string (char-upcase (string-ref title 0))))
                      (color-readable-on (app-color name))
                      (font "sans-serif" (max 6 (* 0.6 s)) 'bold)))

(define (draw-app-icon x y s flags name)
  (define i (app-icon name))
  (if i
      (with-handlers ([exn:fail? (lambda (e) (draw-app-tile x y s flags name (app-title name)))])
        (i x y s flags))
      (draw-app-tile x y s flags name (app-title name))))

(define (draw-window-icon win x y s [flags '()])
  (define own (window-ref win 'title-icon))
  (if own
      (own x y s flags)
      (draw-app-icon x y s flags (window-app win))))
