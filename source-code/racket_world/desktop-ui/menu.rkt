#lang racket/base
;; desktop-ui/menu: the one menu that can be open, over everything. Entries
;; are (label thunk [icon]), where a thunk of #f shows faint and icon is
;; (lambda (x y s flags) ...), or 'separator. With a filter, typing narrows
;; the entries.

(require racket/list
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt"
         "../core/world.rkt" "../core/apps.rkt")
(provide open-menu! close-menu! menu-open? open-window-menu! menu-title-open
         draw-menu draw-menu* (struct-out menu) current-menu menu-shown)

(struct menu (x y w title entries filter? [typed #:mutable] [sel #:mutable]
                [top #:mutable]))
(define *menu* #f)
(define (current-menu) *menu*)
(define (menu-open?) (and *menu* #t))
(define (menu-title-open) (and *menu* (menu-title *menu*)))

(define (open-menu! x y entries #:filter? [filter? #f] #:title [title #f]
                    #:width [width 0] #:above? [above? #f])
  (define labels (map car (filter pair? entries)))
  (define icons? (ormap (lambda (e) (and (pair? e) (> (length e) 2) (caddr e))) entries))
  (define w (max width 130 (+ 32 (if icons? 26 0) (text-widest labels 'ui))))
  (define m (menu x y w title entries filter? "" (if filter? 0 #f) 0))
  (define h (min (menu-height m) (- (screen-h) 8)))
  (define y1 (if above? (- y h) y))
  (set! *menu*
        (struct-copy menu m
                     [x (clamp x 2 (max 2 (- (screen-w) w 2)))]
                     [y (clamp y1 2 (max 2 (- (screen-h) h 2)))]))
  (surface-grab! 'menu)
  (request-redraw!))

(define (close-menu!)
  (when *menu*
    (set! *menu* #f)
    (surface-grab! #f)
    (request-redraw!)))

(define (entry-h) (+ 9 (ceil->int (font-line-height 'ui))))
(define (sep-h) 9)
(define (head-h m) (if (menu-filter? m) (+ 8 (entry-h)) 0))

;; The entries that match what is typed.
(define (menu-shown m)
  (if (string=? (menu-typed m) "")
      (menu-entries m)
      (filter (lambda (e) (and (pair? e) (string-contains-ci? (car e) (menu-typed m))))
              (menu-entries m))))

(define (menu-height m)
  (+ 10 (head-h m)
     (for/sum ([e (in-list (menu-shown m))]) (if (pair? e) (entry-h) (sep-h)))))
(define (view-h m) (min (menu-height m) (- (screen-h) (menu-y m) 4)))

;; ((i x y w h) ...)
(define (menu-areas m)
  (define-values (y out)
    (for/fold ([y (- (+ (menu-y m) 5 (head-h m)) (menu-top m))] [out '()])
              ([e (in-list (menu-shown m))] [i (in-naturals)])
      (define h (if (pair? e) (entry-h) (sep-h)))
      (values (+ y h) (cons (list i (menu-x m) y (menu-w m) h) out))))
  (reverse out))

(define-part (draw-menu draw-menu* m areas sel)
  (define x (menu-x m)) (define y (menu-y m))
  (define w (menu-w m)) (define h (view-h m))
  (define r (min 9 (theme 'corner-radius)))
  (draw-shadow x y w h r 18 0.45)
  (fill-box x y w h 'popup-bg r)
  (stroke-box x y w h (alpha 'text 0.16) 1 r)
  (when (menu-filter? m)
    (define fh (entry-h))
    (fill-box (+ x 6) (+ y 6) (- w 12) fh 'field-bg 6)
    (stroke-box (+ x 6) (+ y 6) (- w 12) fh (alpha 'accent 0.6) 1 6)
    (define ty (+ y 6 (/ (- fh (font-line-height 'ui)) 2)))
    (define end (if (string=? (menu-typed m) "")
                    (begin (draw-text (+ x 16) ty "Type to filter" 'text-faint 'ui) (+ x 16))
                    (draw-text (+ x 16) ty (menu-typed m) 'text 'ui)))
    (fill-box end (+ ty 1) 1.5 (- (font-line-height 'ui) 2) 'accent))
  (with-clip (x (+ y (head-h m) 2) w (- h (head-h m) 4))
    (for ([e (in-list (menu-shown m))] [a (in-list areas)])
      (apply (lambda (i ax ay aw ah)
               (cond
                 [(not (pair? e)) (fill-box (+ ax 10) (+ ay 4) (- aw 20) 1 (alpha 'text 0.14))]
                 [else
                  (define on? (and (eqv? i sel) (cadr e)))
                  (define icon (and (> (length e) 2) (caddr e)))
                  (when on? (fill-box (+ ax 5) ay (- aw 10) ah 'accent 5))
                  (when icon (icon (+ ax 12) (+ ay (/ (- ah 18) 2)) 18 '()))
                  (define icons? (ormap (lambda (e) (and (pair? e) (> (length e) 2) (caddr e)))
                                        (menu-entries m)))
                  (draw-text (+ ax (if icons? 38 14)) (+ ay (/ (- ah (font-line-height 'ui)) 2))
                             (text-fit (car e) (- aw 24 (if icons? 24 0)) 'ui)
                             (cond [on? 'accent-ink] [(cadr e) 'text] [else 'text-faint]) 'ui)]))
             a))))

(define (entry-at m x y)
  (for/first ([a (in-list (menu-areas m))]
              #:when (and (>= x (cadr a)) (< x (+ (cadr a) (cadddr a)))
                          (>= y (max (caddr a) (+ (menu-y m) (head-h m))))
                          (< y (+ (caddr a) (list-ref a 4)))))
    (car a)))

(define (choose! m i)
  (define es (menu-shown m))
  (define e (and i (< i (length es)) (list-ref es i)))
  (when (and (pair? e) (cadr e))
    (close-menu!)
    ((cadr e))))

(define (step! m d)
  (define es (menu-shown m))
  (define n (length es))
  (when (> n 0)
    (let loop ([i (if (menu-sel m) (modulo (+ (menu-sel m) d) n) (if (> d 0) 0 (sub1 n)))] [k 0])
      (define e (list-ref es i))
      (if (or (and (pair? e) (cadr e)) (> k n))
          (let ()
            (set-menu-sel! m i)
            (define a (list-ref (menu-areas m) i))
            (define bottom (+ (menu-y m) (view-h m) -5))
            (define top (+ (menu-y m) (head-h m) 5))
            (cond [(> (+ (caddr a) (list-ref a 4)) bottom)
                   (set-menu-top! m (+ (menu-top m) (- (+ (caddr a) (list-ref a 4)) bottom)))]
                  [(< (caddr a) top) (set-menu-top! m (max 0 (- (menu-top m) (- top (caddr a)))))]))
          (loop (modulo (+ i d) n) (add1 k)))))
  (request-redraw!))

(define (retype! m s)
  (set-menu-typed! m s)
  (set-menu-top! m 0)
  (set-menu-sel! m 0)
  (request-redraw!))

(register-surface! 'menu 100
  #:draw (lambda (w h) (when *menu* (draw-menu *menu* (menu-areas *menu*) (menu-sel *menu*))))
  #:hit (lambda (x y)
          (define m *menu*)
          (and m
               (if (and (>= x (menu-x m)) (< x (+ (menu-x m) (menu-w m)))
                        (>= y (menu-y m)) (< y (+ (menu-y m) (view-h m))))
                   'inside
                   'outside)))
  #:event (lambda (ev what)
            (define m *menu*)
            (when m
              (case (car ev)
                [(move)
                 (when (eq? what 'inside)
                   (define i (entry-at m (cadr ev) (caddr ev)))
                   (when (and i (not (eqv? i (menu-sel m))))
                     (set-menu-sel! m i)
                     (request-redraw!)))]
                [(down) (when (eq? what 'outside) (close-menu!))]
                [(up)
                 (when (eq? what 'inside) (choose! m (entry-at m (cadr ev) (caddr ev))))]
                [(wheel)
                 (set-menu-top! m (clamp (- (menu-top m) (* 24 (caddr ev))) 0
                                         (max 0 (- (menu-height m) (view-h m)))))
                 (request-redraw!)])))
  #:key (lambda (ev)
          (define m *menu*)
          (cond
            [(not m) #f]
            [(eq? (car ev) 'key)
             (case (cadr ev)
               [(escape) (close-menu!) #t]
               [(f1) #f]
               [(up) (step! m -1) #t]
               [(down tab) (step! m 1) #t]
               [(return) (choose! m (menu-sel m)) #t]
               [(backspace)
                (define s (menu-typed m))
                (when (> (string-length s) 0)
                  (retype! m (substring s 0 (sub1 (string-length s)))))
                #t]
               [else #f])]
            [else (when (menu-filter? m)
                    (retype! m (string-append (menu-typed m) (cadr ev))))
                  #t])))

;; ------------------------------------------------------------- a window's menu

(define (open-window-menu! win x y #:above? [above? #f])
  (define (act k) (lambda () (window-action! win k)))
  (open-menu! x y #:above? above?
    (list (list (if (maximized? win) "Restore" "Maximize") (act 'maximize))
          (list "Minimize" (act 'minimize))
          (list (if (shaded? win) "Unshade" "Shade") (act 'shade))
          (list "Send to back" (act 'lower))
          'separator
          (list "Bind to $w" (lambda ()
                               (world-define! '$w win)
                               ((world-value 'notify void) "$w is this window")))
          'separator
          (list "Close" (act 'close)))))
