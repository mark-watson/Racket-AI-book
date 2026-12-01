#lang racket/base
;; desktop-ui/bars: the desktop itself (its wallpaper), the top bar with the
;; status segments, and the taskbar.

(require racket/list racket/class racket/draw racket/date
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt"
         "../core/world.rkt" "../core/apps.rkt"
         "menu.rkt" "launcher.rkt")
(provide draw-wallpaper draw-wallpaper* draw-topbar draw-topbar* draw-taskbar
         draw-taskbar* add-status-segment! remove-status-segment! status-segments
         start-status!)

;; ----------------------------------------------------------------- the desktop

(define-part (draw-wallpaper draw-wallpaper* w h)
  ((wallpaper-proc (theme 'wallpaper)) 0 0 w h (theme 'desktop-top) (theme 'desktop-bottom))
  (define size (max 15 (* 1.4 (theme 'ui-font-size))))
  (define f (font "sans-serif" size 'bold))
  (define s "R A C K E T   W O R L D")
  (draw-text (/ (- w (text-width s f)) 2) (* 0.72 h) s (alpha 'watermark 0.08) f))

(define paper #f)                      ; the wallpaper's bitmap
(define paper-key #f)

(define (draw-desktop w h)
  ;; drawn again when the look, the size or the procedure changes
  (define key (list w h (theme-generation) (world-value 'draw-wallpaper) (backing-scale)))
  (unless (equal? key paper-key)
    (set! paper (make-bitmap (max 1 (round->int w)) (max 1 (round->int h)) #f
                             #:backing-scale (backing-scale)))
    (set! paper-key key)
    (call-with-dc (new bitmap-dc% [bitmap paper])
                  (lambda ()
                    (fill-box 0 0 w h 'desktop-top)
                    (draw-wallpaper w h))))
  (send (current-draw-dc) draw-bitmap paper 0 0))

(register-surface! 'desktop -10
  #:draw draw-desktop
  #:hit (lambda (x y) 'desktop)
  #:event (lambda (ev what)
            (when (eq? (car ev) 'down)
              (when (eq? (cadddr ev) 'right)
                (open-launcher! (cadr ev) (caddr ev))))))

;; -------------------------------------------------------------- status segments

(define *segments* '())                ; ((name . thunk) ...)
(define (add-status-segment! name thunk)
  (set! *segments* (registry-add *segments* (cons name thunk) car))
  (request-redraw!))
(define (remove-status-segment! name)
  (set! *segments* (filter (lambda (s) (not (eq? (car s) name))) *segments*))
  (request-redraw!))
(define (status-segments)
  (for/list ([s (in-list *segments*)])
    (cons (car s) (with-handlers ([exn:fail? (lambda (e) "error")])
                    (format "~a" ((cdr s)))))))

(add-status-segment! 'procs
  (lambda ()
    (define n (length (procs)))
    (if (= n 0) "" (format "~a running" n))))
(add-status-segment! 'memory
  (lambda () (format "heap ~a MB" (~1 (/ (current-memory-use) 1048576.0)))))
(add-status-segment! 'clock
  (lambda ()
    (define d (current-date))
    (format "~a ~a ~a   ~a:~a:~a"
            (vector-ref #("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat") (date-week-day d))
            (date-day d)
            (vector-ref #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")
                        (sub1 (date-month d)))
            (pad2 (date-hour d)) (pad2 (date-minute d)) (pad2 (date-second d)))))

(define (start-status!)
  (let tick ()
    (request-redraw!)
    (after (- 1010 (modulo (round->int (now-ms)) 1000)) tick)))

;; ------------------------------------------------------------------- the top bar

(define (ty y h f) (+ y (/ (- h (font-line-height f)) 2)))

(define (launcher-width) (+ 24 (text-width "λ Racket World" 'ui-bold)))

(define-part (draw-topbar draw-topbar* w h open? doc status)
  (fill-box 0 0 w h 'panel)
  (fill-box 0 (- h 1) w 1 (alpha 'text 0.12))
  (when open? (fill-box 4 3 (launcher-width) (- h 6) 'panel-hover 5))
  (draw-text 16 (ty 0 h 'ui-bold) "λ Racket World" 'accent 'ui-bold)
  (define win (focused-window))
  (when win
    (draw-text (+ 24 (launcher-width)) (ty 0 h 'ui-bold)
               (text-fit (window-title win) (* 0.3 w) 'ui-bold) 'panel-text 'ui-bold))
  (for/fold ([x (- w 14)])
            ([s (in-list (reverse (filter (lambda (s) (not (string=? (cdr s) ""))) status)))]
             [i (in-naturals)])
    (define tw (text-width (cdr s) 'ui))
    (when (> i 0)
      (draw-text (- x 13) (ty 0 h 'ui) "·" 'panel-dim 'ui))
    (define sx (- x tw (if (> i 0) 24 0)))
    (draw-text sx (ty 0 h 'ui) (cdr s) 'panel-text 'ui)
    sx))

(register-surface! 'topbar 10
  #:draw (lambda (w h)
           (define th (theme 'topbar-height))
           (when (> th 0)
             (draw-topbar w th (launcher-open?) (mouse-doc) (status-segments))))
  #:hit (lambda (x y)
          (and (< y (theme 'topbar-height))
               (if (< x (+ 8 (launcher-width))) 'launcher 'bar)))
  #:event (lambda (ev what)
            (when (and (eq? (car ev) 'down) (eq? what 'launcher))
              (open-launcher! 6 (+ 2 (theme 'topbar-height))))))

;; -------------------------------------------------------------------- the taskbar

(define hint "F1 apps  ·  Ctrl+Tab switch  ·  right-click desktop")

;; In the order they were opened: ((win x y w h) ...)
(define (task-areas w h)
  (define ws (sort (filter (lambda (w) (not (window-owner w))) (windows)) < #:key window-id))
  (define lead (if (> (theme 'topbar-height) 0) 10 46))
  (define room (- w lead 20))
  (define tw (min 210 (if (null? ws) 210 (max 44 (/ room (length ws))))))
  (define y (- (screen-h) h))
  (for/list ([win (in-list ws)] [i (in-naturals)])
    (list win (+ lead (* i tw)) (+ y 4) (- tw 6) (- h 8))))

(define (pointer-in? a)
  (and (>= (pointer-x) (cadr a)) (< (pointer-x) (+ (cadr a) (cadddr a)))
       (>= (pointer-y) (caddr a)) (< (pointer-y) (+ (caddr a) (list-ref a 4)))))

(define-part (draw-taskbar draw-taskbar* w h areas hint)
  (define y (- (screen-h) h))
  (fill-box 0 y w h 'panel)
  (fill-box 0 y w 1 (alpha 'text 0.12))
  (when (= 0 (theme 'topbar-height))
    (text-draw-centered 4 y 38 h "λ" 'accent 'heading))
  (define end (for/fold ([e 0]) ([a (in-list areas)]) (max e (+ (cadr a) (cadddr a)))))
  (define right (if (= 0 (theme 'topbar-height))
                    (cdr (or (assq 'clock (status-segments)) '(x . "")))
                    hint))
  (when (> (- w end 40) (text-width right 'ui-small))
    (text-draw-right 0 (ty y h 'ui-small) (- w 16) right 'panel-dim 'ui-small))
  (for ([a (in-list areas)])
    (apply (lambda (win ax ay aw ah)
             (define on? (and (eq? win (focused-window)) (not (window-minimized? win))))
             (when (or on? (pointer-in? a))
               (fill-box ax ay aw ah (if on? 'panel-hover (alpha 'panel-hover 0.5)) 6))
             (when on? (fill-box (+ ax 12) (+ ay ah -2) (- aw 24) 2.5 'accent 1))
             (define flags (if (window-minimized? win) '(dim) '()))
             (draw-window-icon win (+ ax 9) (+ ay (/ (- ah 18) 2)) 18 flags)
             (draw-text (+ ax 35) (ty ay ah 'ui) (text-fit (window-title win) (- aw 44) 'ui)
                        (if (window-minimized? win) 'panel-dim 'panel-text) 'ui))
           a)))

(register-surface! 'taskbar 10
  #:draw (lambda (w h)
           (define th (theme 'taskbar-height))
           (when (> th 0) (draw-taskbar w th (task-areas w th) hint)))
  #:hit (lambda (x y)
          (define th (theme 'taskbar-height))
          (and (> y (- (screen-h) th))
               (or (for/first ([a (in-list (task-areas (screen-w) th))]
                               #:when (and (>= x (cadr a)) (< x (+ (cadr a) (cadddr a)))))
                     (car a))
                   (if (and (= 0 (theme 'topbar-height)) (< x 44)) 'launcher 'bar))))
  #:event (lambda (ev what)
            (case (car ev)
              [(move) (request-redraw!)]
              [(down)
               (cond
                 [(eq? what 'launcher)
                  (open-launcher! 4 (- (screen-h) (theme 'taskbar-height) 2) #:above? #t)]
                 [(not (window? what)) (void)]
                 [(eq? (cadddr ev) 'right)
                  (open-window-menu! what (cadr ev)
                                     (- (screen-h) (theme 'taskbar-height) 2) #:above? #t)]
                 [(and (eq? what (focused-window)) (not (window-minimized? what)))
                  (minimize-window! what)]
                 [else (focus-window! what)])])))
