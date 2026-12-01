#lang racket/base
;; apps/monitor: where the world's time and memory go.

(require "common.rkt" "../core/windows.rkt")
(provide monitor)

(define (monitor-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-box 1.5 3 21 18 (icon-ink flags 'bg-0) 3.5)
    (stroke-box 1.5 3 21 18 (icon-ink flags 'green) 1.5 3.5)
    (draw-polyline '((4 . 13) (8 . 13) (10 . 8) (13.5 . 17) (16 . 11) (17.5 . 13) (20 . 13))
                   (icon-ink flags 'green) 1.6)))

(define started (current-inexact-milliseconds))
(define mem-log '())                   ; MB, newest first

(define (ms x) (~r x #:precision '(= 1)))
(define (since t)
  (define s (round->int (/ (- (now-ms) t) 1000)))
  (cond [(< s 60) (format "~as" s)]
        [(< s 3600) (format "~am ~as" (quotient s 60) (remainder s 60))]
        [else (format "~ah ~am" (quotient s 3600) (quotient (remainder s 3600) 60))]))

(define-app (monitor) "Monitor" 'icon monitor-icon
  (define ui (make-ui))
  (define (tick win)
    (when (window-open? win)
      (define mb (/ (current-memory-use) 1048576.0))
      (set! mem-log (let ([l (cons mb mem-log)]) (if (> (length l) 120) (take l 120) l)))
      (invalidate! win)
      (after 500 (lambda () (tick win)))))
  (apply open-window "Monitor" 'size '(640 . 440) 'min-size '(420 . 260)
    'page 'overview 'selected #f 'open tick
    'draw (lambda (win w h) (monitor-draw ui win w h))
    (ui-handlers ui)))

(define (monitor-draw ui win w h)
  (ui-begin! ui)
  (define th (ui-tabs ui 'tabs 0 4 w '(("Overview" . overview) ("Frames" . frames) ("Windows" . windows)
                                       ("Processes" . procs) ("Errors" . errors))
                      (window-ref win 'page) (lambda (v) (window-set! win 'page v))))
  (define y (+ th 14))
  (define bh (- h y 10))
  (case (window-ref win 'page)
    [(overview) (overview ui win 16 y (- w 32) bh)]
    [(frames) (frames ui win 16 y (- w 32) bh)]
    [(windows) (window-table ui win 8 y (- w 16) bh)]
    [(procs) (proc-table ui win 8 y (- w 16) bh)]
    [else (errors ui win 8 y (- w 16) bh)])
  (ui-end! ui w h))

(define (overview ui win x y w h)
  (define log (frame-log))
  (define recent (if (> (length log) 60) (take log 60) log))
  (define facts
    (list (cons "Up for" (since started))
          (cons "Racket" (format "~a ~a, ~a ~a" (version) (system-type 'vm) (system-type 'os) (system-type 'arch)))
          (cons "Screen" (format "~a × ~a" (screen-w) (screen-h)))
          (cons "Style" (format "~a, ~a" (style-title (current-style)) (palette-title (theme 'palette))))
          (cons "Windows" (format "~a open" (length (windows))))
          (cons "Apps" (format "~a" (length (apps))))
          (cons "Last frame" (if (null? log) "—" (format "~a ms" (ms (cadr (car log))))))
          (cons "Collections" (format "~a ms in all" (current-gc-milliseconds)))
          (cons "Last error" (if (null? (recent-errors)) "none"
                                 (format "~a" (err-who (car (recent-errors))))))))
  (define lw (+ 20 (text-widest (map car facts) 'ui)))
  (define rh (+ 6 (font-line-height 'ui)))
  (for ([f facts] [i (in-naturals)])
    (draw-text x (+ y (* i rh)) (car f) 'text-faint 'ui)
    (draw-text (+ x lw) (+ y (* i rh)) (text-fit (cdr f) (- w lw) 'ui) 'text 'ui))
  (define cy (+ y (* rh (length facts)) 14))
  (define ch (max 40 (- h (- cy y) 34)))
  (define half (/ (- w 20) 2))
  (draw-text x cy "Memory, MB" 'text-dim 'ui-small)
  (ui-draw-line-chart x (+ cy 18) half (- ch 10) '() (list (cons 'chart-1 (reverse mem-log))))
  (draw-text (+ x half 20) cy "Frames, ms" 'text-dim 'ui-small)
  (ui-draw-line-chart (+ x half 20) (+ cy 18) half (- ch 10) '()
                      (list (cons 'chart-2 (reverse (map cadr recent)))))
  (ui-button ui 'gc (+ x (- w 130)) y 130 (ui-control-height) "Collect garbage"
             (lambda () (collect-garbage)) 'tip "(collect-garbage)"))

(define (frames ui win x y w h)
  (define log (frame-log))
  (define n (min 90 (length log)))
  (define shown (reverse (take log n)))
  (define sel (window-ref win 'selected))
  (define ch (* 0.55 h))
  (define (of f ok?) (for/sum ([c (caddr f)] #:when (ok? (car c))) (cdr c)))
  (define bars
    (for/list ([f shown])
      (list (of f number?)
            (of f (lambda (k) (eq? k 'desktop)))
            (of f (lambda (k) (and (symbol? k) (not (eq? k 'desktop))))))))
  (ui-bar-chart ui 'frames x y w ch '(chart-1 chart-4 chart-3) bars
                #:max (max 16.7 (apply max 1 (map (lambda (b) (apply + b)) bars)))
                #:press (lambda (i) (window-set! win 'selected (list-ref shown i)))
                #:tip (lambda (i) (format "~a ms" (ms (cadr (list-ref shown i))))))
  (ui-draw-legend x (+ y ch 6) w 18 '()
                  '((chart-1 . "Windows") (chart-4 . "Wallpaper") (chart-3 . "Bars, menus, toasts")))
  (define f (or sel (and (pair? shown) (last shown))))
  (when f
    (define y0 (+ y ch 30))
    (draw-text x y0 (format "~a frame: ~a ms" (if sel "The chosen" "The last") (ms (cadr f))) 'text 'ui-bold)
    (for ([c (sort (caddr f) > #:key cdr)] [i (in-naturals)])
      (define ry (+ y0 22 (* i 18)))
      (when (< ry (+ y h -10))
        (define who (if (number? (car c))
                        (let ([win (find-window (car c))]) (if win (window-title win) (format "window ~a" (car c))))
                        (symbol->string (car c))))
        (draw-text x ry (text-fit who 180 'ui-small) 'text-dim 'ui-small)
        (ui-progress ui (+ x 190) (+ ry 4) (- w 260) 7 (/ (cdr c) (max 0.01 (cadr f))))
        (text-draw-right x ry w (format "~a ms" (ms (cdr c))) 'text 'ui-small)))))

(define (window-table ui win x y w h)
  (ui-table ui 'windows x y w h
            '((title "Window" 0) (app "App" 100) (size "Size" 100 right)
              (draw "Last draw" 90 right) (cost "In all" 90 right))
            (windows) (window-ref win 'row)
            (lambda (r) (window-set! win 'row r))
            (lambda (r key cx cy cw ch flags)
              (case key
                [(title) (window-title r)]
                [(app) (format "~a" (or (window-app r) "—"))]
                [(size) (format "~a × ~a" (window-w r) (window-h r))]
                [(draw) (format "~a ms" (ms (window-draw-ms r)))]
                [else (format "~a s" (~r (/ (window-cost r) 1000) #:precision '(= 2)))]))
            'on-open focus-window!
            'on-menu (lambda (r mx my)
                       (ui-open-menu! ui mx my
                         (list (list "Focus" (lambda () (focus-window! r)))
                               (list "Close" (lambda () (close-window! r))))))))

(define (proc-table ui win x y w h)
  (define ps (procs))
  (if (null? ps)
      (ui-status-page ui 'none x y w h "λ" "Nothing runs" "What a REPL runs, and (spawn name thunk), show here")
      (ui-table ui 'procs x y w h
                '((id "#" 40 right) (name "Process" 0) (state "State" 90) (cpu "CPU" 90 right) (age "For" 90 right)
                  (kill "" 70))
                ps (window-ref win 'prow) (lambda (p) (window-set! win 'prow p))
                (lambda (p key cx cy cw ch flags)
                  (case key
                    [(id) (number->string (proc-id p))]
                    [(name) (proc-name p)]
                    [(state) (format "~a" (proc-state p))]
                    [(cpu) (format "~a ms" (proc-cpu-ms p))]
                    [(age) (since (proc-started p))]
                    [else (ui-button ui (list 'kill (proc-id p)) (+ cx 4) (+ cy 2) (- cw 8) (- ch 4) "Kill"
                                     (lambda () (kill! p)) 'danger)
                          #f])))))

(define (errors ui win x y w h)
  (define es (recent-errors))
  (cond
    [(null? es) (ui-status-page ui 'fine x y w h "✓" "No errors" "What goes wrong in the world shows here")]
    [else
     (define sel (or (window-ref win 'err) (car es)))
     (define th (* 0.45 h))
     (ui-table ui 'errors x y w th '((time "Time" 80) (who "Where" 150) (what "What" 0))
               es sel (lambda (e) (window-set! win 'err e))
               (lambda (e key cx cy cw ch flags)
                 (case key
                   [(time) (let ([d (seconds->date (err-time e))])
                             (format "~a:~a:~a" (date-hour d) (~r (date-minute d) #:min-width 2 #:pad-string "0")
                                     (~r (date-second d) #:min-width 2 #:pad-string "0")))]
                   [(who) (format "~a" (err-who e))]
                   [else (car (exn->lines (err-exn e) 0))])))
     (ui-scroll ui 'trace x (+ y th 8) w (- h th 8)
       (lambda (top)
         (for/fold ([ty top]) ([l (append* (map (lambda (l) (text-wrap l (- w 24) 'mono-small))
                                                (exn->lines (err-exn sel) 14)))])
           (draw-text (+ x 8) ty l 'text-dim 'mono-small)
           (+ ty 2 (font-line-height 'mono-small)))))
     (ui-button ui 'clear (- (+ x w) 84) (- (+ y h) 34) 76 (ui-control-height) "Clear" clear-errors!)]))
