#lang racket/base
;; demo/widgets: the kit's widgets, to try and to look at a style by.

(require "../apps/common.rkt")
(provide widgets)

(define planets '(("Mercury" 0.39 0) ("Venus" 0.72 0) ("Earth" 1.0 1) ("Mars" 1.52 2) ("Jupiter" 5.2 95)
                  ("Saturn" 9.54 146) ("Uranus" 19.2 28) ("Neptune" 30.1 16)))

(define (widgets-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-box 2 3 20 6 (icon-ink flags 'accent) 3)
    (fill-box 2 11 12 4 (icon-ink flags 'text-faint) 2)
    (fill-circle 18 13 3.4 (icon-ink flags 'green))
    (fill-box 2 17 20 4 (icon-ink flags 'orange) 2)))

(define-app (widgets) "Widgets" 'icon widgets-icon
  (define ui (make-ui))
  (apply open-window "Widgets" 'size '(700 . 500) 'min-size '(460 . 300)
    'page 'controls 'on #t 'off #f 'radio 'b 'seg 'one 'drop 'green 'volume 40 'copies 2
    'name "" 'notes "Text of\nmany lines" 'planet (caddr planets) 'sort '(name . #f) 'node "/" 'dialog #f
    'chips '("red") 'wifi #t 'proxy ""
    'draw (lambda (win w h) (draw ui win w h))
    (ui-handlers ui)))

(define (draw ui win w h)
  (define (val k) (window-ref win k))
  (define (set k) (lambda (v) (window-set! win k v)))
  (define ch (ui-control-height))
  (ui-begin! ui)
  (define th (ui-tabs ui 'tabs 0 4 w '(("Controls" . controls) ("Text" . text) ("Lists" . lists) ("Rows" . rows) ("Charts" . charts))
                      (val 'page) (set 'page)))
  (define y (+ th 18))
  (case (val 'page)
    [(controls)
     (ui-button ui 'plain 20 y 90 ch "Plain" void 'tip "A plain button")
     (ui-button ui 'primary 118 y 90 ch "Primary" (lambda () (notify "Pressed" 'green)) 'primary)
     (ui-button ui 'danger 216 y 90 ch "Danger" (lambda () (window-set! win 'dialog #t)) 'danger)
     (ui-button ui 'quiet 314 y 90 ch "Quiet" void 'quiet)
     (ui-button ui 'pill 412 y 90 ch "Pill" void 'pill)
     (ui-button ui 'disabled 510 y 90 ch "Disabled" void 'disabled #t)
     (define (p n) (+ y (* n (+ ch 12))))
     (ui-linked ui 'align 20 (p 1) ch (list (list 'l "Left" void) (list 'c "Center" void) (list 'r "Right" void)))
     (ui-button ui 'menu 314 (p 1) 120 ch "Menu…"
                (lambda () (ui-open-menu! ui 314 (+ (p 1) ch 2)
                             (list (list "Hello" (lambda () (notify "Hello"))) (list "Can't be had" #f) 'separator
                                   (list "Dialog" (lambda () (window-set! win 'dialog #t)))))))
     (ui-checkbox ui 'on 20 (p 2) 120 ch "Checked" (val 'on) (set 'on))
     (ui-checkbox ui 'off 150 (p 2) 120 ch "Unchecked" (val 'off) (set 'off))
     (ui-toggle ui 'tog 290 (p 2) 120 ch "Toggle" (val 'on) (set 'on))
     (for ([r '(a b c)] [i (in-naturals)])
       (ui-radio ui (list 'radio r) (+ 20 (* i 110)) (p 3) 100 ch (format "Choice ~a" r) (eq? (val 'radio) r)
                 (lambda () (window-set! win 'radio r))))
     (ui-segmented ui 'seg 20 (p 4) 280 ch '(("One" . one) ("Two" . two) ("Three" . three)) (val 'seg) (set 'seg))
     (ui-dropdown ui 'drop 314 (p 4) 180 ch '(("Accent" . accent) ("Green" . green) ("Orange" . orange)) (val 'drop) (set 'drop))
     (ui-slider ui 'vol 20 (p 5) 280 (val 'volume) 0 100 (set 'volume))
     (ui-stepper ui 'copies 314 (p 5) (val 'copies) 1 99 (set 'copies))
     (ui-progress ui 20 (+ 8 (p 6)) 280 8 (/ (val 'volume) 100) (val 'drop))
     (ui-chips ui 'chips 20 (p 7) (- w 40) '("red" "green" "blue" "a longer one") 'selected (val 'chips)
               'on-press (lambda (c) (window-set! win 'chips (if (member c (val 'chips)) (remove c (val 'chips)) (cons c (val 'chips))))))]
    [(text)
     (define end
       (ui-form ui 'form 20 y (min 460 (- w 40))
         (list (list "Name" ch (lambda (x y w) (ui-text-field ui 'name x y w ch (val 'name) (set 'name) 'placeholder "Your name")))
               (list "Secret" ch (lambda (x y w) (ui-text-field ui 'secret x y w ch (val 'name) (set 'name) 'secret #t)))
               (list "Notes" 120 (lambda (x y w) (ui-text-area ui 'notes x y w 120 (val 'notes) (set 'notes) 'font 'mono))))))
     (ui-heading ui 20 (+ end 10) "A heading")
     (ui-paragraph ui 20 (+ end 40) (- w 40)
                   "A paragraph is wrapped to the width it is given, so that a window can be any size and what it says can still be read.")]
    [(lists)
     (define lw (ui-split ui 'split 0 y w (- h y) (* 0.6 w)))
     (define sort-by (val 'sort))
     (define key (case (car sort-by) [(name) car] [(au) cadr] [else caddr]))
     (define rows (let ([l (sort planets (lambda (a b) (if (string? a) (string<? a b) (< a b))) #:key key)])
                    (if (cdr sort-by) (reverse l) l)))
     (ui-table ui 'planets 8 y (- lw 14) (- h y 8) '((name "Planet" 0) (au "AU" 70 right) (moons "Moons" 80 right))
               rows (val 'planet) (set 'planet)
               (lambda (r k cx cy cw ch f) (case k [(name) (car r)] [(au) (~r (cadr r) #:precision '(= 2))] [else (number->string (caddr r))]))
               'sort sort-by 'on-sort (lambda (k) (window-set! win 'sort (cons k (and (eq? k (car sort-by)) (not (cdr sort-by))))))
               'on-open (lambda (r) (notify (car r))))
     (define tree (hash "/" '("/apps" "/looks") "/apps" '("/apps/clock" "/apps/repl") "/looks" '("/looks/mac" "/looks/spine")))
     (ui-tree ui 'tree (+ lw 6) y (- w lw 12) (- h y 8) '((name "Tree" 0)) '("/") (lambda (n) (hash-ref tree n '()))
              (val 'node) (set 'node) (lambda (n k cx cy cw ch f) n))]
    [(rows)
     (ui-scroll ui 'rows 0 y w (- h y)
       (lambda (top)
         (define e
           (ui-rows ui 'net 20 top (- w 40)
             (list (ui-switch-row ui 'wifi "Wi-Fi" (val 'wifi) (set 'wifi) 'subtitle "Connected")
                   (ui-entry-row ui 'proxy "Proxy" (val 'proxy) (set 'proxy))
                   (ui-choice-row ui 'color "Color" '(("Accent" . accent) ("Green" . green) ("Orange" . orange)) (val 'drop) (set 'drop))
                   (list "Details" "A row that is a button" 0 #f 'on-press (lambda () (notify "Details"))))
             'title "Network" 'description "How this machine connects"))
         (define by (+ e 16))
         (define bh (ui-banner ui 'offline 20 by (- w 40) "You are offline" "Retry" (lambda () (notify "Retrying"))))
         (ui-status-page ui 'empty 20 (+ by bh) (- w 40) 220 "∅" "No tasks" "Add a task to see it here"
                         'button (list "Add task" (lambda () (notify "Added" 'green))))
         (+ by bh 230)))]
    [else
     (define cw (- w 40))
     (ui-draw-line-chart 20 y cw 120 '() '((chart-1 1 3 2 5 4 6 5 8 7) (chart-3 2 2 3 3 4 4 6 5 5)))
     (ui-draw-legend 20 (+ y 126) cw 20 '() '((chart-1 . "Reads") (chart-3 . "Writes")))
     (ui-bar-chart ui 'bars 20 (+ y 160) (* 0.6 cw) (max 60 (- h y 180)) '(chart-2 chart-4)
                   '((4 2) (6 1) (3 3) (7 4) (5 2) (8 3)) #:labels '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat")
                   #:press (lambda (i) (notify (format "Bar ~a" i))) #:tip (lambda (i) (format "Bar ~a" i)))
     (ui-draw-pie (+ 20 (* 0.82 cw)) (+ y 160 (/ (max 60 (- h y 180)) 2)) (min 70 (/ (max 60 (- h y 180)) 2))
                  '((chart-1 . 5) (chart-2 . 3) (chart-3 . 2) (chart-4 . 1)))])
  (when (val 'dialog)
    (ui-dialog ui 'dialog "Really?" "This asks a question, over the window. Escape or a press outside says no."
               (list (list "Cancel" (lambda () (window-set! win 'dialog #f)))
                     (list "OK" (lambda () (window-set! win 'dialog #f)) 'primary))
               (lambda () (window-set! win 'dialog #f))))
  (ui-end! ui w h))
