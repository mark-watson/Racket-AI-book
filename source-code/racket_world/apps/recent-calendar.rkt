#lang racket/base
;; apps/recent-calendar: recent and upcoming calendar events from the Mac,
;; over iMCP (MCP/mac.rkt). A week back, a week ahead, grouped by day.

(require "common.rkt" "../MCP/mac.rkt")
(provide recent-calendar)

(define (cal-icon x y s flags)
  (ui-icon-grid (x y s)
                (stroke-box 3 4 18 17 (icon-ink flags 'red) 2 3)
                (fill-box 3 4 18 5 (icon-ink flags 'red) 0)
                (draw-line 8 2 8 7 (icon-ink flags 'text-dim) 2)
                (draw-line 16 2 16 7 (icon-ink flags 'text-dim) 2)
                (fill-circle 9 14 1.6 (icon-ink flags 'text))
                (fill-circle 14 14 1.6 (icon-ink flags 'text))
                (fill-circle 9 18 1.6 (icon-ink flags 'text-faint))))

(define-app (recent-calendar) "Calendar" 'icon cal-icon
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (define (refresh win)
    (window-set! win 'events #f)
    (window-set! win 'error #f)
    (invalidate! win)
    (after 0
           (lambda ()
             (with-handlers ([exn:fail? (lambda (exn) (window-set! win 'error (exn-message exn)))])
               (window-set! win 'events (mac-events 7 7)))
             (when (window-open? win) (invalidate! win)))))
  (apply open-window "Calendar" 'size '(620 . 500) 'min-size '(420 . 260)
         'events #f 'error #f
         'open refresh
         'draw (lambda (win w h) (cal-draw ui win refresh w h))
         handlers))

(define (cal-draw ui win refresh w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'refresh 10 10 84 ch "Refresh" (lambda () (refresh win)) 'tip "fetch from the Mac")
  (ui-button ui 'today (- w 94) 10 84 ch "Today"
             (lambda () (ui-scroll-to! ui 'list 0)) 'tip "scroll to the top")
  (define err (window-ref win 'error))
  (define events (window-ref win 'events))
  (cond
    [err (draw-text 10 (+ 24 ch) (text-fit (string-append "Error: " err) (- w 20) 'ui) 'red 'ui)]
    [(not events) (draw-text 10 (+ 24 ch) "Loading…" 'text-faint 'ui)]
    [(null? events) (draw-text 10 (+ 24 ch) "Nothing on the calendar this week." 'text-faint 'ui)]
    [else
      (ui-scroll ui 'list 0 (+ ch 20) w (- h ch 20)
                 (lambda (top)
                   (define today (day-midnight (current-seconds)))
                   (for/fold ([y top]) ([day (in-list (cal-days events))])
                     (define evs (cdr day))
                     (define today? (= (car day) today))
                     (draw-text 14 y (fmt-heading (car day))
                                (if today? 'accent 'text-dim) 'ui-bold)
                     (for/fold ([y (+ y (+ 8 (font-line-height 'ui)))]) ([e (in-list evs)])
                       (cal-row e 14 y (- w 28))
                       (+ y row-h)))))])
  (ui-end! ui w h))

;; ((epoch event ...) ...) grouped and sorted by day.
(define (cal-days events)
  (define (ev-sec e) (iso->seconds (hash-ref e 'when #f)))
  (define timed (filter ev-sec events))
  (define undated (filter (lambda (e) (not (ev-sec e))) events))
  (define today (day-midnight (current-seconds)))
  (define buckets (make-hasheqv))
  (for ([e (in-list timed)])
    (define t (day-midnight (ev-sec e)))
    (hash-set! buckets t (cons e (hash-ref buckets t '()))))
  (when (pair? undated)
    (hash-set! buckets today (append undated (hash-ref buckets today '()))))
  (sort (for/list ([(t evs) (in-hash buckets)])
          (cons t (sort evs < #:key (lambda (e) (or (ev-sec e) 0)))))
        < #:key car))

(define row-h 30)

(define (cal-row e x y w)
  (define when-str (hash-ref e 'when #f))
  (define t (and when-str (iso->seconds when-str)))
  (draw-text x y (if (hash-ref e 'all-day)
                     "all-day"
                     (if t (fmt-time t) "--:--"))
             (if (hash-ref e 'all-day) 'text-dim 'accent) 'ui-small)
  (define tx (+ x 64))
  (define tw (max 60 (- (+ x w) tx 130)))
  (draw-text tx y (text-fit (hash-ref e 'title) tw 'ui) 'text 'ui)
  (when (> (string-length (hash-ref e 'calendar)) 0)
    (text-draw-right tx y (- (+ x w) tx)
                     (text-fit (hash-ref e 'calendar) 120 'ui-small) 'text-faint 'ui-small)))