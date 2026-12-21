#lang racket/base
;; apps/reminders: live Reminders from the Mac, over iMCP (MCP/mac.rkt).
;; Click a reminder to complete it; click a done one to reopen it.

(require "common.rkt" "../MCP/mac.rkt")
(provide reminders)

(define (reminders-icon x y s flags)
  (ui-icon-grid (x y s)
                (stroke-circle 12 12 9 (icon-ink flags 'accent) 2)
                (draw-line 8 12 11 15 (icon-ink flags 'accent) 2)
                (draw-line 11 15 16 9 (icon-ink flags 'accent) 2)))

(define (sorted-reminders)
  (sort (mac-reminders)
        (lambda (a b)
          (define da (hash-ref a 'done))
          (define db (hash-ref b 'done))
          (define wa (hash-ref a 'when))
          (define wb (hash-ref b 'when))
          (cond [(not (eq? da db)) (not da)] ; open first
                [(and wa wb)
                 (if (string=? wa wb)
                     (string<? (hash-ref a 'title) (hash-ref b 'title))
                     (string<? wa wb))]
                [wa #t] ; dated first
                [wb #f]
                [else (string<? (hash-ref a 'title) (hash-ref b 'title))]))))

;; ((list-name item ...) ...) in sorted-list order.
(define (by-list items)
  (define (list-of r)
    (define l (hash-ref r 'list #f))
    (if (and (string? l) (not (string=? l ""))) l "Reminders"))
  (for/list ([name (in-list (sort (remove-duplicates (map list-of items) equal?) string<?))])
    (cons name (filter (lambda (r) (equal? name (list-of r))) items))))

(define-app (reminders) "Reminders" 'icon reminders-icon
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (define (refresh win)
    (window-set! win 'items #f)
    (window-set! win 'error #f)
    (invalidate! win)
    (after 0
           (lambda ()
             (with-handlers ([exn:fail? (lambda (exn) (window-set! win 'error (exn-message exn)))])
               (window-set! win 'items (sorted-reminders)))
             (when (window-open? win) (invalidate! win)))))
  (apply open-window "Reminders" 'size '(560 . 480) 'min-size '(380 . 240)
         'items #f 'error #f
         'open refresh
         'draw (lambda (win w h) (reminders-draw ui win refresh w h))
         handlers))

(define row-h 32)

(define (reminders-draw ui win refresh w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'refresh 10 10 84 ch "Refresh" (lambda () (refresh win)) 'tip "fetch from the Mac")
  (define err (window-ref win 'error))
  (define items (window-ref win 'items))
  (cond
    [err (draw-text 10 (+ 24 ch) (text-fit (string-append "Error: " err) (- w 20) 'ui) 'red 'ui)]
    [(not items) (draw-text 10 (+ 24 ch) "Loading…" 'text-faint 'ui)]
    [(null? items) (draw-text 10 (+ 24 ch) "No reminders." 'text-faint 'ui)]
    [else
      (ui-scroll ui 'list 0 (+ ch 20) w (- h ch 20)
                 (lambda (top)
                   (for/fold ([y top]) ([group (in-list (by-list items))])
                     (define mine (cdr group))
                     (draw-text 14 y (car group) 'text-dim 'ui-bold)
                     (for/fold ([y (+ y (+ 8 (font-line-height 'ui)))]) ([r (in-list mine)])
                       (reminder-row ui win r refresh 14 y (- w 28))
                       (+ y row-h)))))])
  (ui-end! ui w h))

(define (reminder-row ui win r refresh x y w)
  (define id (hash-ref r 'id))
  (define rid (list 'row id))
  (define done (hash-ref r 'done))
  (define when-str (hash-ref r 'when #f))
  (define cy (+ y (/ row-h 2)))
  (when (ui-hover? ui rid) (fill-box x y w row-h (alpha 'text 0.06) 6))
  (if done
      (begin (fill-circle (+ x 9) cy 8 (alpha 'green 0.9))
        (draw-line (+ x 5.5) cy (+ x 8) (+ cy 3) 'bg-1 1.8)
        (draw-line (+ x 8) (+ cy 3) (+ x 13) (- cy 3.5) 'bg-1 1.8))
      (stroke-circle (+ x 9) cy 8 (alpha 'text 0.35) 1.8))
  (define tx (+ x 26))
  (define tw (max 60 (- (+ x w) tx 90)))
  (define ex (draw-text tx y (text-fit (hash-ref r 'title) tw 'ui)
                        (if done 'text-faint 'text) 'ui))
  (when done (draw-line tx cy ex cy (alpha 'text 0.35) 1))
  (define due-sec (and when-str (iso->seconds when-str)))
  (when due-sec
    (text-draw-right tx y (- (+ x w) tx) (fmt-time due-sec) 'text-faint 'ui-small))
  (ui-region! ui rid x y w row-h 'cursor 'hand
              'tip (if done "Click to reopen" "Click to complete")
              'press (lambda ()
                       (after 0
                              (lambda ()
                                (with-handlers ([exn:fail? (lambda (exn)
                                                             (when (window-open? win)
                                                               (window-set! win 'error (exn-message exn))))])
                                  (mac-json "reminders_update" (hash 'identifier id 'completed (not done)))
                                  (when (window-open? win) (refresh win))))))))