#lang racket/base
;; apps/recent-email: recent Mail messages from the Mac, over iMCP
;; (MCP/mac.rkt). Click a message to read its local MIME content.

(require "common.rkt" "../MCP/mac.rkt")
(provide recent-email)

(define (mail-icon x y s flags)
  (ui-icon-grid (x y s)
                (stroke-box 2 5 20 14 (icon-ink flags 'accent) 2 3)
                (draw-line 3 6 12 13 (icon-ink flags 'accent) 1.8)
                (draw-line 21 6 12 13 (icon-ink flags 'accent) 1.8)))

(define-app (recent-email) "Mail" 'icon mail-icon
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (define (refresh win)
    (window-set! win 'messages #f)
    (window-set! win 'error #f)
    (window-set! win 'sel #f)
    (window-set! win 'body #f)
    (invalidate! win)
    (after 0
           (lambda ()
             (with-handlers ([exn:fail? (lambda (exn) (window-set! win 'error (exn-message exn)))])
               (window-set! win 'messages (mac-mail 50)))
             (when (window-open? win) (invalidate! win)))))
  (apply open-window "Mail" 'size '(780 . 520) 'min-size '(520 . 280)
         'messages #f 'error #f 'sel #f 'body #f
         'open refresh
         'draw (lambda (win w h) (mail-draw ui win refresh w h))
         handlers))

(define row-h 30)

(define (mail-draw ui win refresh w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'refresh 10 10 84 ch "Refresh" (lambda () (refresh win)) 'tip "fetch from the Mac")
  (define sel (window-ref win 'sel))
  (define reading? (and sel (window-ref win 'reading)))
  (define err (window-ref win 'error))
  (define messages (window-ref win 'messages))
  (cond
    [err (draw-text 10 (+ 24 ch) (text-fit (string-append "Error: " err) (- w 20) 'ui) 'red 'ui)]
    [(not messages) (draw-text 10 (+ 24 ch) "Loading…" 'text-faint 'ui)]
    [(null? messages) (draw-text 10 (+ 24 ch) "No recent messages." 'text-faint 'ui)]
    [else
      (define split (min 420 (- w 200)))
      (ui-scroll ui 'list 0 (+ ch 20) split (- h ch 20)
                 (lambda (top)
                   (for/fold ([y top]) ([m (in-list messages)])
                     (mail-row ui win m (window-ref win 'sel) refresh 8 y (- split 20))
                     (+ y row-h))))
      (when sel
        (define px (+ split 8))
        (define pw (max 100 (- w px 8)))
        (define msg (or (findf (lambda (m) (equal? (hash-ref m 'id) sel)) messages)
                      (hash 'from "" 'subject "" 'when #f)))
        (fill-box px (+ ch 20) pw (- h ch 20) (mix 'bg-1 'bg-0 0.4) 8)
        (mail-body-draw ui win sel msg (+ px 8) (+ ch 28) (max 60 (- pw 16)) (- h ch 36)))])
  (ui-end! ui w h))

(define (mail-row ui win m sel refresh x y w)
  (define id (hash-ref m 'id))
  (define unread (hash-ref m 'unread))
  (define on? (equal? sel id))
  (when on? (fill-box x y w row-h (alpha 'accent 0.18) 6))
  (when (and (not on?) (ui-hover? ui (list 'msg id)))
    (fill-box x y w row-h (alpha 'text 0.06) 6))
  (when unread (fill-circle (+ x 6) (+ y (/ row-h 2)) 3.5 'accent))
  (define fx (+ x 16))
  (define fw (max 80 (/ w 3)))
  (draw-text fx y (text-fit (hash-ref m 'from) fw 'ui)
             (if unread 'text 'text-dim) 'ui)
  (define sx (+ fx fw 8))
  (define when-str (hash-ref m 'when #f))
  (define e (and when-str (iso->seconds when-str)))
  (define date-str (if e (text-fit (fmt-heading e) 90 'ui-small) ""))
  (define date-w (if (string=? date-str "") 0 (+ (text-width date-str 'ui-small) 8)))
  (when (> date-w 0)
    (text-draw-right sx y (- (+ x w) sx) date-str 'text-faint 'ui-small))
  (define subj-w (max 40 (- (+ x w) sx date-w)))
  (draw-text sx y (text-fit (hash-ref m 'subject) subj-w 'ui)
             (if unread 'text 'text-dim) 'ui)
  (ui-region! ui (list 'msg id) x y w row-h 'cursor 'hand 'tip "Click to read"
              'press (lambda ()
                       (window-set! win 'sel id)
                       (window-set! win 'body #f)
                       (window-set! win 'reading #t)
                       (invalidate! win)
                       (after 0
                              (lambda ()
                                (define text
                                  (with-handlers ([exn:fail? (lambda (exn) (string-append "(error: " (exn-message exn) ")"))])
                                    (mac-mail-body id)))
                                (window-set! win 'body (limit-body text))
                                (window-set! win 'reading #f)
                                (when (window-open? win) (invalidate! win)))))))

(define (limit-body text)
  (if (> (string-length text) 20000) (substring text 0 20000) text))

(define (mail-body-draw ui win id m x y w h)
  (draw-text x y (text-fit (hash-ref m 'from) w 'ui-bold) 'text 'ui-bold)
  (draw-text x (+ y (font-line-height 'ui-bold)) (text-fit (hash-ref m 'subject) w 'ui) 'text-dim 'ui)
  (define body (window-ref win 'body))
  (define id-line (+ y 4 (font-line-height 'ui-bold) (font-line-height 'ui)))
  (cond
    [(not body) (draw-text x id-line "Loading…" 'text-faint 'ui)]
    [else
      (define lines (text-wrap body (max 60 (- w 16)) 'ui))
      (ui-scroll ui (list 'body id) x id-line w (max 20 (- h (- id-line y) 8))
                 (lambda (top)
                   (for/fold ([ly top]) ([line (in-list lines)])
                     (draw-text x ly line 'text 'ui)
                     (+ ly (font-line-height 'ui)))))]))