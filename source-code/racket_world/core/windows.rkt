#lang racket/base
;; core/windows: windows, their handlers, what the person does to them, the
;; surfaces around them (bars, menus), and how a frame is put together.
;;
;; The world is drawn and its handlers are run in one thread, the event
;; thread. Another thread (a REPL's) may call anything here.

(require racket/list racket/class racket/draw racket/gui/base
         "base.rkt" "theme.rkt" "draw.rkt" "world.rkt")
(provide
 ;; windows
 window? open-window close-window! window-id window-title (rename-out [retitle! set-window-title!])
 window-x window-y window-w window-h window-app window-handlers window-owner
 window-error window-minimized? maximized? shaded? window-open?
 window-cost window-draw-ms
 window-ref window-set! window-on! window-props window-style
 windows windows-in-front find-window focused-window focus-window!
 current-window current-app
 move-window! resize-window! maximize-window! minimize-window!
 restore-window! shade-window! raise-window! lower-window! show-window!
 tile-windows! cascade-windows! cycle-windows! window-action!
 content-rect window-content-size window-covered? window-bg
 invalidate! invalidate-all! window-frame-soon! window-retry!
 debug-window-proc call-with-window-box
 ;; the screen
 screen-w screen-h set-screen-size! desktop-rect backing-scale
 request-redraw! set-redraw-proc! set-cursor-proc! render-world!
 screen-at pointer-x pointer-y buttons-down
 mouse-captured? set-mouse-doc! mouse-doc
 frame-log on-frame!
 ;; surfaces
 register-surface! surface-grab! surface-grabbed
 ;; events
 handle-event! inject! bind-key! unbind-key! key-bindings
 ;; the frame
 title-height window-shadow frame-part)

;; ------------------------------------------------------------------- records

(struct window
  (id
   [title #:mutable]
   app
   [x #:mutable] [y #:mutable] [w #:mutable] [h #:mutable]  ; the frame's box
   handlers props
   [owner #:mutable]
   [state #:mutable]                   ; normal, maximized
   [minimized? #:mutable]
   [shaded-h #:mutable]                ; the height to unroll to, or #f
   [restore #:mutable]                 ; (list x y w h) to come back to
   [open? #:mutable]
   [error #:mutable]                   ; the exn that crashed it, or #f
   [dirty? #:mutable]
   [bitmap #:mutable] [bdc #:mutable]
   [generation #:mutable]              ; of the theme it was drawn in
   [wants-frame? #:mutable]
   [size-seen #:mutable]
   [cost #:mutable]                    ; ms spent in its handlers, ever
   [draw-ms #:mutable])                ; its last draw
  #:property prop:custom-write
  (lambda (win port mode)
    (fprintf port "#<window ~a ~s>" (window-id win) (window-title win))))

(define (maximized? win) (eq? (window-state win) 'maximized))
(define (shaded? win) (and (window-shaded-h win) #t))
(define (window-style win) (hash-ref (window-props win) 'window-style #f))

;; -------------------------------------------------------------------- state

(define *windows* '())                 ; topmost first
(define *focus* #f)
(define *next-id* 1)
(define *screen-w* 1280)
(define *screen-h* 800)
(define *px* 0)
(define *py* 0)
(define *buttons* '())
(define *hover* #f)                    ; what screen-at last said
(define *pressed* #f)                  ; (cons win region) held down
(define *capture* #f)                  ; a procedure given each mouse event
(define *frames* '())                  ; the last frames: (t total-ms ((id . ms)...))
(define *mouse-doc* #f)

(define (windows) *windows*)
(define (windows-in-front) (filter (lambda (w) (not (window-minimized? w))) *windows*))
(define (focused-window) *focus*)
(define (screen-w) *screen-w*)
(define (screen-h) *screen-h*)
(define (pointer-x) *px*)
(define (pointer-y) *py*)
(define (buttons-down) *buttons*)
(define (mouse-captured?) (and *capture* #t))
(define (frame-log) *frames*)
(define (mouse-doc) *mouse-doc*)
(define (set-mouse-doc! s)
  (unless (equal? s *mouse-doc*) (set! *mouse-doc* s) (request-redraw!)))

(define current-window (make-parameter #f))
(define current-app (make-parameter #f))
(define backing-scale (make-parameter 2.0))

(define (title-height)
  (max (theme 'title-height) (ceil->int (+ (font-line-height 'title) 8))))

;; The part of the screen between the bars.
(define (desktop-rect)
  (define t (theme 'topbar-height))
  (define b (theme 'taskbar-height))
  (values 0 t *screen-w* (max 50 (- *screen-h* t b))))

(define (set-screen-size! w h)
  (unless (and (= w *screen-w*) (= h *screen-h*))
    (set! *screen-w* w)
    (set! *screen-h* h)
    (for ([win (in-list *windows*)] #:when (maximized? win)) (fit-maximized! win))
    (request-redraw!)))

;; ------------------------------------------------------------------ redrawing

(define *redraw* void)
(define *set-cursor* void)
(define redraw-asked? #f)
(define (set-redraw-proc! p) (set! *redraw* p))
(define (set-cursor-proc! p) (set! *set-cursor* p))

(define (request-redraw!)
  (unless (atomically (begin0 redraw-asked? (set! redraw-asked? #t)))
    (run-in-world (lambda () (*redraw*)))))

(define (invalidate! [win (current-window)])
  (when win (set-window-dirty?! win #t))
  (request-redraw!))
(define (invalidate-all!)
  (for ([w (in-list *windows*)]) (set-window-dirty?! w #t))
  (request-redraw!))

(on-theme-change! (lambda () (run-in-world invalidate-all!)))

;; Frames for windows that move: one timer, while any of them asks.
(define frame-timer
  (new timer% [notify-callback (lambda () (step-frames!))]))
(define frame-timer-on? #f)
(define frame-ms 12)
(define last-step 0.0)

(define (window-frame-soon! win)
  (set-window-wants-frame?! win #t)
  (unless (atomically (begin0 frame-timer-on? (set! frame-timer-on? #t)))
    (run-in-world
     (lambda ()
       (send frame-timer start
             (clamp (round->int (- frame-ms 1 (- (now-ms) last-step))) 1 frame-ms) #t)))))

(define (step-frames!)
  (set! frame-timer-on? #f)
  (define now (now-ms))
  (cond
    [(< (- now last-step) (- frame-ms 4))
     (set! frame-timer-on? #t)
     (send frame-timer start (max 1 (round->int (- frame-ms (- now last-step)))) #t)]
    [else
     (set! last-step now)
     (define t (inexact->exact (floor (* 1e6 now))))
     (for ([win (in-list *windows*)]
           #:when (and (window-wants-frame? win) (not (window-minimized? win))))
       (set-window-wants-frame?! win #f)
       (call-handler win 'frame t))
     ;; those minimized meanwhile keep their wish, and ask when shown
     (void)]))

;; -------------------------------------------------------------------- handlers

;; A break is the person's (Ctrl+C in the terminal) or the system's
;; (SIGTERM), and is never a window's to catch: it quits the world.
(define (not-break? e) (not (exn:break? e)))

(define debug-window-proc (box void))  ; what a crash page's Debug does

;; Calls one of win's handlers, if it has it; #t if it did. An error crashes
;; only this window.
(define (call-handler win key . args)
  (define h (hash-ref (window-handlers win) key #f))
  (cond
    [(and h (or (not (window-error win)) (eq? key 'close)))
     (define t0 (now-ms))
     (with-handlers ([not-break? (lambda (e) (crash! win key e))])
       (parameterize ([current-window win] [current-app (window-app win)])
         (with-style (window-style win)
           (lambda () (apply h win args)))))
     (set-window-cost! win (+ (window-cost win) (- (now-ms) t0)))
     #t]
    [else #f]))

(define (crash! win key e)
  (report-error! (format "~a's ~a" (window-title win) key) e)
  (set-window-error! win e)
  (invalidate! win))

(define (window-retry! win)
  (set-window-error! win #f)
  (when (hash-ref (window-handlers win) 'frame #f) (window-frame-soon! win))
  (invalidate! win))

;; -------------------------------------------------------------------- opening

(define handler-keys
  '(open draw frame key text mouse-down mouse-up mouse-move mouse-leave wheel
         resize focus blur close))
(define fresh-transform
  (vector (vector 1.0 0.0 0.0 1.0 0.0 0.0) 0.0 0.0 1.0 1.0 0.0))
(define own-keys '(size min-size pos app above))
(define *cascade* 0)

;; (open-window title 'key value ...) or (open-window title #:key value ...).
(define (open-window* title . opts)
  (define app (or (opt opts 'app) (current-app)))
  (define handlers (make-hasheq))
  (define props (make-hasheq))
  (let loop ([p opts])
    (unless (or (null? p) (null? (cdr p)))
      (cond [(memq (car p) handler-keys)
             (hash-set! handlers (car p) (cadr p))]
            [(not (memq (car p) own-keys))
             (hash-set! props (car p) (cadr p))])
      (loop (cddr p))))
  (when (plist-ref opts 'min-size) (hash-set! props 'min-size (plist-ref opts 'min-size)))
  (define size (plist-ref opts 'size '(480 . 320)))
  (define id (atomically (begin0 *next-id* (set! *next-id* (add1 *next-id*)))))
  (define owner (plist-ref opts 'above))
  (define win
    (window id title app 0 0 (car size) (cdr size) handlers props owner
            'normal #f #f #f #t #f #t #f #f -1 #f #f 0.0 0.0))
  (define-values (l t r b) (insets win))
  (define-values (dx dy dw dh) (desktop-rect))
  (define w (min (+ (car size) l r) (max 120 (- dw 8))))
  (define h (min (+ (cdr size) t b) (max 80 (- dh 4))))
  (set-window-w! win w)
  (set-window-h! win h)
  (define pos (plist-ref opts 'pos))
  (cond
    [pos (set-window-x! win (car pos)) (set-window-y! win (cdr pos))]
    [owner
     (set-window-x! win (clamp (round->int (+ (window-x owner) (/ (- (window-w owner) w) 2)))
                               0 (max 0 (- *screen-w* w))))
     (set-window-y! win (clamp (round->int (+ (window-y owner) (/ (- (window-h owner) h) 3)))
                               dy (max dy (- (+ dy dh) h))))]
    [else
     (define k (atomically (begin0 *cascade* (set! *cascade* (add1 *cascade*)))))
     (define rx (max 1 (- dw w 60)))
     (define ry (max 1 (- dh h 40)))
     (set-window-x! win (round->int (+ dx (if (> rx 1) (+ 40 (modulo (* k 44) rx)) (/ (- dw w) 2)))))
     (set-window-y! win (round->int (+ dy (if (> ry 1) (+ 24 (modulo (* k 34) ry)) (/ (- dh h) 2)))))])
  (atomically (set! *windows* (cons win *windows*)))
  (call-handler win 'open)
  (focus-window! win)
  win)

(define open-window
  (procedure-rename
   (make-keyword-procedure
    (lambda (kws vals title . rest)
      (apply open-window* title (append rest (keywords->plist kws vals))))
    open-window*)
   'open-window))

(define (close-window! [win (current-window)])
  (when (and win (window-open? win))
    (set-window-open?! win #f)
    (for ([w (in-list *windows*)] #:when (eq? (window-owner w) win))
      (close-window! w))
    (call-handler win 'close)
    (atomically (set! *windows* (remq win *windows*)))
    (when (eq? *focus* win)
      (set! *focus* #f)
      (define next
        (or (and (window-owner win) (window-open? (window-owner win))
                 (window-owner win))
            (for/first ([w (in-list *windows*)] #:unless (window-minimized? w)) w)))
      (when next (focus-window! next)))
    (set-window-bitmap! win #f)
    (set-window-bdc! win #f)
    (request-redraw!)))

(define (window-ref win key [default #f])
  (hash-ref (window-props win) key default))
(define (window-set! win key v)
  (hash-set! (window-props win) key v)
  (invalidate! win))
(define (window-on! win key h)
  (hash-set! (window-handlers win) key h)
  (window-retry! win))

(define (retitle! win s)
  (unless (equal? s (window-title win))
    (set-window-title! win s)
    (request-redraw!)))

;; A window by its record, id, app or title.
(define (find-window what)
  (for/first ([w (in-list *windows*)]
              #:when (or (eq? what w)
                         (equal? what (window-id w))
                         (and (symbol? what) (eq? what (window-app w)))
                         (and (string? what)
                              (string-ci=? what (window-title w)))))
    w))

;; ------------------------------------------------------------------- arranging

(define (frame-part key win . args)
  (with-style (window-style win)
    (lambda () (apply (theme-part key) win args))))
(define (insets win)
  (if (window-ref win 'frameless)
      (values 0 0 0 0)
      (frame-part 'frame-insets win)))

(define (content-rect win)             ; on the screen
  (define-values (l t r b) (insets win))
  (values (+ (window-x win) l) (+ (window-y win) t)
          (max 0 (- (window-w win) l r)) (max 0 (- (window-h win) t b))))
(define (window-content-size win)
  (define-values (x y w h) (content-rect win))
  (values w h))

(define (window-bg win)
  (hash-ref (window-props win) 'bg 'window-bg))

(define (dependents win)
  (filter (lambda (w) (eq? (window-owner w) win)) *windows*))

(define (raise-window! win)
  (define deps (dependents win))
  (atomically
   (set! *windows*
         (append (filter (lambda (w) (memq w deps)) *windows*)
                 (list win)
                 (filter (lambda (w) (not (or (eq? w win) (memq w deps))))
                         *windows*))))
  (request-redraw!))

(define (lower-window! win)
  (atomically (set! *windows* (append (remq win *windows*) (list win))))
  (when (eq? win *focus*)
    (define next (for/first ([w (in-list *windows*)] #:unless (window-minimized? w)) w))
    (when next (give-focus! next)))
  (request-redraw!))

(define (give-focus! win)
  (unless (eq? win *focus*)
    (define old *focus*)
    (set! *focus* win)
    (when (and old (window-open? old)) (call-handler old 'blur) (invalidate! old))
    (when win (call-handler win 'focus) (invalidate! win)))
  (request-redraw!))

(define (focus-window! win)
  (when (window-open? win)
    (show-window! win)
    (when (window-owner win) (raise-window! (window-owner win)))
    (raise-window! win)
    (give-focus! win)))

(define (show-window! win)
  (when (window-minimized? win)
    (set-window-minimized?! win #f)
    (for ([d (in-list (dependents win))]) (set-window-minimized?! d #f))
    (when (window-wants-frame? win) (window-frame-soon! win))
    (request-redraw!)))

(define (minimize-window! win)
  (set-window-minimized?! win #t)
  (for ([d (in-list (dependents win))]) (set-window-minimized?! d #t))
  (when (or (eq? *focus* win) (and *focus* (eq? (window-owner *focus*) win)))
    (define next (for/first ([w (in-list *windows*)] #:unless (window-minimized? w)) w))
    (give-focus! next))
  (request-redraw!))

(define (move-window! win x y)
  (set-window-x! win (round->int x))
  (set-window-y! win (round->int y))
  (request-redraw!))

(define (min-size win)
  (define m (window-ref win 'min-size '(140 . 60)))
  (define-values (l t r b) (insets win))
  (values (+ (car m) l r) (+ (cdr m) t b)))

;; The size of the whole frame.
(define (resize-window! win w h)
  (define-values (mw mh) (min-size win))
  (set-window-w! win (round->int (max mw w)))
  (unless (shaded? win) (set-window-h! win (round->int (max mh h))))
  (size-changed! win))

(define (size-changed! win)
  (define-values (x y w h) (content-rect win))
  (define size (cons w h))
  (unless (equal? size (window-size-seen win))
    (set-window-size-seen! win size)
    (call-handler win 'resize w h)
    (invalidate! win))
  (request-redraw!))

(define (fit-maximized! win)
  (define-values (x y w h) (desktop-rect))
  (set-window-x! win x) (set-window-y! win y)
  (set-window-w! win w) (set-window-h! win h)
  (size-changed! win))

(define (maximize-window! win)
  (cond
    [(maximized? win) (restore-window! win)]
    [else
     (when (shaded? win) (shade-window! win))
     (set-window-restore! win (list (window-x win) (window-y win)
                                    (window-w win) (window-h win)))
     (set-window-state! win 'maximized)
     (fit-maximized! win)]))

(define (restore-window! win)
  (show-window! win)
  (when (maximized? win)
    (set-window-state! win 'normal)
    (define r (window-restore win))
    (when r
      (set-window-x! win (car r)) (set-window-y! win (cadr r))
      (set-window-w! win (caddr r)) (set-window-h! win (cadddr r)))
    (size-changed! win)))

(define (shade-window! win)
  (cond
    [(shaded? win)
     (set-window-h! win (window-shaded-h win))
     (set-window-shaded-h! win #f)]
    [else
     (define-values (l t r b) (insets win))
     (set-window-shaded-h! win (window-h win))
     (set-window-h! win (+ t b))])
  (size-changed! win))

(define (tile-windows!)
  (define ws (filter (lambda (w) (not (window-owner w))) (windows-in-front)))
  (define n (length ws))
  (when (> n 0)
    (define-values (x y w h) (desktop-rect))
    (define cols (ceil->int (sqrt n)))
    (define rows (ceil->int (/ n cols)))
    (define gap 10)
    (for ([win (in-list ws)] [i (in-naturals)])
      (define row (quotient i cols))
      (define in-row (if (= row (sub1 rows)) (- n (* cols row)) cols))
      (define cw (/ (- w gap) in-row))
      (define ch (/ (- h gap) rows))
      (when (maximized? win) (restore-window! win))
      (when (shaded? win) (shade-window! win))
      (move-window! win (+ x gap (* (remainder i cols) cw)) (+ y gap (* row ch)))
      (resize-window! win (- cw gap) (- ch gap)))))

(define (cascade-windows!)
  (define-values (x y w h) (desktop-rect))
  (for ([win (in-list (reverse (windows-in-front)))] [i (in-naturals)])
    (when (maximized? win) (restore-window! win))
    (move-window! win (+ x 30 (* 36 (modulo i 12))) (+ y 20 (* 32 (modulo i 12))))))

(define (cycle-windows! [back? #f])
  (define ws (windows-in-front))
  (when (> (length ws) 1)
    (cond
      [back? (focus-window! (last ws))]
      [else
       (define top (car ws))
       (atomically (set! *windows* (append (remq top *windows*) (list top))))
       (focus-window! (car (windows-in-front)))])))

;; What a frame's button, a double click or the window menu does. The window
;; may do it itself ('on-action).
(define (window-action! win action)
  (define own (window-ref win 'on-action))
  (unless (and own (own win action))
    (case action
      [(close) (close-window! win)]
      [(minimize) (minimize-window! win)]
      [(maximize) (maximize-window! win)]
      [(restore) (restore-window! win)]
      [(shade) (shade-window! win)]
      [(lower) (lower-window! win)])))

(define (overlap? a b)
  (and (< (window-x a) (+ (window-x b) (window-w b)))
       (< (window-x b) (+ (window-x a) (window-w a)))
       (< (window-y a) (+ (window-y b) (window-h b)))
       (< (window-y b) (+ (window-y a) (window-h a)))))
(define (window-covered? win)
  (let loop ([ws *windows*])
    (cond [(or (null? ws) (eq? (car ws) win)) #f]
          [(and (not (window-minimized? (car ws))) (overlap? (car ws) win)) #t]
          [else (loop (cdr ws))])))

;; Runs thunk with a window's frame taken to be w by h (for a miniature).
(define (call-with-window-box win w h thunk)
  (define ow (window-w win))
  (define oh (window-h win))
  (define st (window-state win))
  (dynamic-wind
   (lambda () (set-window-w! win w) (set-window-h! win h) (set-window-state! win 'normal))
   thunk
   (lambda () (set-window-w! win ow) (set-window-h! win oh) (set-window-state! win st))))

;; -------------------------------------------------------------------- surfaces
;; A surface is a part of the desktop that isn't a window: the desktop, a bar,
;; the menu, the toasts. hit returns what of it is at a point, or #f.

(struct surface (name z draw hit event key))
(define *surfaces* '())                ; drawn in order of z; windows are at 0
(define *grab* #f)                     ; the surface that has the keyboard

(define (register-surface! name z #:draw draw #:hit [hit (lambda (x y) #f)]
                           #:event [event (lambda (ev what) (void))]
                           #:key [key #f])
  (set! *surfaces*
        (sort (registry-add *surfaces* (surface name z draw hit event key)
                            surface-name)
              < #:key surface-z)))
(define (surface-grab! name)
  (set! *grab* (and name (findf (lambda (s) (eq? (surface-name s) name)) *surfaces*))))
(define (surface-grabbed) (and *grab* (surface-name *grab*)))

;; ------------------------------------------------------------------ what's where

(define (in? x y rx ry rw rh)
  (and (>= x rx) (< x (+ rx rw)) (>= y ry) (< y (+ ry rh))))

;; The part of a window at a point of the screen: (content), (title),
;; (close), (resize br), ... or #f.
(define (window-part-at win x y)
  (define wx (window-x win)) (define wy (window-y win))
  (define ww (window-w win)) (define wh (window-h win))
  (define fixed? (or (maximized? win) (window-ref win 'frameless)))
  (define out (if fixed? 0 4))
  (cond
    [(not (in? x y (- wx out) (- wy out) (+ ww out out) (+ wh out out))) #f]
    [(window-ref win 'frameless) '(content)]
    [else
     (define-values (cx cy cw ch) (content-rect win))
     (define rx (- x wx)) (define ry (- y wy))
     (define button
       (for/first ([r (in-list (frame-part 'frame-regions win))]
                   #:when (and (not (eq? (car r) 'title))
                               (apply in? rx ry (cdr r))))
         (list (car r))))
     (define in-edge 2)
     (define corner (theme 'frame-corner))
     (define l? (< rx in-edge)) (define r? (>= rx (- ww in-edge)))
     (define t? (< ry in-edge)) (define b? (>= ry (- wh in-edge)))
     (define edge? (and (not fixed?) (or l? r? t? b?)))
     (define near-l? (< rx corner)) (define near-r? (>= rx (- ww corner)))
     (define near-t? (< ry corner)) (define near-b? (>= ry (- wh corner)))
     (cond
       [(and (shaded? win) edge? (or l? r?)) (list 'resize (if l? 'l 'r))]
       [(shaded? win) (or button '(title))]
       [(and edge? (not button))
        (list 'resize
              (cond [(and near-t? near-l?) 'tl] [(and near-t? near-r?) 'tr]
                    [(and near-b? near-l?) 'bl] [(and near-b? near-r?) 'br]
                    [t? 't] [b? 'b] [l? 'l] [else 'r]))]
       [(and (not fixed?) (>= rx (- ww 11)) (>= ry (- wh 11)) (not button))
        '(resize br)]
       [button button]
       [(in? x y cx cy cw ch) '(content)]
       [else '(title)])]))

;; (window win part), (surface name what) or #f.
(define (screen-at x y)
  (or (for/or ([s (in-list (reverse *surfaces*))] #:when (> (surface-z s) 0))
        (define what ((surface-hit s) x y))
        (and what (list 'surface (surface-name s) what)))
      (for/or ([w (in-list *windows*)] #:unless (window-minimized? w))
        (define p (window-part-at w x y))
        (and p (list 'window w p)))
      (for/or ([s (in-list (reverse *surfaces*))] #:when (<= (surface-z s) 0))
        (define what ((surface-hit s) x y))
        (and what (list 'surface (surface-name s) what)))))

(define (surface-named n)
  (findf (lambda (s) (eq? (surface-name s) n)) *surfaces*))

;; ---------------------------------------------------------------------- events

(define *keys* '())                    ; ((key . mods) . thunk)
(define (norm-combo combo)
  (define mods (filter (lambda (k) (memq k '(ctrl shift alt super))) combo))
  (define key (car (filter (lambda (k) (not (memq k '(ctrl shift alt super)))) combo)))
  (cons key (sort mods symbol<?)))
(define (bind-key! combo thunk)
  (set! *keys* (registry-add *keys* (cons (norm-combo combo) thunk) car)))
(define (unbind-key! combo)
  (define c (norm-combo combo))
  (set! *keys* (filter (lambda (b) (not (equal? (car b) c))) *keys*)))
(define (key-bindings) *keys*)

(define (guarded who thunk)
  (with-handlers ([exn:fail? (lambda (e) (report-error! who e))])
    (thunk)))

;; Hands the world events, as if the person had made them.
(define (inject! . events)
  (for ([ev (in-list events)])
    (run-in-world (lambda () (handle-event! ev)))))

(define (handle-event! ev)
  (guarded 'event
   (lambda ()
     (case (car ev)
       [(mouse-move) (on-move (cadr ev) (caddr ev))]
       [(mouse-down) (on-down (cadr ev) (caddr ev) (cadddr ev)
                              (if (> (length ev) 4) (list-ref ev 4) 1))]
       [(mouse-up) (on-up (cadr ev) (caddr ev) (cadddr ev))]
       [(mouse-leave) (set-hover! #f)]
       [(wheel) (on-wheel (cadr ev) (caddr ev))]
       [(key-down) (on-key (cadr ev) (caddr ev))]
       [(text) (on-text (cadr ev))]
       [else (void)]))))

(define (to-content win x y)
  (define-values (cx cy cw ch) (content-rect win))
  (values (- x cx) (- y cy)))

(define (set-hover! h)
  (unless (equal? h *hover*)
    (define old *hover*)
    (set! *hover* h)
    (when (and old (eq? (car old) 'window) (equal? (caddr old) '(content))
               (not (and h (eq? (car h) 'window) (eq? (cadr h) (cadr old))
                         (equal? (caddr h) '(content)))))
      (call-handler (cadr old) 'mouse-leave))
    (when (and old (eq? (car old) 'surface)
               (not (and h (eq? (car h) 'surface) (eq? (cadr h) (cadr old)))))
      (define s (surface-named (cadr old)))
      (when s ((surface-event s) '(leave) (caddr old))))
    (request-redraw!))
  (update-cursor!))

(define (update-cursor!)
  (*set-cursor*
   (cond
     [(and *hover* (eq? (car *hover*) 'window))
      (define part (caddr *hover*))
      (case (car part)
        [(resize)
         (case (cadr part)
           [(tl br) 'size-nwse] [(tr bl) 'size-nesw]
           [(l r) 'size-e/w] [else 'size-n/s])]
        [(content) (or (window-ref (cadr *hover*) 'cursor) 'arrow)]
        [else 'arrow])]
     [else 'arrow])))

(define (on-move x y)
  (set! *px* x)
  (set! *py* y)
  (cond
    [*capture* (*capture* 'move x y)]
    [else
     (define at (screen-at x y))
     (set-hover! at)
     (when at
       (case (car at)
         [(window)
          (when (equal? (caddr at) '(content))
            (define-values (cx cy) (to-content (cadr at) x y))
            (call-handler (cadr at) 'mouse-move cx cy)
            (update-cursor!))]
         [(surface)
          ((surface-event (surface-named (cadr at))) (list 'move x y) (caddr at))]))]))

(define (on-down x y button clicks)
  (set! *px* x)
  (set! *py* y)
  (set! *buttons* (cons button (remq button *buttons*)))
  (cond
    [*capture* (void)]
    [else
     (define at (screen-at x y))
     (set-hover! at)
     (cond
       [(not at) (give-focus! #f)]
       [(eq? (car at) 'surface)
        (define s (surface-named (cadr at)))
        (define what (caddr at))
        ((surface-event s) (list 'down x y button clicks) what)
        (set! *capture*
              (lambda (kind x y)
                ((surface-event s) (list kind x y button) what)))]
       [else
        (window-down (cadr at) (caddr at) x y button clicks)])]))

(define (window-down win part x y button clicks)
  (if (or (theme 'raise-on-click) (not (equal? part '(content))))
      (focus-window! win)
      (give-focus! win))
  (case (car part)
    [(content)
     (cond
       [(window-error win) (crash-page-press win x y)]
       [else
        (define-values (cx cy) (to-content win x y))
        (set! *capture*
              (lambda (kind x y)
                (when (window-open? win)
                  (define-values (cx cy) (to-content win x y))
                  (if (eq? kind 'move)
                      (call-handler win 'mouse-move cx cy)
                      (call-handler win 'mouse-up cx cy button)))))
        (call-handler win 'mouse-down cx cy button clicks)])]
    [(title)
     (cond
       [(eq? button 'right) (window-menu! win x y)]
       [(and (= clicks 2) (eq? button 'left))
        (case (theme 'title-double-click)
          [(maximize) (window-action! win 'maximize)]
          [(shade) (window-action! win 'shade)])]
       [(eq? button 'left) (start-move win x y)])]
    [(resize) (when (eq? button 'left) (start-resize win (cadr part) x y))]
    [else                              ; a button of the frame
     (define region (car part))
     (cond
       [(eq? button 'right) (window-menu! win x y)]
       [(memq region '(menu)) (window-menu! win x y)]
       [else
        (set! *pressed* (cons win region))
        (request-redraw!)
        (set! *capture*
              (lambda (kind x y)
                (define over? (equal? (window-part-at win x y) (list region)))
                (case kind
                  [(move)
                   (define p (and over? (cons win region)))
                   (unless (equal? p *pressed*)
                     (set! *pressed* p)
                     (request-redraw!))]
                  [(up)
                   (set! *pressed* #f)
                   (request-redraw!)
                   (when over? (window-action! win region))])))])]))

;; The desktop's menu of a window's actions, found by name.
(define (window-menu! win x y)
  (define m (world-value 'open-window-menu!))
  (when m (m win x y)))

(define *outline* #f)                  ; (list x y w h) while one is dragged

(define (start-move win x0 y0)
  (define ox (window-x win))
  (define oy (window-y win))
  (define moved? #f)
  (define outline? (eq? (theme 'drag-feedback) 'outline))
  (define nx ox)
  (define ny oy)
  (set! *pressed* (cons win 'move))
  (set! *capture*
        (lambda (kind x y)
          (case kind
            [(move)
             (when (or moved? (> (+ (abs (- x x0)) (abs (- y y0))) 3))
               (unless moved?
                 (set! moved? #t)
                 ;; a maximized window comes off under the pointer
                 (when (maximized? win)
                   (define k (/ (- x0 ox) (max 1 (window-w win))))
                   (restore-window! win)
                   (set! ox (- x0 (* k (window-w win))))))
               (define-values (dx dy dw dh) (desktop-rect))
               (set! nx (+ ox (- x x0)))
               (set! ny (clamp (+ oy (- y y0)) (- dy (if (> dy 0) 0 4))
                               (- (+ dy dh) 20)))
               (if outline?
                   (begin (set! *outline* (list nx ny (window-w win) (window-h win)))
                          (request-redraw!))
                   (move-window! win nx ny)))]
            [(up)
             (set! *pressed* #f)
             (when *outline*
               (set! *outline* #f)
               (move-window! win nx ny))
             (request-redraw!)])))
  (request-redraw!))

(define (start-resize win side x0 y0)
  (define ox (window-x win)) (define oy (window-y win))
  (define ow (window-w win)) (define oh (window-h win))
  (define-values (mw mh) (min-size win))
  (define s (symbol->string side))
  (define (has? c) (for/or ([ch (in-string s)]) (char=? ch c)))
  (define outline? (eq? (theme 'drag-feedback) 'outline))
  (define (box-at x y)
    (define dx (- x x0)) (define dy (- y y0))
    (define w (max mw (cond [(has? #\l) (- ow dx)] [(has? #\r) (+ ow dx)] [else ow])))
    (define h (max mh (cond [(has? #\t) (- oh dy)] [(has? #\b) (+ oh dy)] [else oh])))
    (list (if (has? #\l) (- (+ ox ow) w) ox) (if (has? #\t) (- (+ oy oh) h) oy) w h))
  (define (put! b)
    (set-window-x! win (round->int (car b)))
    (set-window-y! win (round->int (cadr b)))
    (resize-window! win (caddr b) (cadddr b)))
  (set! *capture*
        (lambda (kind x y)
          (define b (box-at x y))
          (case kind
            [(move) (if outline?
                        (begin (set! *outline* b) (request-redraw!))
                        (put! b))]
            [(up) (set! *outline* #f) (put! b)]))))

(define (on-up x y button)
  (set! *px* x)
  (set! *py* y)
  (set! *buttons* (remq button *buttons*))
  (when (and *capture* (null? *buttons*))
    (define c *capture*)
    (set! *capture* #f)
    (c 'up x y)
    (on-move x y)))

(define (on-wheel dx dy)
  (define at (screen-at *px* *py*))
  (when at
    (case (car at)
      [(window)
       (case (car (caddr at))
         [(content) (call-handler (cadr at) 'wheel dx dy)]
         [(title) (when (eq? (theme 'title-wheel) 'shade)
                    (define win (cadr at))
                    (when (if (> dy 0) (not (shaded? win)) (shaded? win))
                      (shade-window! win)))]
         [else (void)])]
      [(surface)
       ((surface-event (surface-named (cadr at))) (list 'wheel dx dy) (caddr at))])))

(define (on-key key mods)
  (define b (assoc (cons key (sort mods symbol<?)) *keys*))
  (cond
    [(and *grab* (surface-key *grab*)
          ((surface-key *grab*) (list 'key key mods)))
     (void)]
    [b ((cdr b))]
    [*grab* (void)]
    [(not *focus*) (void)]
    [(window-error *focus*)
     (when (memv key '(return #\r)) (window-retry! *focus*))]
    [else (call-handler *focus* 'key key mods)]))

(define (on-text s)
  (cond
    [(and *grab* (surface-key *grab*)) ((surface-key *grab*) (list 'text s))]
    [*focus* (call-handler *focus* 'text s)]))

;; ------------------------------------------------------------------- the frame

(define (window-shadow win x y w h r focused?)
  (define s (theme 'shadow))
  (when (and (> s 0) (not (maximized? win)))
    (define size (if focused? (* 1.35 s) s))
    (define strength (if focused? 0.5 0.34))
    (if (and (integer? x) (integer? y) (exact? w) (exact? h))
        (shadow-from-cache x y w h r size strength)
        (draw-shadow x y w h r size strength))))

;; A window's shadow is drawn once for its size, and kept as a bitmap.
(define shadows '())                   ; ((key . bitmap) ...), the latest first
(define (shadow-from-cache x y w h r size strength)
  (define m (add1 (ceil->int (* 1.4 size))))
  (define key (list w h r size strength (backing-scale)))
  (define hit (assoc key shadows))
  (define bm
    (if hit
        (cdr hit)
        (let ([bm (make-bitmap (+ w m m) (+ h m m) #t #:backing-scale (backing-scale))])
          (call-with-dc (new bitmap-dc% [bitmap bm])
                        (lambda () (draw-shadow m m w h r size strength)))
          bm)))
  (set! shadows
        (let ([l (cons (cons key bm) (if hit (remq hit shadows) shadows))])
          (if (> (length l) 16) (take l 16) l)))
  (send (current-draw-dc) draw-bitmap bm (- x m) (- y m)))

(define *on-frame* '())
(define (on-frame! p) (set! *on-frame* (cons p *on-frame*)))

;; Draws the whole world into dc.
(define (render-world! dc)
  (set! redraw-asked? #f)
  (define t0 (now-ms))
  (define costs '())
  (call-with-dc dc
   (lambda ()
     (define (draw-surfaces ok?)
       (for ([s (in-list *surfaces*)] #:when (ok? (surface-z s)))
         (define t (now-ms))
         (guarded (surface-name s) (lambda () ((surface-draw s) *screen-w* *screen-h*)))
         (set! costs (cons (cons (surface-name s) (- (now-ms) t)) costs))))
     (draw-surfaces (lambda (z) (<= z 0)))
     (for ([win (in-list (reverse *windows*))] #:unless (window-minimized? win))
       (define t (now-ms))
       (guarded (window-title win) (lambda () (draw-window win dc)))
       (set! costs (cons (cons (window-id win) (- (now-ms) t)) costs)))
     (when *outline*
       (apply (lambda (x y w h) (stroke-box x y w h 'accent 2 0)) *outline*))
     (draw-surfaces (lambda (z) (> z 0)))))
  (define total (- (now-ms) t0))
  (set! *frames* (let ([l (cons (list t0 total costs) *frames*)])
                   (if (> (length l) 400) (take l 300) l)))
  (for ([p (in-list *on-frame*)]) (guarded 'on-frame (lambda () (p total)))))

(define (draw-window win dc)
  (define focused? (eq? win *focus*))
  (define hover (and *hover* (eq? (car *hover*) 'window) (eq? (cadr *hover*) win)
                     (car (caddr *hover*))))
  (define pressed (and *pressed* (eq? (car *pressed*) win) (cdr *pressed*)))
  (define x (window-x win)) (define y (window-y win))
  (define w (window-w win)) (define h (window-h win))
  (with-style (window-style win)
    (lambda ()
      (define framed? (not (window-ref win 'frameless)))
      (when framed?
        ((theme-part 'frame-under) win x y w h focused? hover pressed))
      (define-values (cx cy cw ch) (content-rect win))
      (when (and (> cw 0) (> ch 0))
        (draw-content! win (ceil->int cw) (ceil->int ch))
        (define r (if framed? ((theme-part 'frame-radius) win) 0))
        (define bm (window-bitmap win))
        (when bm
          (if (> r 0)
              (with-clip (x y w h r) (send dc draw-bitmap bm cx cy))
              (send dc draw-bitmap bm cx cy))))
      (when framed?
        ((theme-part 'frame-over) win x y w h focused? hover pressed)))))

;; Draws win's content into its bitmap, if it has changed.
(define (draw-content! win w h)
  (define bm (window-bitmap win))
  (define fits? (and bm (= (send bm get-width) w) (= (send bm get-height) h)
                     (= (send bm get-backing-scale) (backing-scale))))
  (unless fits?
    (define new-bm (make-bitmap w h #f #:backing-scale (backing-scale)))
    (set-window-bitmap! win new-bm)
    (set-window-bdc! win (new bitmap-dc% [bitmap new-bm])))
  (when (or (not fits?) (window-dirty? win)
            (not (= (window-generation win) (theme-generation))))
    (set-window-dirty?! win #f)
    (set-window-generation! win (theme-generation))
    (define t0 (now-ms))
    (define bdc (window-bdc win))
    (send bdc set-clipping-region #f)
    (send bdc set-transformation fresh-transform)
    (send bdc set-alpha 1.0)
    (define (paint thunk)
      (call-with-dc bdc
        (lambda () (fill-box 0 0 w h (window-bg win)) (thunk))))
    (unless (window-error win)
      (with-handlers ([not-break? (lambda (e) (crash! win 'draw e))])
        (parameterize ([current-window win] [current-app (window-app win)])
          (paint (lambda ()
                   (define d (hash-ref (window-handlers win) 'draw #f))
                   (when d (d win w h)))))))
    (when (window-error win)
      (send bdc set-clipping-region #f)
      (send bdc set-transformation fresh-transform)
      (set-window-dirty?! win #f)
      (paint (lambda () (draw-crash-page win w h))))
    (define ms (- (now-ms) t0))
    (set-window-draw-ms! win ms)
    (set-window-cost! win (+ ms (window-cost win)))))

;; ------------------------------------------------------------------ a crash page

(define (crash-buttons)
  (for/list ([l '("Retry" "Debug" "Close")] [i (in-naturals)])
    (list l (+ 16 (* i 92)) 14 84 28)))

(define (draw-crash-page win w h)
  (fill-box 0 0 w h 'bg-0)
  (fill-box 0 0 w 4 'red)
  (for ([b (in-list (crash-buttons))])
    (apply (lambda (l x y bw bh)
             (fill-box x y bw bh 'bg-3 6)
             (text-draw-centered x y bw bh l 'text 'ui))
           b))
  (draw-text 16 52 "This window crashed. The rest of the world goes on." 'red 'ui-bold)
  (define lh (+ 2 (font-line-height 'mono-small)))
  (define lines
    (append* (map (lambda (l) (text-wrap l (max 40 (- w 32)) 'mono-small))
                  (exn->lines (window-error win)))))
  (for ([l (in-list lines)] [i (in-naturals)])
    (draw-text 16 (+ 78 (* i lh)) l (if (= i 0) 'text 'text-dim) 'mono-small)))

(define (crash-page-press win x y)
  (define-values (cx cy) (to-content win x y))
  (for ([b (in-list (crash-buttons))] #:when (apply in? cx cy (cdr b)))
    (case (car b)
      [("Retry") (window-retry! win)]
      [("Debug") ((unbox debug-window-proc) win)]
      [("Close") (close-window! win)])))

;; ------------------------------------------------- the parts a style may leave out

(define (default-insets win) (values 0 (title-height) 0 0))
(define (default-radius win) (if (maximized? win) 0 (theme 'corner-radius)))
(define (default-regions win) '())
(define (default-under win x y w h focused? hover pressed)
  (fill-box x y w h (window-bg win) (default-radius win)))
(define (default-over win x y w h focused? hover pressed) (void))
(theme-default! 'frame-insets default-insets
                'frame-radius default-radius
                'frame-regions default-regions
                'frame-under default-under
                'frame-over default-over)
