#lang racket/base
;; desktop-ui/screen: the one native window, a frame% with a canvas% in it,
;; and a native menu bar. Its events become the world's: lists.

(require racket/class racket/gui/base
         "../core/base.rkt" "../core/theme.rkt" "../core/draw.rkt"
         "../core/windows.rkt" "../core/world.rkt"
         "actions.rkt" "launcher.rkt")
(provide open-screen! key->events last-blit-ms)

;; -------------------------------------------------------------------- the keys

(define shifted-us                     ; a shortcut is named by its plain key
  (hasheqv #\{ #\[ #\} #\] #\: #\; #\" #\' #\< #\, #\> #\. #\? #\/ #\+ #\= #\_ #\-))

(define (mods-of ev)
  (append (if (send ev get-control-down) '(ctrl) '())
          (if (send ev get-shift-down) '(shift) '())
          (if (send ev get-alt-down) '(alt) '())
          ;; meta is Cmd on a Mac; elsewhere it is Alt
          (if (and (send ev get-meta-down)) (if (eq? (system-type 'os) 'macosx) '(super) '(alt)) '())))

;; The world's events for a key-event%.
(define (key->events ev)
  (define code (send ev get-key-code))
  (define mods (mods-of ev))
  (define ctrl? (memq 'ctrl mods))
  (define key
    (cond
      [(eqv? code #\backspace) 'backspace]
      [(eqv? code #\rubout) 'delete]
      [(memv code '(#\return #\newline numpad-enter)) 'return]
      [(eqv? code #\tab) 'tab]
      [(eqv? code 'escape) 'escape]
      [(eqv? code 'prior) 'pageup]
      [(eqv? code 'next) 'pagedown]
      [(and (char? code) ctrl? (< (char->integer code) 27))
       (integer->char (+ 96 (char->integer code)))]
      [(char? code) (char-downcase code)]
      [else code]))
  (cond
    [(or (memq key '(release shift rshift control rcontrol menu wheel-up wheel-down
                             wheel-left wheel-right start capital))
         (eqv? key #\nul))
     '()]
    [else
     (cons (list 'key-down key mods)
           (if (and (char? code) (char-graphic*? code) (not ctrl?)
                    (not (memq 'super mods))
                    (or (eq? (system-type 'os) 'macosx) (not (memq 'alt mods))))
               (list (list 'text (string code)))
               '()))]))
(define (char-graphic*? c) (or (char-graphic? c) (eqv? c #\space)))

;; ------------------------------------------------------------------- the canvas

(define cursors (make-hasheq))
(define (cursor-of k)
  (hash-ref! cursors k
             (lambda () (make-object cursor% (case k [(hand) 'hand] [(ibeam) 'ibeam] [(cross) 'cross]
                                               [(size-e/w size-n/s size-nwse size-nesw blank arrow watch bullseye) k]
                                               [(size-nw/se) 'size-nwse]
                                               [else 'arrow])))))

(define blit-ms 0)                     ; what the last blit took
(define (last-blit-ms) blit-ms)

(define world-canvas%
  (class canvas%
    (inherit get-dc refresh get-client-size set-cursor)
    (define buffer #f)
    (define buffer-dc #f)
    (define clicks 0)
    (define last-time 0)
    (define last-x 0)
    (define last-y 0)
    (define last-button #f)
    (define cursor-now 'arrow)

    (define/public (want-cursor k)
      (unless (eq? k cursor-now)
        (set! cursor-now k)
        (set-cursor (cursor-of k))))

    (define/override (on-paint)
      (define-values (w h) (get-client-size))
      (set-screen-size! w h)
      ;; The world is put together in a bitmap, where clips and translucent
      ;; shapes are much faster than in the native surface.
      (unless (and buffer (= w (send buffer get-width)) (= h (send buffer get-height)))
        (set! buffer (make-bitmap (max 1 w) (max 1 h) #f #:backing-scale (backing-scale)))
        (set! buffer-dc (new bitmap-dc% [bitmap buffer])))
      (render-world! buffer-dc)
      (define t (now-ms))
      (send (get-dc) draw-bitmap buffer 0 0)
      (set! blit-ms (- (now-ms) t)))

    (define/override (on-size w h)
      (define-values (cw ch) (get-client-size))
      (set-screen-size! cw ch)
      (refresh))

    (define/override (on-event ev)
      (define x (send ev get-x))
      (define y (send ev get-y))
      (define (count-click b)
        (define t (send ev get-time-stamp))
        (set! clicks
              (if (and (eq? b last-button) (< (- t last-time) 420) (< (abs (- x last-x)) 5)
                       (< (abs (- y last-y)) 5))
                  (add1 clicks)
                  1))
        (set!-values (last-time last-x last-y last-button) (values t x y b))
        clicks)
      (define (button)
        (case (send ev get-event-type)
          [(left-down left-up)
           ;; a Mac's control-click is a right click; remembered for its release
           (if (and (eq? (system-type 'os) 'macosx) (send ev get-control-down)
                    (eq? (send ev get-event-type) 'left-down))
               'right
               'left)]
          [(middle-down middle-up) 'middle]
          [else 'right]))
      (case (send ev get-event-type)
        [(left-down middle-down right-down)
         (define b (button))
         (handle-event! (list 'mouse-down x y b (count-click b)))]
        [(left-up middle-up right-up)
         (define b (button))
         (handle-event! (list 'mouse-up x y (if (and (eq? b 'left) (not (memq 'left (buttons-down)))
                                                     (memq 'right (buttons-down)))
                                                'right b)))]
        [(motion enter) (handle-event! (list 'mouse-move x y))]
        [(leave) (if (null? (buttons-down))
                     (handle-event! '(mouse-leave))
                     (handle-event! (list 'mouse-move x y)))]))

    (define/override (on-char ev)
      (define steps (with-handlers ([exn:fail? (lambda (e) 1.0)]) (send ev get-wheel-steps)))
      (define k (if (and (real? steps) (> steps 0)) (exact->inexact steps) 1.0))
      (case (send ev get-key-code)
        [(wheel-up) (handle-event! (list 'wheel 0 k))]
        [(wheel-down) (handle-event! (list 'wheel 0 (- k)))]
        [(wheel-left) (handle-event! (list 'wheel (- k) 0))]
        [(wheel-right) (handle-event! (list 'wheel k 0))]
        [else (for ([e (in-list (key->events ev))]) (handle-event! e))]))

    (super-new [style '(no-autoclear)])
    ;; fractions of a step, for a trackpad's smooth scrolling
    (when (method-in-interface? 'set-wheel-steps-mode (object-interface this))
      (with-handlers ([exn:fail? void])
        (dynamic-send this 'set-wheel-steps-mode 'fraction)))))

(define world-frame%
  (class frame%
    (init-field [the-canvas #f])
    (inherit on-menu-char)
    (define/public (set-the-canvas! c) (set! the-canvas c))
    (define/augment (on-close) (quit-world!))
    (define/augment (can-close?) #t)
    ;; Every key is the world's, Tab and Ctrl+Tab among them.
    (define/override (on-subwindow-char receiver ev)
      (cond
        [(on-menu-char ev) #t]
        [else (send the-canvas on-char ev) #t]))
    (define/override (on-activate on?)
      (super on-activate on?)
      (when (and on? the-canvas) (send the-canvas focus)))
    (super-new)))

(define (add-menus! frame)
  (define bar (new menu-bar% [parent frame]))
  (define (item parent label proc [key #f] [prefix '(cmd)])
    (define p (if (eq? (system-type 'os) 'macosx) prefix
                  (map (lambda (k) (if (eq? k 'cmd) 'alt k)) prefix)))
    (if key
        (new menu-item% [parent parent] [label label] [callback (lambda (i e) (proc))]
             [shortcut key] [shortcut-prefix p])
        (new menu-item% [parent parent] [label label] [callback (lambda (i e) (proc))])))
  (define world (new menu% [parent bar] [label "World"]))
  (item world "Launcher" toggle-launcher! #\k)
  (item world "New REPL" new-repl! #\r)
  (item world "Settings" (lambda () ((world-value 'settings void))) #\,)
  (new separator-menu-item% [parent world])
  (item world "Open Your Apps Folder" (lambda () (open-folder! (build-path (world-home) "apps"))))
  (item world "Reload Your Files" (lambda () ((world-value 'reload! void))) #\r '(cmd shift))
  (item world "Screenshot" (lambda () (screenshot!)) #\s '(cmd shift))
  (item world "Full Screen" full-screen! #\f '(cmd ctl))
  (unless (eq? (system-type 'os) 'macosx)
    (item world "Quit" quit-world! #\q))
  (define win (new menu% [parent bar] [label "Window"]))
  (define ((act k)) (let ([w (focused-window)]) (when w (window-action! w k))))
  (item win "Close" (act 'close) #\w)
  (item win "Maximize" (act 'maximize) #\m '(cmd shift))
  (item win "Minimize" (act 'minimize) #\m)
  (item win "Shade" (act 'shade))
  (new separator-menu-item% [parent win])
  (item win "Next Window" (lambda () (cycle-windows!)) #\`)
  (item win "Tile" tile-windows! #\t '(cmd shift))
  (item win "Cascade" cascade-windows!))

(define (open-screen! w h)
  (define-values (dw dh) (get-display-size))
  (define fw (min w (or dw w)))
  (define fh (min h (- (or dh h) 60)))
  (define frame (new world-frame% [label "Racket World"] [width fw] [height fh]
                     [style (quote (fullscreen-button))]))
  (define canvas (new world-canvas% [parent frame] [min-width 400] [min-height 300]))
  (send frame set-the-canvas! canvas)
  (add-menus! frame)
  (backing-scale (with-handlers ([exn:fail? (lambda (e) 2.0)])
                   (or (get-display-backing-scale) 1.0)))
  (set-redraw-proc! (lambda () (send canvas refresh)))
  (set-cursor-proc! (lambda (k) (send canvas want-cursor k)))
  (set-full-screen-proc!
   (lambda () (send frame fullscreen (not (send frame is-fullscreened?)))))
  (application-quit-handler quit-world!)
  (send frame center)
  (send frame show #t)
  (send canvas focus)
  frame)
