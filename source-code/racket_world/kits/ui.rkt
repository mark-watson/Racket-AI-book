#lang racket/base
;; kits/ui: the widget kit. It is immediate-mode: each time a window draws,
;; its draw procedure calls one procedure for each widget, at the place where
;; the widget goes. The widget draws itself and records where it can be
;; pressed. The app keeps no state but its own data.
;;
;;   (define ui (make-ui))
;;   (apply open-window "Hello" 'size '(260 . 80)
;;     'draw (lambda (win w h)
;;             (ui-begin! ui)
;;             (ui-button ui 'hi 20 20 140 (ui-control-height) "Press me"
;;                        (lambda () (notify "Hello")))
;;             (ui-end! ui w h))
;;     (ui-handlers ui))
;;
;; Options come after a widget's arguments: 'tip "..." or #:tip "...".

(require (for-syntax racket/base)
         racket/list racket/string racket/provide
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt"
         "../core/world.rkt" "edit.rkt")
;; Only the kit's own names, so that the world isn't filled with helpers.
(provide (filtered-out (lambda (n) (and (regexp-match? #rx"^(ui-|make-ui$|ui[?]$)" n) n))
                       (all-defined-out)))

;; --------------------------------------------------------------------- state

(struct ui
  ([win #:mutable] [regions #:mutable] [old #:mutable]
   [hover #:mutable] [active #:mutable] [focus #:mutable]
   memo-table                          ; (id . key) -> what a widget remembers
   [overlays #:mutable]                ; drawn at ui-end!, over the rest
   [disabled? #:mutable] [clips #:mutable]
   [mx #:mutable] [my #:mutable]
   [layer #:mutable]                   ; 0, or 1 in an overlay
   [modal? #:mutable]
   [due #:mutable]))

(define (make-ui) (ui #f '() '() #f #f #f (make-hash) '() #f '() -1 -1 0 #f #f))

;; What can be pressed: opts are 'press thunk, 'down (x y button clicks),
;; 'drag (x y), 'up (x y), 'wheel (dx dy), 'menu (x y), 'key (key mods) -> bool,
;; 'text (s), 'focus #t, 'cursor c, 'tip s.
(struct region (id x y w h layer opts))

(define (ui-memo u id key [default #f]) (hash-ref (ui-memo-table u) (cons id key) default))
(define (ui-memo! u id key v) (hash-set! (ui-memo-table u) (cons id key) v))
(define (ui-forget! u id)
  (for ([k (in-list (hash-keys (ui-memo-table u)))] #:when (equal? (car k) id))
    (hash-remove! (ui-memo-table u) k)))

(define (ui-focused u) (ui-focus u))
(define (ui-focus! u id) (set-ui-focus! u id) (redraw! u))
(define (redraw! u) (when (ui-win u) (invalidate! (ui-win u))))

(define (ui-hover? u id) (equal? (ui-hover u) id))
(define (ui-active? u id) (equal? (ui-active u) id))

(define (cut x y w h clip)             ; the part of a box inside a clip
  (cond
    [(not clip) (values x y w h)]
    [else
     (define x2 (min (+ x w) (+ (car clip) (caddr clip))))
     (define y2 (min (+ y h) (+ (cadr clip) (cadddr clip))))
     (define nx (max x (car clip)))
     (define ny (max y (cadr clip)))
     (values nx ny (max 0 (- x2 nx)) (max 0 (- y2 ny)))]))

(define (ui-region! u id x y w h . opts)
  (unless (ui-disabled? u)
    (define-values (cx cy cw ch)
      (cut x y w h (and (pair? (ui-clips u)) (car (ui-clips u)))))
    ;; (one that is out of view can still hold the focus's keys)
    (set-ui-regions! u (cons (region id cx cy cw ch (ui-layer u) opts)
                             (ui-regions u)))))

(define (region-opt r key) (opt (region-opts r) key))
(define (region-in? r x y)
  (and (>= x (region-x r)) (< x (+ (region-x r) (region-w r)))
       (>= y (region-y r)) (< y (+ (region-y r) (region-h r)))))

(define (live u)
  (if (ui-modal? u)
      (filter (lambda (r) (> (region-layer r) 0)) (ui-regions u))
      (ui-regions u)))
(define (region-at u x y [ok? (lambda (r) #t)])
  (for/first ([r (in-list (sort (live u) > #:key region-layer))]
              #:when (and (region-in? r x y) (ok? r)))
    r))
(define (region-of u id)
  (for/first ([r (in-list (live u))] #:when (equal? (region-id r) id)) r))

(define (ui-begin! u)
  (when (current-window) (set-ui-win! u (current-window)))
  (set-ui-regions! u '())
  (set-ui-overlays! u '())
  (set-ui-clips! u '())
  (set-ui-layer! u 0)
  (set-ui-modal?! u #f)
  (set-ui-disabled?! u #f))

(define (ui-end! u w h)
  (define os (reverse (ui-overlays u)))
  (set-ui-overlays! u '())
  (set-ui-layer! u 1)
  (for ([o (in-list os)]) (o w h))
  (set-ui-layer! u 0)
  (draw-tip u w h))

(define (ui-overlay! u proc) (set-ui-overlays! u (cons proc (ui-overlays u))))

;; Every widget drawn inside shows disabled and takes no input.
(define (ui-disabled u thunk)
  (define old (ui-disabled? u))
  (set-ui-disabled?! u #t)
  (with-opacity (0.45) (thunk))
  (set-ui-disabled?! u old))

;; -------------------------------------------------------------------- handlers

(define (ui-handlers u)
  (list 'ui u
        'mouse-move (lambda (win x y) (on-move u win x y))
        'mouse-leave (lambda (win) (clear-hover! u win))
        'mouse-down (lambda (win x y button clicks) (on-down u win x y button clicks))
        'mouse-up (lambda (win x y button) (on-up u win x y button))
        'wheel (lambda (win dx dy) (on-wheel u win dx dy))
        'key (lambda (win key mods) (ui-key u key mods))
        'text (lambda (win s) (ui-text u s))))

(define (clear-hover! u win)
  (set-ui-mx! u -1)
  (set-ui-my! u -1)
  (when (ui-hover u)
    (set-ui-hover! u #f)
    (invalidate! win)))

(define (on-move u win x y)
  (set-ui-mx! u x)
  (set-ui-my! u y)
  (define a (ui-active u))
  (cond
    [a
     (define r (region-of u a))
     (define d (and r (region-opt r 'drag)))
     (when d (d x y))
     (when r (hover-to! u win (and (region-in? r x y) a)))]
    [else
     (define r (region-at u x y))
     (window-set-quietly! win 'cursor (and r (region-opt r 'cursor)))
     (hover-to! u win (and r (region-id r)))
     (define m (and r (region-opt r 'move)))
     (when m (m x y))]))
(define (window-set-quietly! win k v) (hash-set! (window-props win) k v))

(define tip-delay 650)
(define (hover-to! u win id)
  (unless (equal? id (ui-hover u))
    (set-ui-hover! u id)
    (ui-memo! u 'tip 'shown #f)
    (define r (and id (region-of u id)))
    (when (and r (region-opt r 'tip))
      (after tip-delay (lambda ()
                         (when (and (equal? (ui-hover u) id) (not (ui-active u)))
                           (ui-memo! u 'tip 'shown id)
                           (invalidate! win)))))
    (invalidate! win)))

(define (on-down u win x y button clicks)
  (set-ui-mx! u x)
  (set-ui-my! u y)
  (ui-memo! u 'tip 'shown #f)
  (define r (region-at u x y))
  (cond
    [(not r) (set-ui-focus! u #f)]
    [(eq? button 'right)
     (define m (region-opt r 'menu))
     (when m (m x y))]
    [(eq? button 'left)
     (if (region-opt r 'focus)
         (set-ui-focus! u (region-id r))
         (unless (region-opt r 'keep-focus) (set-ui-focus! u #f)))
     (set-ui-active! u (region-id r))
     (define d (region-opt r 'down))
     (when d (d x y button clicks))
     (define o (region-opt r 'open))
     (when (and o (= clicks 2)) (o))])
  (invalidate! win))

(define (on-up u win x y button)
  (define a (ui-active u))
  (when a
    (set-ui-active! u #f)
    (define r (region-of u a))
    (when r
      (define up (region-opt r 'up))
      (when up (up x y))
      (define p (region-opt r 'press))
      (when (and p (region-in? r x y)) (p)))
    (invalidate! win)))

(define (on-wheel u win dx dy)
  (define r (region-at u (ui-mx u) (ui-my u) (lambda (r) (region-opt r 'wheel))))
  (when r ((region-opt r 'wheel) dx dy)))

;; Keys go to the widget with the focus. Returns #t if the kit used it.
(define (ui-key u key mods)
  (define r (and (ui-focus u) (region-of u (ui-focus u))))
  (define k (and r (region-opt r 'key)))
  (define modal-key (ui-memo u 'modal 'key))
  (cond
    [(and k (k key mods)) (redraw! u) #t]
    [(and (ui-modal? u) modal-key (modal-key key mods)) (redraw! u) #t]
    [(eq? key 'tab) (tab! u (if (memq 'shift mods) -1 1)) #t]
    [(and (eq? key 'escape) (ui-focus u)) (set-ui-focus! u #f) (redraw! u) #t]
    [(and r (memv key '(return #\space)) (region-opt r 'press) (not (region-opt r 'text)))
     ((region-opt r 'press)) (redraw! u) #t]
    [else #f]))
(define (ui-text u s)
  (define r (and (ui-focus u) (region-of u (ui-focus u))))
  (define t (and r (region-opt r 'text)))
  (cond [t (t s) (redraw! u) #t] [else #f]))

(define (tab! u step)
  (define ids (remove-duplicates
               (map region-id (filter (lambda (r) (region-opt r 'focus))
                                      (reverse (live u))))))
  (unless (null? ids)
    (define i (index-of ids (ui-focus u)))
    (set-ui-focus! u (list-ref ids (if i
                                       (modulo (+ i step) (length ids))
                                       (if (> step 0) 0 (sub1 (length ids))))))
    (redraw! u)))

;; ------------------------------------------------------------- shared sizes

(theme-default!
 'control-height (theme-rule (ceil->int (+ 11 (font-line-height 'ui))))
 'gap (theme-rule (ceil->int (* 0.55 (font-line-height 'ui))))
 'pad (theme-rule (ceil->int (* 0.8 (font-line-height 'ui))))
 'control-radius 6
 'field-bg (theme-rule (theme 'bg-0))
 'control-bg (theme-rule (mix 'bg-3 'text 0.06))
 'control-border (theme-rule (mix 'bg-3 'text 0.18))
 'card-bg (theme-rule (theme 'bg-2))
 'popup-bg (theme-rule (mix 'bg-2 'text 0.02))
 'scrollbar-show 'always 'scrollbar-side 'right 'scrollbar-full #f)

(define (ui-control-height) (theme 'control-height))
(define (ui-gap) (theme 'gap))
(define (ui-pad) (theme 'pad))
(define (ui-radius) (theme 'control-radius))
(define (ty y h f) (+ y (/ (- h (font-line-height f)) 2)))

;; Flags for a widget's drawing.
(define (flags-of u id opts)
  (append (if (or (ui-disabled? u) (opt opts 'disabled)) '(disabled) '())
          (if (ui-hover? u id) '(hover) '())
          (if (ui-active? u id) '(pressed) '())
          (if (equal? (ui-focus u) id) '(focused) '())
          (filter (lambda (k) (opt-flag? opts k)) '(primary danger quiet pill selected))))
(define (has? flags k) (and (memq k flags) #t))

(define-syntax-rule (with-state (u opts) body ...)
  (if (and (opt opts 'disabled) (not (ui-disabled? u)))
      (ui-disabled u (lambda () body ...))
      (let () body ...)))

(define (focus-ring x y w h r)
  (stroke-box (- x 2) (- y 2) (+ w 4) (+ h 4) (alpha 'accent 0.75) 2 (+ r 2)))

;; --------------------------------------------------------------------- labels

(define (ui-label u x y w h s [c 'text] [f 'ui])
  (draw-text x (ty y h f) (text-fit s w f) c f))
(define (ui-heading u x y s) (draw-text x y s 'text 'heading))
(define (ui-section u x y w s)
  (draw-text x y (string-upcase s) 'text-faint 'ui-small-bold)
  (+ y (font-line-height 'ui-small-bold) 4))
;; Wrapped text; returns where it ends.
(define (ui-paragraph u x y w s [c 'text-dim] [f 'ui])
  (define lh (+ 2 (font-line-height f)))
  (for/fold ([y y]) ([l (in-list (text-wrap s w f))])
    (draw-text x y l c f)
    (+ y lh)))
(define (ui-separator u x y w) (fill-box x y w 1 (alpha 'text 0.12)))
(define (ui-card u x y w h)
  (fill-box x y w h 'card-bg (min 10 (+ 2 (ui-radius))))
  (stroke-box x y w h (alpha 'text 0.08) 1 (min 10 (+ 2 (ui-radius)))))

;; -------------------------------------------------------------------- buttons

(define (ui-button-width label) (+ 24 (text-width label 'ui)))

(define-part (ui-draw-button ui-draw-button* x y w h flags label)
  (define r (if (has? flags 'pill) (/ h 2) (ui-radius)))
  (define base (cond [(has? flags 'primary) (theme 'accent)]
                     [(has? flags 'danger) (theme 'red)]
                     [(has? flags 'selected) (mix 'control-bg 'accent 0.35)]
                     [else (theme 'control-bg)]))
  (define strong? (or (has? flags 'primary) (has? flags 'danger)))
  (define bg (cond [(has? flags 'pressed) (mix base 'text 0.22)]
                   [(has? flags 'hover) (mix base 'text 0.10)]
                   [else base]))
  (unless (and (has? flags 'quiet) (not (or (has? flags 'hover) (has? flags 'pressed)
                                            (has? flags 'selected))))
    (fill-box x y w h bg r)
    (unless (or strong? (has? flags 'quiet)) (stroke-box x y w h (alpha 'text 0.10) 1 r)))
  (when (has? flags 'focused) (focus-ring x y w h r))
  (text-draw-centered x y w h (text-fit label (- w 8) 'ui)
                      (cond [(has? flags 'primary) 'accent-ink]
                            [(has? flags 'danger) (color-readable-on 'red)]
                            [else 'text])
                      'ui))

(define-opts (ui-button u id x y w h label press . opts)
  (with-state (u opts)
    (ui-draw-button x y w h (flags-of u id opts) label)
    (ui-region! u id x y w h 'press press 'focus #t 'tip (opt opts 'tip))))

;; Buttons side by side as a group: ((id label thunk) ...).
(define-opts (ui-linked u id x y h items . opts)
  (for/fold ([x x]) ([it (in-list items)])
    (define w (ui-button-width (cadr it)))
    (apply ui-button u (cons id (car it)) x y w h (cadr it) (caddr it) opts)
    (+ x w 1)))

;; A bar of buttons, left to right, wrapping: ((id label thunk opt ...) ...).
;; Returns where it ends below.
(define (ui-toolbar u id x y w items)
  (define h (ui-control-height))
  (define g (ui-gap))
  (define-values (ex ey)
    (for/fold ([cx x] [cy y]) ([it (in-list items)])
      (define bw (ui-button-width (cadr it)))
      (define wrap? (and (> cx x) (> (+ cx bw) (+ x w))))
      (define bx (if wrap? x cx))
      (define by (if wrap? (+ cy h 4) cy))
      (apply ui-button u (cons id (car it)) bx by bw h (cadr it) (caddr it) (cdddr it))
      (values (+ bx bw g) by)))
  (+ ey h))

;; ------------------------------------------------------------------ on and off

(define-part (ui-draw-check ui-draw-check* x y s flags on?)
  (define r (min 4 (ui-radius)))
  (fill-box x y s s (if on? 'accent 'field-bg) r)
  (unless on? (stroke-box x y s s (if (has? flags 'hover) 'text-dim 'control-border) 1.2 r))
  (when on?
    (draw-polyline (list (cons (+ x (* 0.24 s)) (+ y (* 0.52 s)))
                         (cons (+ x (* 0.43 s)) (+ y (* 0.71 s)))
                         (cons (+ x (* 0.77 s)) (+ y (* 0.30 s))))
                   'accent-ink 2)))

(define-opts (ui-checkbox u id x y w h label on? set . opts)
  (with-state (u opts)
    (define s 16)
    (define f (flags-of u id opts))
    (ui-draw-check x (+ y (/ (- h s) 2)) s f on?)
    (when (has? f 'focused) (focus-ring x (+ y (/ (- h s) 2)) s s 4))
    (draw-text (+ x s 8) (ty y h 'ui) (text-fit label (- w s 8) 'ui) 'text 'ui)
    (ui-region! u id x y (min w (+ s 8 (text-width label 'ui))) h
                'press (lambda () (set (not on?))) 'focus #t 'tip (opt opts 'tip))))

(define-opts (ui-radio u id x y w h label on? press . opts)
  (with-state (u opts)
    (define f (flags-of u id opts))
    (define cy (+ y (/ h 2)))
    (define cx (+ x 8))
    (fill-circle cx cy 8 (if on? 'accent 'field-bg))
    (if on?
        (fill-circle cx cy 3 'accent-ink)
        (stroke-circle cx cy 7.5 (if (has? f 'hover) 'text-dim 'control-border) 1.2))
    (when (has? f 'focused) (stroke-circle cx cy 10 (alpha 'accent 0.75) 2))
    (draw-text (+ x 24) (ty y h 'ui) (text-fit label (- w 24) 'ui) 'text 'ui)
    (ui-region! u id x y (min w (+ 24 (text-width label 'ui))) h
                'press press 'focus #t 'tip (opt opts 'tip))))

(define-part (ui-draw-switch ui-draw-switch* x y w h flags on?)
  (fill-box x y w h (if on? 'accent (mix 'control-bg 'text 0.15)) (/ h 2))
  (fill-circle (if on? (- (+ x w) (/ h 2)) (+ x (/ h 2))) (+ y (/ h 2)) (- (/ h 2) 2.5)
               (if on? 'accent-ink 'text)))

(define-opts (ui-toggle u id x y w h label on? set . opts)
  (with-state (u opts)
    (define f (flags-of u id opts))
    (define sw 34) (define sh 18)
    (define sy (+ y (/ (- h sh) 2)))
    (ui-draw-switch x sy sw sh f on?)
    (when (has? f 'focused) (focus-ring x sy sw sh (/ sh 2)))
    (draw-text (+ x sw 8) (ty y h 'ui) (text-fit label (- w sw 8) 'ui) 'text 'ui)
    (ui-region! u id x y (min w (+ sw 8 (text-width label 'ui))) h
                'press (lambda () (set (not on?))) 'focus #t 'tip (opt opts 'tip))))

;; ---------------------------------------------------------------- one of several
;; choices: (("Label" . value) ...)

(define (ui-segmented-width choices)
  (for/sum ([c (in-list choices)]) (ui-button-width (car c))))

(define-opts (ui-segmented u id x y w h choices value set . opts)
  (with-state (u opts)
    (define cw (/ w (max 1 (length choices))))
    (define r (ui-radius))
    (fill-box x y w h (mix 'bg-0 'text 0.06) r)
    (for ([c (in-list choices)] [i (in-naturals)])
      (define cid (cons id i))
      (define on? (equal? (cdr c) value))
      (define cx (+ x (* i cw)))
      (cond [on? (fill-box (+ cx 2) (+ y 2) (- cw 4) (- h 4) 'accent (max 0 (- r 1)))]
            [(ui-hover? u cid)
             (fill-box (+ cx 2) (+ y 2) (- cw 4) (- h 4) (alpha 'text 0.09) (max 0 (- r 1)))])
      (text-draw-centered cx y cw h (text-fit (car c) (- cw 6) 'ui)
                          (if on? 'accent-ink 'text) 'ui)
      (ui-region! u cid cx y cw h 'press (lambda () (set (cdr c))) 'tip (opt opts 'tip)))))

;; Tabs across a view's top; returns their height.
(define (ui-tabs u id x y w choices value set)
  (define h (+ 4 (ui-control-height)))
  (fill-box x (+ y h -1) w 1 (alpha 'text 0.12))
  (for/fold ([cx (+ x 8)]) ([c (in-list choices)] [i (in-naturals)])
    (define cid (cons id i))
    (define on? (equal? (cdr c) value))
    (define cw (+ 24 (text-width (car c) 'ui)))
    (when (and (ui-hover? u cid) (not on?))
      (fill-box cx (+ y 3) cw (- h 8) (alpha 'text 0.07) (ui-radius)))
    (text-draw-centered cx y cw h (car c) (if on? 'text 'text-dim) (if on? 'ui-bold 'ui))
    (when on? (fill-box (+ cx 8) (+ y h -3) (- cw 16) 3 'accent 1.5))
    (ui-region! u cid cx y cw h 'press (lambda () (set (cdr c))) 'focus #t)
    (+ cx cw))
  h)

;; A list to choose a page from, down the side.
(define (ui-nav u id x y w choices value set)
  (define h (+ 4 (ui-control-height)))
  (for/fold ([y y]) ([c (in-list choices)] [i (in-naturals)])
    (define cid (cons id i))
    (define on? (equal? (cdr c) value))
    (cond [on? (fill-box x y w h (alpha 'accent 0.25) (ui-radius))]
          [(ui-hover? u cid) (fill-box x y w h (alpha 'text 0.07) (ui-radius))])
    (draw-text (+ x 10) (ty y h 'ui) (text-fit (car c) (- w 20) 'ui)
               (if on? 'text 'text-dim) (if on? 'ui-bold 'ui))
    (ui-region! u cid x y w h 'press (lambda () (set (cdr c))) 'focus #t)
    (+ y h 2)))

(define-opts (ui-dropdown u id x y w h choices value set . opts)
  (with-state (u opts)
    (define f (flags-of u id opts))
    (define now (for/first ([c (in-list choices)] #:when (equal? (cdr c) value)) (car c)))
    (define r (ui-radius))
    (fill-box x y w h (if (has? f 'hover) (mix 'control-bg 'text 0.08) 'control-bg) r)
    (stroke-box x y w h (alpha 'text 0.10) 1 r)
    (when (has? f 'focused) (focus-ring x y w h r))
    (draw-text (+ x 10) (ty y h 'ui) (text-fit (or now "—") (- w 32) 'ui) 'text 'ui)
    (define ax (+ x w -14))
    (define ay (+ y (/ h 2)))
    (draw-polyline (list (cons (- ax 4) (- ay 2)) (cons ax (+ ay 2)) (cons (+ ax 4) (- ay 2)))
                   'text-dim 1.5)
    (ui-region! u id x y w h
                'press (lambda ()
                         (ui-open-menu! u x (+ y h 2)
                                        (for/list ([c (in-list choices)])
                                          (list (car c) (lambda () (set (cdr c)))))
                                        'width w))
                'focus #t 'tip (opt opts 'tip))))

;; Tags to show, or to choose among; returns where they end below.
(define-opts (ui-chips u id x y w chips . opts)
  (define h (+ 6 (ceil->int (font-line-height 'ui-small))))
  (define on-press (opt opts 'on-press))
  (define selected (opt opts 'selected '()))
  (define-values (ex ey)
    (for/fold ([cx x] [cy y]) ([c (in-list chips)])
      (define cw (+ 16 (text-width c 'ui-small)))
      (define wrap? (and (> cx x) (> (+ cx cw) (+ x w))))
      (define bx (if wrap? x cx))
      (define by (if wrap? (+ cy h 4) cy))
      (define cid (cons id c))
      (define on? (member c selected))
      (fill-box bx by cw h (if on? 'accent (alpha 'text (if (ui-hover? u cid) 0.2 0.11))) (/ h 2))
      (text-draw-centered bx by cw h c (if on? 'accent-ink 'text) 'ui-small)
      (when on-press (ui-region! u cid bx by cw h 'press (lambda () (on-press c))))
      (values (+ bx cw 6) by)))
  (+ ey h))

;; --------------------------------------------------------------------- numbers

(define (ui-slider-height) (max 22 (- (ui-control-height) 4)))
(define-opts (ui-slider u id x y w value lo hi set . opts)
  (with-state (u opts)
    (define h (ui-slider-height))
    (define step (opt opts 'step (if (and (exact-integer? lo) (exact-integer? hi)) 1 #f)))
    (define r 7)
    (define k (if (= lo hi) 0 (clamp (/ (- value lo) (- hi lo)) 0 1)))
    (define cy (+ y (/ h 2)))
    (define kx (+ x r (* k (- w r r))))
    (define f (flags-of u id opts))
    (fill-box (+ x 2) (- cy 2) (- w 4) 4 (alpha 'text 0.18) 2)
    (fill-box (+ x 2) (- cy 2) (- kx x 2) 4 'accent 2)
    (fill-circle kx cy (if (or (has? f 'hover) (has? f 'pressed)) 8 r) 'accent)
    (fill-circle kx cy 3 'accent-ink)
    (when (has? f 'focused) (stroke-circle kx cy 10 (alpha 'accent 0.7) 2))
    (define (snap v)
      (define c (clamp v lo hi))
      (if step
          (let ([s (* step (round (/ (- c lo) step)))])
            (let ([q (clamp (+ lo s) lo hi)])
              (if (and (integer? q) (exact-integer? lo)) (round->int q) q)))
          (exact->inexact c)))
    (define (to px) (set (snap (+ lo (* (- hi lo) (clamp (/ (- px x r) (max 1 (- w r r))) 0 1))))))
    (define by (or step (/ (- hi lo) 50.0)))
    (ui-region! u id x y w h
                'down (lambda (mx my b c) (to mx))
                'drag (lambda (mx my) (to mx))
                'key (lambda (key mods)
                       (case key
                         [(left down) (set (snap (- value by))) #t]
                         [(right up) (set (snap (+ value by))) #t]
                         [else #f]))
                'focus #t 'tip (opt opts 'tip))))

(define-opts (ui-stepper u id x y value lo hi set . opts)
  (with-state (u opts)
    (define h (ui-control-height))
    (define step (opt opts 'step 1))
    (define vw (opt opts 'width 52))
    (ui-button u (cons id '-) x y h h "−" (lambda () (set (max lo (- value step)))))
    (fill-box (+ x h 2) y vw h 'field-bg (ui-radius))
    (text-draw-centered (+ x h 2) y vw h (format "~a" value) 'text 'ui)
    (ui-region! u id (+ x h 2) y vw h
                'wheel (lambda (dx dy) (set (clamp (+ value (if (> dy 0) step (- step))) lo hi)))
                'tip (opt opts 'tip))
    (ui-button u (cons id '+) (+ x h vw 4) y h h "+" (lambda () (set (min hi (+ value step)))))))

(define (ui-progress u x y w h k [c 'accent])
  (fill-box x y w h (alpha 'text 0.14) (/ h 2))
  (fill-box x y (max h (* w (clamp k 0 1))) h c (/ h 2)))

;; A swatch for each of some colors.
(define (ui-swatches u id x y colors value set [s 24])
  (for ([c (in-list colors)] [i (in-naturals)])
    (define cx (+ x (* i (+ s 8))))
    (define cid (cons id i))
    (fill-circle (+ cx (/ s 2)) (+ y (/ s 2)) (/ s 2) c)
    (when (equal? c value)
      (stroke-circle (+ cx (/ s 2)) (+ y (/ s 2)) (+ 3 (/ s 2)) 'text 2))
    (ui-region! u cid cx y s s 'press (lambda () (set c)))))

;; ------------------------------------------------------------------------ text

(define (caret-x text i f) (text-width (substring text 0 i) f))
(define (x->index text px f)
  (let loop ([i 0])
    (cond [(= i (string-length text)) i]
          [(< px (/ (+ (caret-x text i f) (caret-x text (add1 i) f)) 2)) i]
          [else (loop (add1 i))])))

;; The edit a widget remembers, for the text it is given now.
(define (edit-state u id text)
  (define e (ui-memo u id 'edit))
  (if (and e (string=? (edit-text e) text)) e (edit-of text)))
(define (edit-set! u id old new set)
  (ui-memo! u id 'edit new)
  (unless (string=? (edit-text old) (edit-text new))
    (define past (ui-memo u id 'past '()))
    (ui-memo! u id 'past (cons old (if (> (length past) 100) (take past 100) past)))
    (set (edit-text new)))
  (redraw! u))
(define (edit-undo! u id set)
  (define past (ui-memo u id 'past '()))
  (when (pair? past)
    (ui-memo! u id 'past (cdr past))
    (ui-memo! u id 'edit (car past))
    (set (edit-text (car past)))))

(define (ui-open-text-menu! u x y copy paste)
  (ui-open-menu! u x y
    (list (list "Copy" (and copy (not (equal? copy "")) (lambda () (clipboard-put! copy))))
          (list "Paste" (and paste (lambda () (paste (clipboard-text))))))))

(define-opts (ui-text-field u id x y w h text set . opts)
  (with-state (u opts)
    (define f (opt opts 'font 'ui))
    (define focused? (equal? (ui-focus u) id))
    (define e (edit-state u id text))
    (ui-memo! u id 'edit e)
    ;; several keys may come between two draws: each starts from the last
    (define (now) (ui-memo u id 'edit e))
    (define secret? (opt opts 'secret))
    (define shown (if secret? (make-string (string-length text) #\•) text))
    (define r (ui-radius))
    (fill-box x y w h 'field-bg r)
    (stroke-box x y w h (cond [focused? (theme 'accent)]
                              [(ui-hover? u id) (theme 'text-faint)]
                              [else (theme 'control-border)])
                (if focused? 1.5 1) r)
    (define inner (- w 16))
    (define cx (caret-x shown (edit-caret e) f))
    (define scroll
      (if focused?
          (let* ([s (ui-memo u id 'scroll 0)]
                 [s (if (> (- cx s) inner) (- cx inner) s)]
                 [s (if (< (- cx s) 0) cx s)])
            (ui-memo! u id 'scroll s)
            s)
          0))
    (define tx (- (+ x 8) scroll))
    (define tyy (ty y h f))
    (with-clip ((+ x 4) y (- w 8) h)
      (when (and focused? (edit-selection? e))
        (define a (caret-x shown (edit-from e) f))
        (define b (caret-x shown (edit-to e) f))
        (fill-box (+ tx a) (+ y 4) (- b a) (- h 8) 'selection))
      (if (string=? shown "")
          (draw-text (+ x 8) tyy (opt opts 'placeholder "") 'text-faint f)
          (draw-text tx tyy shown 'text f))
      (when focused? (fill-box (+ tx cx) (+ y 5) 1.5 (- h 10) 'accent)))
    (define (index px) (x->index shown (- px tx) f))
    (define on-enter (opt opts 'on-enter))
    (define on-key (opt opts 'on-key))
    (ui-region! u id x y w h 'focus #t 'cursor 'ibeam 'tip (opt opts 'tip)
      'down (lambda (mx my b clicks)
              (ui-memo! u id 'edit
                        (case clicks
                          [(2) (edit-select-word (now) (index mx))]
                          [(3) (edit-select-all (now))]
                          [else (edit-move (now) (index mx))])))
      'drag (lambda (mx my)
              (ui-memo! u id 'edit (edit-move (now) (index mx) #t))
              (redraw! u))
      'menu (lambda (mx my)
              (ui-open-text-menu! u mx my (edit-selected (now))
                                  (lambda (s) (edit-set! u id (now) (edit-insert (now) s) set))))
      'key (lambda (key mods)
             (cond
               [(and on-key (on-key key mods)) #t]
               [(and on-enter (eq? key 'return)) (on-enter) #t]
               [(and (eqv? key #\z) (command-key? mods)) (edit-undo! u id set) #t]
               [else
                (define n (edit-key (now) key mods))
                (and n (begin (edit-set! u id (now) n set) #t))]))
      'text (lambda (s) (edit-set! u id (now) (edit-insert (now) s) set)))))

;; Text of many lines, not wrapped; scrolls both ways by itself.
(define-opts (ui-text-area u id x y w h text set . opts)
  (with-state (u opts)
    (define f (opt opts 'font 'ui))
    (define lh (+ 3 (ceil->int (font-line-height f))))
    (define focused? (equal? (ui-focus u) id))
    (define e (edit-state u id text))
    (ui-memo! u id 'edit e)
    ;; several keys may come between two draws: each starts from the last
    (define (now) (ui-memo u id 'edit e))
    (define lines (regexp-split #rx"\n" text))
    (define r (ui-radius))
    (fill-box x y w h 'field-bg r)
    (stroke-box x y w h (if focused? 'accent 'control-border) (if focused? 1.5 1) r)
    (define-values (cl cc) (position->line+col text (edit-caret e)))
    (define cx (caret-x (list-ref lines cl) cc f))
    (define view-h (- h 12))
    (define total (* lh (length lines)))
    (define top
      (let* ([s (ui-memo u id 'top 0)]
             [moved? (not (equal? (ui-memo u id 'caret-seen) (edit-caret e)))]
             [cy (* lh cl)]
             [s (if (and moved? focused? (> (+ cy lh) (+ s view-h))) (- (+ cy lh) view-h) s)]
             [s (if (and moved? focused? (< cy s)) cy s)]
             [s (clamp s 0 (max 0 (- total view-h)))])
        (ui-memo! u id 'caret-seen (edit-caret e))
        (ui-memo! u id 'top s)
        s))
    (define left
      (let* ([s (ui-memo u id 'left 0)]
             [s (if (> (- cx s) (- w 20)) (- cx (- w 20)) s)]
             [s (if (< (- cx s) 0) (max 0 (- cx 20)) s)])
        (ui-memo! u id 'left s)
        s))
    (define tx (- (+ x 8) left))
    (define y0 (- (+ y 6) top))
    (with-clip ((+ x 3) (+ y 3) (- w 6) (- h 6))
      (when (and (string=? text "") (opt opts 'placeholder))
        (draw-text tx y0 (opt opts 'placeholder) 'text-faint f))
      (for/fold ([pos 0]) ([l (in-list lines)] [i (in-naturals)])
        (define ly (+ y0 (* i lh)))
        (define n (string-length l))
        (when (and (> (+ ly lh) y) (< ly (+ y h)))
          (when (and focused? (edit-selection? e)
                     (<= (edit-from e) (+ pos n)) (>= (edit-to e) pos))
            (define a (max 0 (- (edit-from e) pos)))
            (define b (min n (- (edit-to e) pos)))
            (when (<= a b)
              (fill-box (+ tx (caret-x l a f)) ly
                        (+ (- (caret-x l b f) (caret-x l a f))
                           (if (> (edit-to e) (+ pos n)) 5 0))
                        lh 'selection)))
          (draw-text tx ly l 'text f))
        (+ pos n 1))
      (when focused? (fill-box (+ tx cx) (+ y0 (* cl lh)) 1.5 lh 'accent)))
    (define (index px py)
      (define l (clamp (floor->int (/ (- py y0) lh)) 0 (sub1 (length lines))))
      (line+col->position text l (x->index (list-ref lines l) (- px tx) f)))
    (define on-key (opt opts 'on-key))
    (ui-region! u id x y w h 'focus #t 'cursor 'ibeam
      'down (lambda (mx my b clicks)
              (ui-memo! u id 'edit
                        (case clicks
                          [(2) (edit-select-word (now) (index mx my))]
                          [(3) (let ([i (index mx my)])
                                 (edit text (line-end text i) (line-start text i)))]
                          [else (edit-move (now) (index mx my))])))
      'drag (lambda (mx my)
              (ui-memo! u id 'edit (edit-move (now) (index mx my) #t))
              (redraw! u))
      'wheel (lambda (dx dy)
               (ui-memo! u id 'top (clamp (- (ui-memo u id 'top 0) (* dy lh 2)) 0 (max 0 (- total view-h))))
               (redraw! u))
      'menu (lambda (mx my)
              (ui-open-text-menu! u mx my (edit-selected (now))
                                  (lambda (s) (edit-set! u id (now) (edit-insert (now) s) set))))
      'key (lambda (key mods)
             (cond
               [(and on-key (on-key key mods)) #t]
               [(and (eqv? key #\z) (command-key? mods)) (edit-undo! u id set) #t]
               [else
                (define n (edit-key (now) key mods #:multiline? #t))
                (and n (begin (edit-set! u id (now) n set) #t))]))
      'text (lambda (s) (edit-set! u id (now) (edit-insert (now) s) set)))
    (ui-bar u id x y w h top (+ total 12))))

;; --------------------------------------------------------------------- scrolling

(define (bar-shows? u x y w h)
  (case (theme 'scrollbar-show)
    [(hover) (and (>= (ui-mx u) x) (< (ui-mx u) (+ x w))
                  (>= (ui-my u) y) (< (ui-my u) (+ y h)))]
    [else #t]))
(define (ui-scrollbar-inset side)
  (if (eq? side (theme 'scrollbar-side)) 12 0))

(define-part (ui-draw-scrollbar ui-draw-scrollbar* x y w h from to flags)
  (define a (cond [(has? flags 'pressed) 0.5] [(has? flags 'hover) 0.38] [else 0.22]))
  (fill-box (+ x 2) (+ y (* from h)) (- w 4) (max 18 (* (- to from) h))
            (alpha 'text a) (/ (- w 4) 2)))

;; A scroll view: body draws its content starting at top, and returns the y
;; where the content ends.
(define-opts (ui-scroll u id x y w h body . opts)
  (define total0 (ui-memo u id 'total h))
  (define top (clamp (ui-memo u id 'top 0) 0 (max 0 (- total0 h))))
  (define (scroll! dx dy)
    (ui-memo! u id 'top (clamp (- (ui-memo u id 'top 0) (* dy 36)) 0 (max 0 (- (ui-memo u id 'total h) h))))
    (redraw! u))
  ;; under the content, so that the content's own regions come first
  (ui-region! u id x y w h 'wheel scroll! 'keep-focus #t)
  (define outer (and (pair? (ui-clips u)) (car (ui-clips u))))
  (define-values (cx cy cw ch) (cut x y w h outer))
  (set-ui-clips! u (cons (list cx cy cw ch) (ui-clips u)))
  (define end
    (with-clip (x y w h) (body (- y top))))
  (set-ui-clips! u (cdr (ui-clips u)))
  (define total (max 0 (- end (- y top))))
  (ui-memo! u id 'total total)
  (when (and (> top 0) (> top (- total h)))
    (ui-memo! u id 'top (max 0 (- total h))))
  (ui-bar u id x y w h top total)
  (void))

;; The bar of a view, with a region to drag it by.
(define (ui-bar u id x y w h top total)
  (when (and (> total h) (> h 30) (bar-shows? u x y w h))
    (define bx (if (eq? (theme 'scrollbar-side) 'left) (+ x 1) (+ x w -11)))
    (define bid (cons id 'bar))
    (define by (+ y 3))
    (define bh (- h 6))
    (ui-draw-scrollbar bx by 10 bh (/ top total) (min 1 (/ (+ top h) total))
                       (flags-of u bid '()))
    (define (to my grab)
      (ui-memo! u id 'top (clamp (* (/ (- my by grab) bh) total) 0 (- total h)))
      (redraw! u))
    (ui-region! u bid bx y 10 h 'keep-focus #t
                'wheel (lambda (dx dy)
                         (ui-memo! u id 'top (clamp (- (ui-memo u id 'top 0) (* dy 36)) 0 (- total h)))
                         (redraw! u))
                'down (lambda (mx my b c)
                        (define t0 (* bh (/ top total)))
                        (define t1 (* bh (/ (+ top h) total)))
                        (define at (- my by))
                        (define grab (if (and (>= at t0) (<= at t1)) (- at t0) (/ (- t1 t0) 2)))
                        (ui-memo! u id 'grab grab)
                        (to my grab))
                'drag (lambda (mx my) (to my (ui-memo u id 'grab 0))))))

;; Scrolls so that what lies from y to y+h of the content is in view.
(define (ui-reveal! u id from to view)
  (define top (ui-memo u id 'top 0))
  (cond [(< from top) (ui-memo! u id 'top from)]
        [(> to (+ top view)) (ui-memo! u id 'top (- to view))]))
(define (ui-scroll-to! u id top) (ui-memo! u id 'top top) (redraw! u))

;; --------------------------------------------------------------------- tables
;; columns: ((key "Title" width flag ...) ...); a width of 0 takes what's left.

(define (ui-table-row-height) (+ 8 (ceil->int (font-line-height 'ui))))

(define (column-widths u id columns w)
  (define widths
    (for/list ([c (in-list columns)]) (ui-memo u id (list 'width (car c)) (caddr c))))
  (define used (apply + widths))
  (define stretch (count zero? widths))
  (for/list ([cw (in-list widths)])
    (if (zero? cw) (max 60 (/ (- w used 12) (max 1 stretch))) cw)))

(define (ui-draw-cell x y w h text flags [f 'ui])
  (define c (if (has? flags 'selected) 'text (if (has? flags 'dim) 'text-dim 'text)))
  (define s (text-fit text (- w 12) f))
  (if (has? flags 'right)
      (draw-text (- (+ x w) 6 (text-width s f)) (ty y h f) s c f)
      (draw-text (+ x 6) (ty y h f) s c f)))

;; cell is (row key x y w h flags) -> void, or -> a string to draw.
(define-opts (ui-table u id x y w h columns rows selected select cell . opts)
  (define rh (opt opts 'row-height (ui-table-row-height)))
  (define header? (not (opt-flag? opts 'no-header)))
  (define hh (if header? (+ 2 rh) 0))
  (define widths (column-widths u id columns w))
  (define on-open (opt opts 'on-open))
  (define on-menu (opt opts 'on-menu))
  (define sort-key (opt opts 'sort))
  (define on-sort (opt opts 'on-sort))
  (define tip (opt opts 'tip))
  (define vec (list->vector rows))
  (define n (vector-length vec))
  (define total (* n rh))
  (define vh (max 0 (- h hh)))
  (define top (clamp (ui-memo u id 'top 0) 0 (max 0 (- total vh))))
  (define (scroll! dx dy)
    (ui-memo! u id 'top (clamp (- (ui-memo u id 'top 0) (* dy rh 1.5)) 0 (max 0 (- total vh))))
    (redraw! u))
  (define (move! step)
    (when (> n 0)
      (define i (for/first ([r (in-vector vec)] [i (in-naturals)] #:when (equal? r selected)) i))
      (define j (if i (clamp (+ i step) 0 (sub1 n)) 0))
      (select (vector-ref vec j))
      (ui-reveal! u id (* j rh) (* (add1 j) rh) vh)))
  (ui-region! u id x y w h 'wheel scroll! 'focus #t
              'key (lambda (key mods)
                     (case key
                       [(up) (move! -1) #t]
                       [(down) (move! 1) #t]
                       [(pageup) (move! (- (max 1 (quotient (floor->int vh) rh)))) #t]
                       [(pagedown) (move! (max 1 (quotient (floor->int vh) rh))) #t]
                       [(return) (and on-open selected (begin (on-open selected) #t))]
                       [else #f])))
  (define outer (and (pair? (ui-clips u)) (car (ui-clips u))))
  (define-values (kx ky kw kh) (cut x (+ y hh) w vh outer))
  (set-ui-clips! u (cons (list kx ky kw kh) (ui-clips u)))
  (with-clip (x (+ y hh) w vh)
    (for ([i (in-range (max 0 (floor->int (/ top rh)))
                       (min n (add1 (ceil->int (/ (+ top vh) rh)))))])
      (define row (vector-ref vec i))
      (define ry (+ y hh (- (* i rh) top)))
      (define rid (list id 'row i))
      (define sel? (and selected (equal? row selected)))
      (cond [sel? (fill-box (+ x 2) ry (- w 4) rh 'selection (min 4 (ui-radius)))]
            [(ui-hover? u rid) (fill-box (+ x 2) ry (- w 4) rh (alpha 'text 0.06) (min 4 (ui-radius)))])
      (for/fold ([cx (+ x 4)]) ([c (in-list columns)] [cw (in-list widths)])
        (define flags (append (cdddr c) (if sel? '(selected) '())))
        (define r (cell row (car c) cx ry cw rh flags))
        (when (string? r) (ui-draw-cell cx ry cw rh r flags))
        (+ cx cw))
      (ui-region! u rid x ry w rh 'keep-focus #t
                  'wheel scroll!
                  'tip (and tip (ui-hover? u rid) (tip row))
                  'down (lambda (mx my b c) (set-ui-focus! u id) (select row))
                  'open (and on-open (lambda () (on-open row)))
                  'menu (and on-menu (lambda (mx my) (select row) (on-menu row mx my))))))
  (set-ui-clips! u (cdr (ui-clips u)))
  (ui-bar u id x (+ y hh) w vh top total)
  (when header?
    (fill-box x y w hh (mix 'bg-2 'text 0.03))
    (fill-box x (+ y hh -1) w 1 (alpha 'text 0.12))
    (for/fold ([cx (+ x 4)]) ([c (in-list columns)] [cw (in-list widths)])
      (define label (string-append (cadr c)
                                   (cond [(not (and sort-key (equal? (car sort-key) (car c)))) ""]
                                         [(cdr sort-key) " ▾"] [else " ▴"])))
      (ui-draw-cell cx y cw hh label (cons 'dim (cdddr c)) 'ui-small-bold)
      (when on-sort
        (ui-region! u (list id 'head (car c)) cx y cw hh 'press (lambda () (on-sort (car c)))))
      (define did (list id 'divider (car c)))
      (define ex (+ cx cw))
      (when (or (ui-hover? u did) (ui-active? u did))
        (fill-box (- ex 1) y 2 hh 'accent))
      (ui-region! u did (- ex 4) y 8 hh 'cursor 'size-e/w
                  'drag (lambda (mx my)
                          (ui-memo! u id (list 'width (car c)) (max 30 (- mx cx)))
                          (redraw! u)))
      ex)))

;; A table whose first column is a tree. children returns a node's children.
(define-opts (ui-tree u id x y w h columns roots children selected select cell . opts)
  (define (expanded? n) (hash-ref (tree-state u id) n #f))
  (define rows
    (let walk ([ns roots] [depth 0])
      (append* (for/list ([n (in-list ns)])
                 (cons (cons depth n)
                       (if (expanded? n) (walk (children n) (add1 depth)) '()))))))
  (define sel (for/first ([r (in-list rows)] #:when (equal? (cdr r) selected)) r))
  (define on-open (opt opts 'on-open))
  (define on-menu (opt opts 'on-menu))
  (define row-h (opt opts 'row-height (ui-table-row-height)))
  (define head? (not (opt-flag? opts 'no-header)))
  (apply ui-table u id x y w h columns rows sel
         (lambda (r) (select (cdr r)))
         (lambda (r key cx cy cw ch flags)
           (cond
             [(equal? key (car (car columns)))
              (define ix (+ cx (* 16 (car r))))
              (define kids? (pair? (children (cdr r))))
              (when kids?
                (define mx (+ ix 8)) (define my (+ cy (/ ch 2)))
                (draw-polyline (if (expanded? (cdr r))
                                   (list (cons (- mx 4) (- my 2)) (cons mx (+ my 2)) (cons (+ mx 4) (- my 2)))
                                   (list (cons (- mx 2) (- my 4)) (cons (+ mx 2) my) (cons (- mx 2) (+ my 4))))
                               'text-dim 1.5)
                (ui-overlay-region! u (list id 'arrow (cdr r)) ix cy 16 ch
                                    (lambda () (ui-tree-toggle! u id (cdr r)))))
              (cell (cdr r) key (+ ix 14) cy (- cw (* 16 (car r)) 14) ch flags)]
             [else (cell (cdr r) key cx cy cw ch flags)]))
         (append (if on-open (list 'on-open (lambda (r) (on-open (cdr r)))) '())
                 (if on-menu (list 'on-menu (lambda (r mx my) (on-menu (cdr r) mx my))) '())
                 (if head? '() '(no-header))
                 (list 'row-height row-h)))
  (for ([a (in-list (reverse (ui-memo u id 'arrows '())))])
    (apply (lambda (aid ax ay aw ah press)
             (when (and (>= ay y) (< (+ ay (/ ah 2)) (+ y h)))
               (ui-region! u aid ax ay aw ah 'keep-focus #t 'press press)))
           a))
  (ui-memo! u id 'arrows '()))
(define (ui-overlay-region! u aid x y w h press)
  (define id (car aid))
  (ui-memo! u id 'arrows (cons (list aid x y w h press) (ui-memo u id 'arrows '()))))
(define (tree-state u id)
  (or (ui-memo u id 'open)
      (let ([t (make-hash)]) (ui-memo! u id 'open t) t)))
(define (ui-tree-toggle! u id node)
  (define t (tree-state u id))
  (hash-set! t node (not (hash-ref t node #f)))
  (redraw! u))
(define (ui-tree-expand! u id node) (hash-set! (tree-state u id) node #t) (redraw! u))

;; -------------------------------------------------------------------- laying out

;; Places items left to right, wrapping: (values ((x . y) ...) height).
(define (ui-flow x y w gap sizes)
  (let loop ([s sizes] [cx x] [cy y] [row 0] [out '()])
    (cond
      [(null? s) (values (reverse out) (- (+ cy row) y))]
      [else
       (define iw (caar s))
       (define ih (cdar s))
       (if (and (> cx x) (> (+ cx iw) (+ x w)))
           (loop s x (+ cy row gap) 0 out)
           (loop (cdr s) (+ cx iw gap) cy (max row ih) (cons (cons cx cy) out)))])))

;; Rows of a label and a control: (label height (lambda (x y w) ...)). A row
;; whose label is #f spans the width. Returns where the form ends.
(define-opts (ui-form u id x y w rows . opts)
  (define lw (+ 16 (text-widest (filter values (map car rows)) 'ui)))
  (define g (opt opts 'gap (ui-gap)))
  (for/fold ([y y]) ([r (in-list rows)])
    (define h (cadr r))
    (when (car r) (draw-text x (ty y h 'ui) (car r) 'text-dim 'ui))
    (if (car r)
        ((caddr r) (+ x lw) y (- w lw))
        ((caddr r) x y w))
    (+ y h g)))
(define (ui-form-height rows) (for/sum ([r (in-list rows)]) (+ (cadr r) (ui-gap))))

;; A boxed list of settings. A row is (title subtitle suffix-width suffix opt
;; ...), where suffix is (lambda (x y w h) ...). Returns where it ends.
(define-opts (ui-rows u id x y w rows . opts)
  (define title (opt opts 'title))
  (define desc (opt opts 'description))
  (define y1 (if title (begin (draw-text x y title 'text 'ui-bold)
                              (+ y 4 (font-line-height 'ui-bold)))
                 y))
  (define y2 (if desc (+ 2 (ui-paragraph u x y1 w desc 'text-faint 'ui-small)) y1))
  (define top (if title (+ y2 4) y2))
  (define rh (+ 14 (ui-control-height)))
  (define n (length rows))
  (ui-card u x top w (* n rh))
  (for ([r (in-list rows)] [i (in-naturals)])
    (define ry (+ top (* i rh)))
    (define press (opt (if (> (length r) 4) (list-tail r 4) '()) 'on-press))
    (define rid (cons id i))
    (when (> i 0) (fill-box (+ x 12) ry (- w 24) 1 (alpha 'text 0.08)))
    (when (and press (ui-hover? u rid))
      (fill-box (+ x 1) (+ ry 1) (- w 2) (- rh 2) (alpha 'text 0.06) 6))
    (when press (ui-region! u rid x ry w rh 'press press 'focus #t))
    (define sw (or (caddr r) 0))
    (cond
      [(cadr r)
       (define a (font-line-height 'ui))
       (define b (font-line-height 'ui-small))
       (define t (+ ry (/ (- rh a b 1) 2)))
       (draw-text (+ x 14) t (text-fit (car r) (- w sw 34) 'ui) 'text 'ui)
       (draw-text (+ x 14) (+ t a 1) (text-fit (cadr r) (- w sw 34) 'ui-small) 'text-faint 'ui-small)]
      [else (draw-text (+ x 14) (ty ry rh 'ui) (text-fit (car r) (- w sw 34) 'ui) 'text 'ui)])
    (when (cadddr r)
      ((cadddr r) (- (+ x w) sw 12) (+ ry (/ (- rh (ui-control-height)) 2)) sw (ui-control-height)))
    (when (and press (not (cadddr r)))
      (define ax (+ x w -20)) (define ay (+ ry (/ rh 2)))
      (draw-polyline (list (cons (- ax 2) (- ay 4)) (cons (+ ax 2) ay) (cons (- ax 2) (+ ay 4)))
                     'text-faint 1.5)))
  (+ top (* n rh)))

(define-opts (ui-switch-row u id title on? set . opts)
  (list title (opt opts 'subtitle) 34
        (lambda (x y w h) (ui-toggle u id x y w h "" on? set))))
(define-opts (ui-entry-row u id title text set . opts)
  (list title (opt opts 'subtitle) (opt opts 'width 200)
        (lambda (x y w h) (ui-text-field u id x y w h text set))))
(define-opts (ui-choice-row u id title choices value set . opts)
  (list title (opt opts 'subtitle) (opt opts 'width 200)
        (lambda (x y w h) (ui-dropdown u id x y w h choices value set))))

;; A width divided at a line that can be dragged. Returns the left's width.
(define-opts (ui-split u id x y w h default . opts)
  (define least (opt opts 'least 80))
  (define k (clamp (ui-memo u id 'at default) least (max least (- w least))))
  (fill-box (+ x k -1) y 1 h (if (or (ui-hover? u id) (ui-active? u id)) 'accent (alpha 'text 0.14)))
  (ui-region! u id (+ x k -4) y 8 h 'cursor 'size-e/w 'keep-focus #t
              'drag (lambda (mx my) (ui-memo! u id 'at (- mx x)) (redraw! u)))
  k)

;; A strip across a view's top, with an action. Returns its height.
(define (ui-banner u id x y w text label press)
  (define h (+ 10 (ui-control-height)))
  (fill-box x y w h (mix 'bg-2 'accent 0.25))
  (define bw (if label (ui-button-width label) 0))
  (draw-text (+ x 12) (ty y h 'ui) (text-fit text (- w bw 36) 'ui) 'text 'ui)
  (when label (ui-button u id (- (+ x w) bw 10) (+ y 5) bw (ui-control-height) label press))
  h)

;; What a view with nothing to show says.
(define-opts (ui-status-page u id x y w h glyph title text . opts)
  (define cy (+ y (/ h 2) -50))
  (text-draw-centered x (- cy 20) w 50 (if (string? glyph) glyph "λ") 'text-faint 'big)
  (text-draw-centered x (+ cy 34) w 24 title 'text 'heading)
  (text-draw-centered x (+ cy 58) w 22 text 'text-dim 'ui)
  (define b (opt opts 'button))
  (when b
    (define bw (ui-button-width (car b)))
    (ui-button u (list id 'button) (+ x (/ (- w bw) 2)) (+ cy 90) bw (ui-control-height)
               (car b) (cadr b) 'primary)))

;; ------------------------------------------------------------- menus and dialogs

;; Entries are (label . thunk), (label thunk) or 'separator; a thunk of #f
;; shows faint. x and y are the window's.
(define-opts (ui-open-menu! u x y entries . opts)
  (define-values (cx cy cw ch) (content-rect (ui-win u)))
  (define m (world-value 'open-menu!))
  (when m
    (m (+ cx x) (+ cy y)
       (for/list ([e (in-list entries)])
         (cond [(symbol? e) e]
               [(procedure? (cdr e)) (list (car e) (cdr e))]
               [(not (cdr e)) (list (car e) #f)]
               [else e]))
       #:width (or (opt opts 'width) 0))))

;; A dialog over the window, for as long as the app draws it. Buttons are
;; (label thunk flag ...); Return presses the last, Escape calls dismiss.
(define (ui-dialog u id title text buttons dismiss)
  (ui-sheet u id title 360
            (lambda (w) (+ 6 (* (+ 2 (font-line-height 'ui)) (length (text-wrap text w 'ui)))))
            (lambda (x y w) (ui-paragraph u x y w text))
            buttons dismiss))

;; A dialog whose body the app draws: (body x y w).
(define (ui-sheet u id title width height body buttons dismiss)
  (set-ui-modal?! u #t)
  (define (press-last) (when (pair? buttons) ((cadr (last buttons)))))
  (ui-memo! u 'modal 'key
            (lambda (key mods)
              (case key
                [(escape) (dismiss) #t]
                [(return) (press-last) #t]
                [else #f])))
  (ui-overlay! u
    (lambda (ww wh)
      (define w (min width (- ww 20)))
      (define inner (- w 40))
      (define bh (if (procedure? height) (height inner) height))
      (define th (+ 14 (font-line-height 'heading)))
      (define h (+ 20 th bh 16 (ui-control-height) 18))
      (define x (round (/ (- ww w) 2)))
      (define y (round (max 4 (/ (- wh h) 2.4))))
      (fill-box 0 0 ww wh (alpha 0 0.35))
      (ui-region! u (list id 'outside) 0 0 ww wh 'press dismiss)
      (draw-shadow x y w h 12 24 0.5)
      (fill-box x y w h 'popup-bg 12)
      (stroke-box x y w h (alpha 'text 0.14) 1 12)
      (ui-region! u (list id 'inside) x y w h 'keep-focus #t)
      (draw-text (+ x 20) (+ y 18) (text-fit title inner 'heading) 'text 'heading)
      (body (+ x 20) (+ y 18 th) inner)
      (for/fold ([bx (+ x w -20)]) ([b (in-list (reverse buttons))] [i (in-naturals)])
        (define bw (max 76 (ui-button-width (car b))))
        (apply ui-button u (list id 'b (car b)) (- bx bw) (+ y h -18 (- (ui-control-height)))
               bw (ui-control-height) (car b) (cadr b) (cddr b))
        (- bx bw 8)))))

(define (draw-tip u w h)
  (define id (ui-memo u 'tip 'shown))
  (define r (and id (equal? id (ui-hover u)) (region-of u id)))
  (define s (and r (region-opt r 'tip)))
  (when s
    (define lines (text-wrap s 280 'ui-small))
    (define lh (+ 2 (font-line-height 'ui-small)))
    (define tw (+ 16 (text-widest lines 'ui-small)))
    (define th (+ 10 (* lh (length lines))))
    (define x (clamp (+ (ui-mx u) 8) 2 (max 2 (- w tw 2))))
    (define y0 (+ (ui-my u) 20))
    (define y (if (> (+ y0 th) h) (max 2 (- (ui-my u) th 6)) y0))
    (fill-box x y tw th 'popup-bg 5)
    (stroke-box x y tw th (alpha 'text 0.2) 1 5)
    (for ([l (in-list lines)] [i (in-naturals)])
      (draw-text (+ x 8) (+ y 5 (* i lh)) l 'text 'ui-small))))

;; -------------------------------------------------------------------- charts
;; A series is (color value ...), the oldest value first.

(define (chart-top series)
  (max 1e-9 (apply max 0 (append* (map cdr series)))))

(define (ui-draw-line-chart x y w h flags series #:max [top0 #f])
  (define top (or top0 (* 1.08 (chart-top series))))
  (for ([k '(0.25 0.5 0.75 1.0)])
    (fill-box x (+ y (* h (- 1 k))) w 1 (alpha 'text 0.07)))
  (fill-box x (+ y h) w 1 (alpha 'text 0.22))
  (for ([s (in-list series)])
    (define vs (cdr s))
    (define n (length vs))
    (when (> n 1)
      (define pts (for/list ([v (in-list vs)] [i (in-naturals)])
                    (cons (+ x (* w (/ i (sub1 n))))
                          (- (+ y h) (* h (min 1 (/ v top)))))))
      (fill-polygon (append pts (list (cons (+ x w) (+ y h)) (cons x (+ y h))))
                    (alpha (car s) 0.10))
      (draw-polyline pts (car s) 1.8))))

(define (ui-draw-sparkline x y w h flags vals [c 'accent])
  (define top (max 1e-9 (apply max 0 vals)))
  (define n (length vals))
  (when (> n 1)
    (draw-polyline (for/list ([v (in-list vals)] [i (in-naturals)])
                     (cons (+ x (* w (/ i (sub1 n)))) (- (+ y h) (* h (/ v top)))))
                   c 1.5)))

;; Bars, each a list of values stacked; press is called with a bar's index.
(define (ui-bar-chart u id x y w h colors bars #:max [top0 #f] #:labels [labels #f]
                      #:press [press #f] #:tip [tip #f])
  (define n (max 1 (length bars)))
  (define bw (/ w n))
  (define lh (if labels (+ 4 (font-line-height 'ui-small)) 0))
  (define ch (- h lh))
  (define top (or top0 (max 1e-9 (apply max 0 (map (lambda (b) (apply + b)) bars)))))
  (fill-box x (+ y ch) w 1 (alpha 'text 0.22))
  (for ([b (in-list bars)] [i (in-naturals)])
    (define bx (+ x (* i bw)))
    (define bid (list id i))
    (for/fold ([by (+ y ch)]) ([v (in-list b)] [c (in-list colors)])
      (define vh (min (- by y) (* ch (/ v top))))
      (fill-box (+ bx (min 2 (* 0.1 bw))) (- by vh) (max 1 (- bw (min 4 (* 0.2 bw)))) vh
                (if (ui-hover? u bid) (mix c 'text 0.25) c) (min 3 (* 0.15 bw)))
      (- by vh))
    (when labels
      (text-draw-centered bx (+ y ch 3) bw lh (text-fit (list-ref labels i) bw 'ui-small)
                          'text-faint 'ui-small))
    (ui-region! u bid bx y bw ch 'press (and press (lambda () (press i)))
                'tip (and tip (tip i)))))

(define (ui-draw-legend x y w h flags keys)
  (for/fold ([cx x]) ([k (in-list keys)])
    (fill-box cx (+ y (/ h 2) -4) 9 9 (car k) 2)
    (+ 16 (draw-text (+ cx 14) (ty y h 'ui-small) (cdr k) 'text-dim 'ui-small))))

(define (ui-draw-pie cx cy r slices)   ; ((color . value) ...)
  (define total (max 1e-9 (apply + (map cdr slices))))
  (for/fold ([a (/ pi -2)]) ([s (in-list slices)])
    (define b (+ a (* 2 pi (/ (cdr s) total))))
    (define n (max 2 (ceil->int (* 40 (/ (- b a) (* 2 pi))))))
    (fill-polygon (cons (cons cx cy)
                        (for/list ([i (in-range (add1 n))])
                          (define t (+ a (* (- b a) (/ i n))))
                          (cons (+ cx (* r (cos t))) (+ cy (* r (sin t))))))
                  (car s))
    b)
  (void))
