#lang racket/base
;; core/draw: what a window's draw procedure calls. Coordinates are logical
;; pixels from the content's top-left corner. A color is a theme key, a
;; fixnum #xRRGGBB, (alpha c a), or a fill: a gradient or a stipple. Outside a
;; draw procedure these draw nothing, but text is measured all the same.

(require racket/class racket/draw racket/list racket/math
         "base.rkt" "theme.rkt")
(provide fill-box stroke-box fill-circle stroke-circle fill-ellipse
         draw-line draw-polyline fill-polygon stroke-polygon draw-arc
         draw-shadow fill-gradient fill-glow
         draw-text draw-text-up text-width font-line-height font-ascent
         text-draw-centered text-draw-right text-fit text-wrap text-widest
         font font-of font-char-width
         with-clip with-translation with-scale with-turn with-opacity
         with-place draw-image draw-scale
         linear-gradient radial-gradient stipple
         current-draw-dc call-with-dc drawing? clip-rect
         ->color%)

;; ------------------------------------------------------------- the device
;; Each thread has its own: only the thread that is drawing has one.

(define dc-cell (make-thread-cell #f #f))
(define (current-draw-dc) (thread-cell-ref dc-cell))
(define (drawing?) (and (current-draw-dc) #t))
(define-syntax-rule (with-dc (dc) body ...)
  (let ([dc (thread-cell-ref dc-cell)]) (when dc body ...) (void)))

(define (call-with-dc dc thunk)
  (define old (thread-cell-ref dc-cell))
  (dynamic-wind
   (lambda ()
     (thread-cell-set! dc-cell dc)
     (send dc set-smoothing 'smoothed))
   thunk
   (lambda () (thread-cell-set! dc-cell old))))

(define (draw-scale)
  (define dc (current-draw-dc))
  (if dc (let-values ([(sx sy) (send dc get-scale)]) sx) 1.0))

;; ------------------------------------------------------- colors and brushes

(struct gradient (kind x0 y0 x1 y1 r colors))
(struct stippled (ink paper rows [bm #:mutable]))

(define (linear-gradient x0 y0 x1 y1 . colors)
  (gradient 'linear x0 y0 x1 y1 0 colors))
(define (radial-gradient cx cy r . colors)
  (gradient 'radial cx cy cx cy r colors))
;; Rows of # (ink) and . (paper; nothing where paper is #f).
(define (stipple ink paper . rows) (stippled ink paper rows #f))

(define colors (make-hasheqv))
(define (->color% c)
  (define-values (r g b a) (color-parts c))
  (define key (+ (arithmetic-shift (round->int (* 255 (clamp a 0 1))) 24)
                 (arithmetic-shift r 16) (arithmetic-shift g 8) b))
  (or (hash-ref colors key #f)
      (let ([o (make-color r g b (clamp (exact->inexact a) 0.0 1.0))])
        (when (> (hash-count colors) 4000) (hash-clear! colors))
        (hash-set! colors key o)
        o)))

(define brushes (make-hasheq))         ; by color%
(define (solid-brush c)
  (define o (->color% c))
  (or (hash-ref brushes o #f)
      (let ([b (make-brush #:color o #:style 'solid)])
        (when (> (hash-count brushes) 4000) (hash-clear! brushes))
        (hash-set! brushes o b)
        b)))

(define (make-gradient-brush g)
  (define n (max 1 (sub1 (length (gradient-colors g)))))
  (define stops
    (for/list ([c (in-list (gradient-colors g))] [i (in-naturals)])
      (list (/ i n 1.0) (->color% c))))
  (make-brush
   #:gradient
   (if (eq? (gradient-kind g) 'linear)
       (new linear-gradient%
            [x0 (gradient-x0 g)] [y0 (gradient-y0 g)]
            [x1 (gradient-x1 g)] [y1 (gradient-y1 g)] [stops stops])
       (new radial-gradient%
            [x0 (gradient-x0 g)] [y0 (gradient-y0 g)] [r0 0]
            [x1 (gradient-x0 g)] [y1 (gradient-y0 g)]
            [r1 (max 0.01 (gradient-r g))] [stops stops]))))

(define stipple-cache (make-hash))
(define (stipple-bitmap s)
  (define ink (->color% (stippled-ink s)))
  (define paper (and (stippled-paper s) (->color% (stippled-paper s))))
  (define key (list ink paper (stippled-rows s)))
  (hash-ref! stipple-cache key
    (lambda ()
      (define rows (stippled-rows s))
      (define w (string-length (car rows)))
      (define h (length rows))
      (define bm (make-bitmap w h #t))
      (define dc (new bitmap-dc% [bitmap bm]))
      (send dc set-smoothing 'aligned)
      (send dc set-pen "black" 1 'transparent)
      (for ([row (in-list rows)] [y (in-naturals)])
        (for ([ch (in-string row)] [x (in-naturals)])
          (define c (if (char=? ch #\#) ink paper))
          (when c
            (send dc set-brush c 'solid)
            (send dc draw-rectangle x y 1 1))))
      bm)))

(define (brush-of c)
  (define r (resolve-color c))
  (cond [(gradient? r) (make-gradient-brush r)]
        [(stippled? r) (make-brush #:stipple (stipple-bitmap r))]
        [else (solid-brush r)]))

(define no-pen (make-pen #:style 'transparent))
(define no-brush (make-brush #:style 'transparent))

(define (solid-of c)                   ; a pen's color, whatever the fill
  (define r (resolve-color c))
  (cond [(gradient? r) (car (gradient-colors r))]
        [(stippled? r) (stippled-ink r)]
        [else r]))
(define pens (make-hash))
(define (pen-of c w [cap 'round])
  (define o (->color% (solid-of c)))
  (define key (list o w cap))
  (or (hash-ref pens key #f)
      (let ([p (make-pen #:color o #:width w #:cap cap
                         #:join (if (eq? cap 'round) 'round 'miter))])
        (when (> (hash-count pens) 4000) (hash-clear! pens))
        (hash-set! pens key p)
        p)))

;; ------------------------------------------------------------------- shapes

(define (fill-box x y w h c [r 0])
  (with-dc (dc)
    (when (and (> w 0) (> h 0))
      (send dc set-pen no-pen)
      (send dc set-brush (brush-of c))
      (if (> r 0.5)
          (send dc draw-rounded-rectangle x y w h (min r (/ w 2) (/ h 2)))
          (send dc draw-rectangle x y w h)))))

;; The outline lies inside the box.
(define (stroke-box x y w h c [lw 1] [r 0])
  (with-dc (dc)
    (when (and (> w lw) (> h lw))
      (define d (/ lw 2))
      (send dc set-brush no-brush)
      (send dc set-pen (pen-of c lw 'butt))
      (if (> r 0.5)
          (send dc draw-rounded-rectangle (+ x d) (+ y d) (- w lw) (- h lw)
                (max 0.1 (min (- r d) (/ (- w lw) 2) (/ (- h lw) 2))))
          (send dc draw-rectangle (+ x d) (+ y d) (- w lw) (- h lw))))))

(define (fill-ellipse x y w h c)
  (with-dc (dc)
    (send dc set-pen no-pen)
    (send dc set-brush (brush-of c))
    (send dc draw-ellipse x y (max 0 w) (max 0 h))))

(define (fill-circle cx cy r c)
  (fill-ellipse (- cx r) (- cy r) (* 2 r) (* 2 r) c))

(define (stroke-circle cx cy r c [lw 1])
  (with-dc (dc)
    (send dc set-brush no-brush)
    (send dc set-pen (pen-of c lw))
    (send dc draw-ellipse (- cx r) (- cy r) (max 0 (* 2 r)) (max 0 (* 2 r)))))

;; Angles in radians, counterclockwise from three o'clock.
(define (draw-arc cx cy r from to c [lw 1])
  (with-dc (dc)
    (send dc set-brush no-brush)
    (send dc set-pen (pen-of c lw))
    (send dc draw-arc (- cx r) (- cy r) (* 2 r) (* 2 r) from to)))

(define (draw-line x1 y1 x2 y2 c [lw 1])
  (with-dc (dc)
    (send dc set-pen (pen-of c lw))
    (send dc draw-line x1 y1 x2 y2)))

(define (draw-polyline pts c [lw 1])
  (with-dc (dc)
    (when (and (pair? pts) (pair? (cdr pts)))
      (define p (new dc-path%))
      (send p move-to (caar pts) (cdar pts))
      (for ([q (in-list (cdr pts))]) (send p line-to (car q) (cdr q)))
      (send dc set-brush no-brush)
      (send dc set-pen (pen-of c lw))
      (send dc draw-path p))))

(define (fill-polygon pts c)
  (with-dc (dc)
    (when (and (pair? pts) (pair? (cdr pts)))
      (send dc set-pen no-pen)
      (send dc set-brush (brush-of c))
      (send dc draw-polygon pts))))

(define (stroke-polygon pts c [lw 1])
  (with-dc (dc)
    (send dc set-brush no-brush)
    (send dc set-pen (pen-of c lw))
    (send dc draw-polygon pts)))

;; A soft shadow under a box: rings that fade outward.
(define (draw-shadow x y w h [r 8] [size 14] [strength 0.4])
  (with-dc (dc)
    (define n (min 10 (max 0 (round->int (/ size 1.6)))))
    (when (> n 0)
      (define a (- 1 (expt (- 1 strength) (/ 1.0 n))))
      (for ([i (in-range n)])
        (define d (* size (- 1 (expt (/ (+ i 0.5) n) 0.8))))
        (fill-box (- x d) (+ (- y d) (* size 0.3)) (+ w d d) (+ h d d)
                  (acolor 0 (* 0.75 a)) (+ r d))))))

(define (fill-gradient x y w h c1 c2 [dir 'vertical])
  (fill-box x y w h
            (if (eq? dir 'vertical)
                (linear-gradient 0 y 0 (+ y h) c1 c2)
                (linear-gradient x 0 (+ x w) 0 c1 c2))))

(define (fill-glow cx cy r c)
  (fill-circle cx cy r (radial-gradient cx cy r c (alpha c 0.0))))

;; -------------------------------------------------------------------- fonts
;; A font is a role ('ui, 'mono, 'title, 'ui-bold, ...), made by the theme
;; from its settings, or one made with (font family size style ...).

(define fonts (make-hash))
(define faces #f)
(define (face-there? f)
  (unless faces
    (set! faces (make-hash))
    (for ([n (in-list (get-face-list))]) (hash-set! faces n #t)))
  (hash-ref faces f #f))

(define (curry-face face)
  (make-keyword-procedure
   (lambda (kws vals)
     (define ps (map cons kws vals))
     (define all (sort (cons (cons '#:face face) ps) keyword<? #:key car))
     (keyword-apply make-font (map car all) (map cdr all) '()))))

(define mono-faces '("Menlo" "Consolas" "DejaVu Sans Mono" "Liberation Mono"
                     "Courier New"))

;; family: "sans-serif", "monospace", "serif", or a face's name.
(define (font family size . styles)
  (define key (list family size styles))
  (or (hash-ref fonts key #f)
      (let* ([mono (and (equal? family "monospace") (findf face-there? mono-faces))]
             [face (cond [mono mono]
                         [(member family '("sans-serif" "monospace" "serif")) #f]
                         [(face-there? family) family]
                         [else #f])]
             [fam (cond [(equal? family "monospace") 'modern]
                        [(equal? family "serif") 'roman]
                        [else 'system])]
             [common (lambda (make)
                       (make #:family fam
                             #:size (clamp size 1 400) #:size-in-pixels? #t
                             #:weight (if (memq 'bold styles) 'bold 'normal)
                             #:style (if (memq 'italic styles) 'italic 'normal)
                             #:smoothing (if (memq 'crisp styles)
                                             'unsmoothed 'default)))]
             [f (common (if face (curry-face face) make-font))])
        (hash-set! fonts key f)
        f)))

(define (font-of f) (if (symbol? f) (theme f) f))

(define measure-dc (new bitmap-dc% [bitmap (make-bitmap 1 1)]))
(define measures (make-weak-hasheq))   ; font% -> (vector width-table height ascent)
(define (measure-of f)
  (or (hash-ref measures f #f)
      (let-values ([(w h d a) (send measure-dc get-text-extent "Mgλ" f)])
        (define m (vector (make-hash) h (- h d)))
        (hash-set! measures f m)
        m)))

(define (text-width s [f 'ui])
  (define fo (font-of f))
  (define t (vector-ref (measure-of fo) 0))
  (or (hash-ref t s #f)
      (let-values ([(w h d a) (send measure-dc get-text-extent s fo)])
        (when (> (hash-count t) 8000) (hash-clear! t))
        (hash-set! t s w)
        w)))
(define (font-line-height [f 'ui]) (vector-ref (measure-of (font-of f)) 1))
(define (font-ascent [f 'ui]) (vector-ref (measure-of (font-of f)) 2))
(define (font-char-width [f 'mono]) (/ (text-width "MMMMMMMMMM" f) 10))

;; --------------------------------------------------------------------- text

;; Draws s with its line box's top left at x, y; returns where it ends.
(define (draw-text x y s [c 'text] [f 'ui])
  (define fo (font-of f))
  (define dc (current-draw-dc))
  (when (and dc (not (string=? s "")))
    (send dc set-font fo)
    (send dc set-text-foreground (->color% (solid-of c)))
    (send dc draw-text s x y))
  (+ x (text-width s fo)))

;; Text that reads upward, its line box's left edge at x and its start at y.
(define (draw-text-up x y s [c 'text] [f 'ui])
  (with-dc (dc)
    (send dc set-font (font-of f))
    (send dc set-text-foreground (->color% (solid-of c)))
    (send dc draw-text s x y #f 0 (/ pi 2))))

(define (text-draw-centered x y w h s [c 'text] [f 'ui])
  (draw-text (+ x (/ (- w (text-width s f)) 2))
             (+ y (/ (- h (font-line-height f)) 2))
             s c f))
(define (text-draw-right x y w s [c 'text] [f 'ui])
  (draw-text (- (+ x w) (text-width s f)) y s c f))

(define (text-fit s w [f 'ui])
  (cond [(<= (text-width s f) w) s]
        [else
         (let loop ([lo 0] [hi (string-length s)])
           (define mid (quotient (+ lo hi 1) 2))
           (cond [(= lo hi)
                  (if (= lo 0) "…" (string-append (substring s 0 lo) "…"))]
                 [(<= (text-width (string-append (substring s 0 mid) "…") f) w)
                  (loop mid hi)]
                 [else (loop lo (sub1 mid))]))]))

(define (text-widest strings [f 'ui])
  (for/fold ([m 0]) ([s (in-list strings)]) (max m (text-width s f))))

;; Lines no wider than w, broken at spaces where they can be.
(define (text-wrap s w [f 'ui])
  (append*
   (for/list ([para (in-list (regexp-split #rx"\n" s))])
     (let loop ([words (regexp-match* #px"\\S+\\s*" para)] [line ""] [out '()])
       (cond
         [(null? words) (reverse (cons (trim-end line) out))]
         [else
          (define try (string-append line (car words)))
          (cond
            [(<= (text-width (trim-end try) f) w) (loop (cdr words) try out)]
            [(string=? line "")
             ;; one word too wide: break it
             (define n (let cut ([n (sub1 (string-length (car words)))])
                         (if (or (<= n 1)
                                 (<= (text-width (substring (car words) 0 n) f) w))
                             (max 1 n)
                             (cut (sub1 n)))))
             (define rest (substring (car words) (min n (string-length (car words)))))
             (loop (if (string=? rest "") (cdr words) (cons rest (cdr words)))
                   "" (cons (substring (car words) 0 (min n (string-length (car words)))) out))]
            [else (loop words "" (cons (trim-end line) out))])])))))
(define (trim-end s) (regexp-replace #px"\\s+$" s ""))

;; ------------------------------------------------- clips, moves and turns

;; The clip in the current coordinates, #f or (list x y w h).
(define (clip-rect)
  (define dc (current-draw-dc))
  (define r (and dc (send dc get-clipping-region)))
  (and r (let-values ([(x y w h) (send r get-bounding-box)]) (list x y w h))))

(define (call-with-clip x y w h r thunk)
  (define dc (current-draw-dc))
  (cond
    [(not dc) (thunk)]
    [else
     (define old (send dc get-clipping-region))
     (define reg (new region% [dc dc]))
     (if (> r 0.5)
         (send reg set-rounded-rectangle x y (max 0 w) (max 0 h)
               (max 0.1 (min r (/ (max 1 w) 2) (/ (max 1 h) 2))))
         (send reg set-rectangle x y (max 0 w) (max 0 h)))
     (when old (send reg intersect old))
     (dynamic-wind
      (lambda () (send dc set-clipping-region reg))
      thunk
      (lambda () (send dc set-clipping-region old)))]))

(define-syntax with-clip
  (syntax-rules ()
    [(_ (x y w h) body ...)
     (call-with-clip x y w h 0 (lambda () body ...))]
    [(_ (x y w h r) body ...)
     (call-with-clip x y w h r (lambda () body ...))]))

(define (call-with-transform change thunk)
  (define dc (current-draw-dc))
  (cond
    [(not dc) (thunk)]
    [else
     (define t (send dc get-transformation))
     (dynamic-wind
      (lambda () (change dc))
      thunk
      (lambda () (send dc set-transformation t)))]))

(define-syntax-rule (with-translation (dx dy) body ...)
  (let ([x dx] [y dy])
    (call-with-transform (lambda (dc) (send dc translate x y))
                         (lambda () body ...))))
(define-syntax-rule (with-scale (k) body ...)
  (let ([s k])
    (call-with-transform (lambda (dc) (send dc scale s s))
                         (lambda () body ...))))
;; Radians, clockwise on the screen.
(define-syntax-rule (with-turn (angle) body ...)
  (let ([a angle])
    (call-with-transform (lambda (dc) (send dc rotate (- a)))
                         (lambda () body ...))))
(define-syntax-rule (with-opacity (a) body ...)
  (let ([dc (current-draw-dc)] [k a])
    (define old (and dc (send dc get-alpha)))
    (dynamic-wind
     (lambda () (when dc (send dc set-alpha (* old k))))
     (lambda () body ...)
     (lambda () (when dc (send dc set-alpha old))))))
;; A place a style may give settings to; here only a name.
(define-syntax-rule (with-place (name) body ...) (let () body ...))

;; Draws a bitmap% at its size, or scaled into w by h.
(define (draw-image bm x y [w #f] [h #f] #:smooth? [smooth? #t])
  (with-dc (dc)
    (define bw (send bm get-width))
    (define bh (send bm get-height))
    (if (and w h (not (and (= w bw) (= h bh))) (> bw 0) (> bh 0))
        (let ([t (send dc get-transformation)]
              [sm (send dc get-smoothing)])
          (send dc translate x y)
          (send dc scale (/ w bw 1.0) (/ h bh 1.0))
          (unless smooth? (send dc set-smoothing 'unsmoothed))
          (send dc draw-bitmap bm 0 0)
          (send dc set-smoothing sm)
          (send dc set-transformation t))
        (send dc draw-bitmap bm x y))))

;; ------------------------------------------------------------ font settings

(theme-default!
 'ui-font "sans-serif" 'ui-font-size 13
 'mono-font "monospace" 'mono-font-size 13
 'ui (theme-rule (font (theme 'ui-font) (theme 'ui-font-size)))
 'ui-bold (theme-rule (font (theme 'ui-font) (theme 'ui-font-size) 'bold))
 'ui-italic (theme-rule (font (theme 'ui-font) (theme 'ui-font-size) 'italic))
 'ui-small (theme-rule (font (theme 'ui-font) (* 0.86 (theme 'ui-font-size))))
 'ui-small-bold
 (theme-rule (font (theme 'ui-font) (* 0.86 (theme 'ui-font-size)) 'bold))
 'title (theme-rule (font (theme 'ui-font) (theme 'ui-font-size) 'bold))
 'heading (theme-rule (font (theme 'ui-font) (* 1.35 (theme 'ui-font-size)) 'bold))
 'big (theme-rule (font (theme 'ui-font) (* 2.4 (theme 'ui-font-size)) 'bold))
 'mono (theme-rule (font (theme 'mono-font) (theme 'mono-font-size)))
 'mono-bold (theme-rule (font (theme 'mono-font) (theme 'mono-font-size) 'bold))
 'mono-small
 (theme-rule (font (theme 'mono-font) (* 0.88 (theme 'mono-font-size)))))
