#lang racket/base
;; core/theme: how everything looks, as one table of settings.
;;
;; A setting comes from the first layer that has it:
;;   1. overrides            (override! key v)   hold in every style
;;   2. changes to a style   (set-theme! key v)  kept with that style
;;   3. the style, and its parents
;;   4. the palette the setting 'palette names
;;   5. the built-in defaults
;; A rule, (theme-rule e), is computed from other settings when first read.

(require racket/list "base.rkt")
(provide theme theme-rule theme-rule? theme-part theme-keys theme-source
         set-theme! reset-style! override! theme-overrides theme-default!
         set-accent!
         define-style register-style! styles style-title style-parent
         set-style! current-style style-changes
         define-palette register-palette! palettes palette-title palette-colors
         define-wallpaper register-wallpaper! wallpapers wallpaper-title
         wallpaper-proc
         unregister-look!
         call-with-theme with-style theme-changed! on-theme-change!
         theme-generation theme-data theme-data-load!
         mix alpha rgb (struct-out acolor) color-parts color-readable-on
         resolve-color luminance world-value set-world-value-proc!
         style-table define-part look-sources)

;; ------------------------------------------------------------------- rules

(struct rule (thunk))
(define theme-rule? rule?)
(define-syntax-rule (theme-rule e) (rule (lambda () e)))

;; ------------------------------------------------------------ the registries
;; Each is ((name title data) ...) in the order registered.

(define *palettes* '())
(define *styles* '())                  ; (name title plist)
(define *wallpapers* '())              ; (name title proc)
(define look-sources (make-hash))      ; (kind . name) -> file, for a reload

(define *generation* 0)
(define (theme-generation) *generation*)
(define *listeners* '())
(define (on-theme-change! thunk)
  (set! *listeners* (append *listeners* (list thunk))))

(define (theme-changed!)
  (atomically
   (set! *generation* (add1 *generation*))
   (set! *tables* (make-hasheq)))
  (for ([l (in-list *listeners*)]) (l)))

(define current-look-source (make-parameter #f))

(define (register-palette! name title plist)
  (set! *palettes* (registry-add *palettes* (list name title plist) car))
  (theme-changed!))
(define (register-style! name title . plist)
  (set! *styles* (registry-add *styles* (list name title plist) car))
  (theme-changed!))
(define (register-wallpaper! name title proc)
  (set! *wallpapers* (registry-add *wallpapers* (list name title proc) car))
  (theme-changed!))

(define (unregister-look! kind name)
  (define (drop l) (filter (lambda (x) (not (eq? (car x) name))) l))
  (case kind
    [(palette) (set! *palettes* (drop *palettes*))]
    [(style) (set! *styles* (drop *styles*))]
    [(wallpaper) (set! *wallpapers* (drop *wallpapers*))])
  (theme-changed!))

(define-syntax-rule (define-palette name title plist)
  (register-palette! 'name title plist))
(define-syntax-rule (define-wallpaper name title proc)
  (register-wallpaper! 'name title proc))
(define-syntax-rule (define-style name title setting ...)
  (register-style! 'name title setting ...))

(define (palettes) (map car *palettes*))
(define (styles) (map car *styles*))
(define (wallpapers) (map car *wallpapers*))

(define (title-of who lst name)
  (define e (assq name lst))
  (if e (cadr e) (symbol->string name)))
(define (palette-title n) (title-of 'palette *palettes* n))
(define (style-title n) (title-of 'style *styles* n))
(define (wallpaper-title n) (title-of 'wallpaper *wallpapers* n))
(define (palette-colors n)
  (define e (assq n *palettes*))
  (if e (caddr e) '()))
(define (style-plist n)
  (define e (assq n *styles*))
  (if e (caddr e) '()))
(define (style-parent n) (plist-ref (style-plist n) 'parent))
(define (wallpaper-proc n)
  (define e (or (assq n *wallpapers*) (assq 'gradient *wallpapers*)))
  (and e (caddr e)))

;; --------------------------------------------------------------- the layers

(define *style* 'mac)
(define *overrides* '())               ; key value ...
(define *changes* (make-hasheq))       ; style -> plist
(define *defaults* (make-hasheq))

(define (current-style) *style*)
(define (theme-overrides) *overrides*)
(define (style-changes [s *style*]) (hash-ref *changes* s '()))

;; A built-in default that some layer gives as it loads.
(define (theme-default! . kvs)
  (let loop ([p kvs])
    (unless (null? p)
      (hash-set! *defaults* (car p) (cadr p))
      (loop (cddr p))))
  (theme-changed!))

(define busy (string->uninterned-symbol "busy"))
(define absent (string->uninterned-symbol "absent"))

(define (style-lookup style key)
  (let loop ([s style] [n 0])
    (cond [(or (not s) (> n 20)) absent]
          [else
           (define v (plist-ref (style-plist s) key absent))
           (if (eq? v absent) (loop (style-parent s) (add1 n)) v)])))

;; Returns (values value layer) before any rule is run.
(define (lookup style key)
  (define-syntax-rule (try e layer next)
    (let ([v e]) (if (eq? v absent) next (values v layer))))
  (try (plist-ref *overrides* key absent) 'overrides
   (try (plist-ref (style-changes style) key absent) 'changes
    (try (style-lookup style key) 'style
     (try (if (eq? key 'palette)
              absent
              (plist-ref (palette-colors (theme-in style 'palette)) key absent))
          'palette
      (try (hash-ref *defaults* key absent) 'built-in
       (values absent #f)))))))

;; ---------------------------------------------------------------- the tables
;; One table of computed settings per style, made as they are read.

(define *tables* (make-hasheq))        ; style -> hasheq

(define (style-table style)
  (or (hash-ref *tables* style #f)
      (let ([t (make-hasheq)])
        (hash-set! *tables* style t)
        t)))

;; The style drawing is done in: the chosen one, or a window's own.
(define style-cell (make-thread-cell #f #f))
(define (style-in-effect) (or (thread-cell-ref style-cell) *style*))

(define (theme-in style key)
  (define t (style-table style))
  (define v (hash-ref t key absent))
  (cond
    [(eq? v absent)
     (define-values (raw layer) (lookup style key))
     (when (eq? raw absent)
       (error 'theme "unknown theme key ~s" key))
     (cond
       [(rule? raw)
        (hash-set! t key busy)
        (define val
          (with-handlers ([void (lambda (e) (hash-remove! t key) (raise e))])
            (call-with-style style (rule-thunk raw))))
        (hash-set! t key val)
        val]
       [else (hash-set! t key raw) raw])]
    [(eq? v busy) (error 'theme "~s is computed from itself" key)]
    [else v]))

(define (theme key [default absent])
  (if (eq? default absent)
      (theme-in (style-in-effect) key)
      (with-handlers ([exn:fail? (lambda (e) default)])
        (theme-in (style-in-effect) key))))

(define (call-with-style style thunk)
  (define old (thread-cell-ref style-cell))
  (dynamic-wind
   (lambda () (thread-cell-set! style-cell style))
   thunk
   (lambda () (thread-cell-set! style-cell old))))

;; Draws in the theme of another style.
(define (with-style name thunk)
  (if (or (not name) (eq? name (style-in-effect)))
      (thunk)
      (call-with-style name thunk)))
(define (call-with-theme style thunk) (with-style style thunk))

(define (theme-source key)
  (define-values (v layer) (lookup *style* key))
  (and layer
       (if (memq layer '(changes style))
           (list layer *style* (theme key))
           (list layer (theme key)))))

(define (theme-keys)
  (sort (remove-duplicates
         (append (hash-keys *defaults*)
                 (let loop ([p (style-plist *style*)])
                   (if (null? p) '() (cons (car p) (loop (cddr p)))))))
        symbol<?))

;; ------------------------------------------------------------------ changing

(define (set-theme! key v)
  (hash-set! *changes* *style* (plist-set (style-changes) key v))
  (theme-changed!))

(define (reset-style! . keys)
  (hash-set! *changes* *style*
             (if (null? keys)
                 '()
                 (for/fold ([p (style-changes)]) ([k (in-list keys)])
                   (plist-remove p k))))
  (theme-changed!))

(define override!
  (case-lambda
    [(key) (set! *overrides* (plist-remove *overrides* key)) (theme-changed!)]
    [(key v) (set! *overrides* (plist-set *overrides* key v))
             (theme-changed!)]))

(define (set-accent! c) (set-theme! 'accent c))

(define (set-style! name)
  (unless (assq name *styles*)
    (error 'set-style! "no style named ~s; (styles) lists them" name))
  (set! *style* name)
  (theme-changed!))

;; The look as plain data, for the saved file. Only what can be written goes.
(define (writable plist)
  (let loop ([p plist])
    (cond [(null? p) '()]
          [(let ([v (cadr p)])
             (or (symbol? v) (number? v) (string? v) (boolean? v)))
           (list* (car p) (cadr p) (loop (cddr p)))]
          [else (loop (cddr p))])))

(define (theme-data)
  `((style ,*style*)
    (overrides ,(writable *overrides*))
    (changes ,(for/list ([(k v) (in-hash *changes*)] #:unless (null? v))
                (cons k (writable v))))))

(define (theme-data-load! d)
  (define (plist? p)
    (and (list? p) (even? (length p))
         (for/and ([k (in-list p)] [i (in-naturals)] #:when (even? i))
           (symbol? k))))
  (when (and (list? d) (andmap pair? d))
    (define s (assq 'style d))
    (define o (assq 'overrides d))
    (define c (assq 'changes d))
    (when (and c (pair? (cdr c)) (list? (cadr c)))
      (for ([e (in-list (cadr c))]
            #:when (and (pair? e) (symbol? (car e)) (plist? (cdr e))))
        (hash-set! *changes* (car e) (cdr e))))
    (when (and o (pair? (cdr o)) (plist? (cadr o))) (set! *overrides* (cadr o)))
    (when (and s (pair? (cdr s)) (assq (cadr s) *styles*)) (set! *style* (cadr s)))
    (theme-changed!)))

;; -------------------------------------------------------------------- colors
;; A color is a theme key, a fixnum #xRRGGBB, or an acolor (translucent).

(struct acolor (rgb a) #:transparent)

;; Returns a fixnum, an acolor, or a fill (a gradient or a stipple).
(define (resolve-color c)
  (if (symbol? c) (resolve-color (theme c)) c))

(define (color-parts c0)               ; (values r g b a)
  (define c (resolve-color c0))
  (cond [(fixnum? c)
         (values (bitwise-and 255 (arithmetic-shift c -16))
                 (bitwise-and 255 (arithmetic-shift c -8))
                 (bitwise-and 255 c)
                 1.0)]
        [(acolor? c)
         (define-values (r g b a) (color-parts (acolor-rgb c)))
         (values r g b (acolor-a c))]
        [else (values 128 128 128 1.0)]))

(define (rgb r g b)
  (define (byte v) (clamp (round->int v) 0 255))
  (bitwise-ior (arithmetic-shift (byte r) 16)
               (arithmetic-shift (byte g) 8)
               (byte b)))

(define (mix a b t)
  (define-values (r1 g1 b1 a1) (color-parts a))
  (define-values (r2 g2 b2 a2) (color-parts b))
  (define (m x y) (+ x (* t (- y x))))
  (define c (rgb (m r1 r2) (m g1 g2) (m b1 b2)))
  (if (and (= a1 1.0) (= a2 1.0)) c (acolor c (m a1 a2))))

(define (alpha c k)
  (define r (resolve-color c))
  (cond [(fixnum? r) (acolor r (exact->inexact k))]
        [(acolor? r) (acolor (acolor-rgb r) (* k (acolor-a r)))]
        [else r]))

(define (luminance c)
  (define-values (r g b a) (color-parts c))
  (/ (+ (* 0.299 r) (* 0.587 g) (* 0.114 b)) 255.0))

(define (color-readable-on c)
  (if (> (luminance c) 0.55) #x101014 #xffffff))

;; --------------------------------------------------------------------- parts
;; A part is a setting whose value is a procedure or the name of one. A name
;; is looked up in the world at each call, so redefining it at a REPL shows on
;; the next frame. core/world gives the lookup.

(define *world-value* (lambda (name default) default))
(define (set-world-value-proc! p) (set! *world-value* p))
(define (world-value name [default #f]) (*world-value* name default))

(define (theme-part key)
  (define v (theme key))
  (cond [(procedure? v) v]
        [(symbol? v)
         (or (world-value v)
             (error 'theme-part "~s: ~s is not a procedure of the world" key v))]
        [else (error 'theme-part "~s is not a part" key)]))

;; (define-part (name arg ...) body ...) defines the built-in as name* and
;; name to call: a redefinition of name at "/", else the style's, else name*.
(define-syntax-rule (define-part (name name* arg ...) body ...)
  (begin
    (define (name* arg ...) body ...)
    (define (name arg ...)
      (define w (world-value 'name))
      (if (and (procedure? w) (not (eq? w name)))
          (w arg ...)
          ((theme-part 'name) arg ...)))
    (theme-default! 'name name*)))

;; ------------------------------------------------------ the built-in defaults

(define-syntax-rule (same k) (theme-rule (theme 'k)))

(theme-default!
 ;; Tokyo Night's colors, so that the world has colors with no palette loaded
 'bg-0 #x13141c 'bg-1 #x1a1b26 'bg-2 #x1f2335 'bg-3 #x292e42
 'text #xc0caf5 'text-dim #x9aa5ce 'text-faint #x565f89
 'accent #x7aa2f7 'accent-2 #xbb9af7
 'red #xf7768e 'orange #xff9e64 'yellow #xe0af68 'green #x9ece6a
 'cyan #x7dcfff 'teal #x73daca 'magenta #xc678dd
 'desktop-top #x1b1d2e 'desktop-bottom #x2b2140
 'watermark #xffffff 'panel #x111219
 ;; what is computed from them, unless a palette gives it
 'accent-ink (theme-rule (color-readable-on 'accent))
 'selection (theme-rule (mix 'accent 'bg-1 0.65))
 'panel-text (same text) 'panel-dim (same text-faint) 'panel-hover (same bg-3)
 'window-bg (same bg-1)
 'window-border (theme-rule (mix 'bg-3 'text 0.08))
 'window-border-focus (theme-rule (mix 'bg-3 'accent 0.45))
 'title-bg (same bg-2) 'title-bg-focus (same bg-3)
 'title-text (same text) 'title-text-dim (same text-faint)
 'button-close (same red) 'button-min (same yellow) 'button-max (same green)
 'button-idle (theme-rule (mix 'bg-3 'text 0.15))
 'chart-1 (same accent) 'chart-2 (same green) 'chart-3 (same orange)
 'chart-4 (same magenta) 'chart-5 (same cyan) 'chart-6 (same yellow)
 'chart-7 (same red) 'chart-8 (same teal)
 'palette 'tokyo-night 'wallpaper 'gradient
 'corner-radius 10 'shadow 14
 'title-height 30 'topbar-height 28 'taskbar-height 38
 ;; how it feels
 'frame-edge 5 'frame-corner 14
 'title-double-click 'maximize         ; maximize, shade or none
 'title-wheel 'none                    ; shade or none
 'drag-feedback 'live                  ; live or outline
 'raise-on-click #t)
