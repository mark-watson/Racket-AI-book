#lang racket/base
;; apps/repl: a REPL in a window. What is typed runs as a process, so the
;; world goes on meanwhile.
;;
;;   (repl)            at "/", the running world
;;   (repl 'private)   a new environment that only reads the world
;;   (repl 'world)     a new environment with every name of the world's
;;   (repl 'pure)      a new environment, plain Racket
;;   (repl 'sandbox)   a new environment in racket/sandbox
;;   (repl "/lab")     an environment there already is
;;   (repl "core/windows.rkt")   inside one of the world's modules

(require racket/list racket/string racket/class racket/pretty racket/port
         racket/draw file/convertible
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt"
         "../core/world.rkt" "../core/apps.rkt" "../core/env.rkt"
         "../kits/edit.rkt" "../kits/syntax.rkt" "../kits/ui.rkt"
         "../desktop-ui/menu.rkt")
(provide repl debug-repl repl-print repl-eval!)

;; ------------------------------------------------------------------- the state

;; A line of the transcript: its text, its colors ((start end color) ...), an
;; image or #f, and its rows at some width.
(struct line (text spans image [cols #:mutable] [rows #:mutable]))

(struct rp
  (env [lines #:mutable]               ; newest first
       [count #:mutable]
       [open-line? #:mutable]          ; the newest line has no newline yet
       [edit #:mutable] [history #:mutable] [hpos #:mutable] [draft #:mutable]
       [proc #:mutable] [stdin #:mutable]
       [scroll #:mutable]              ; rows up from the bottom
       [sel #:mutable]                 ; ((row . col) . (row . col)) or #f
       [complete #:mutable]            ; (list names index prefix) or #f
       [win #:mutable]
       [last-row #:mutable] [rows #:mutable]
       lock)
  #:property prop:custom-write
  (lambda (r port mode) (fprintf port "#<repl ~a>" (env-path (rp-env r)))))

(define max-lines 4000)
(define pad 12)

(define (refresh! r) (when (rp-win r) (invalidate! (rp-win r))))

(define (add-line! r text spans [image #f])
  (atomically
   (set-rp-lines! r (cons (line text spans image #f #f) (rp-lines r)))
   (set-rp-count! r (add1 (rp-count r)))
   (set-rp-open-line?! r #f))
  (when (> (rp-count r) (+ max-lines 500))
    (set-rp-lines! r (take (rp-lines r) max-lines))
    (set-rp-count! r max-lines)))

;; Text as a port writes it: pieces, with newlines among them.
(define (add-text! r s color)
  (define parts (regexp-split #rx"\n" s))
  (for ([p (in-list parts)] [i (in-naturals)])
    (define last? (= i (sub1 (length parts))))
    (unless (and last? (string=? p ""))
      (cond
        [(and (= i 0) (rp-open-line? r) (pair? (rp-lines r)))
         (define old (car (rp-lines r)))
         (define text (string-append (line-text old) p))
         (set-rp-lines! r (cons (line text
                                      (append (line-spans old)
                                              (list (list (string-length (line-text old))
                                                          (string-length text) color)))
                                      #f #f #f)
                                (cdr (rp-lines r))))]
        [else (add-line! r p (list (list 0 (string-length p) color)))]))
    (set-rp-open-line?! r (and last? (not (string=? p "")))))
  (refresh! r))

(define (add-code! r prompt text)
  (define shift (string-length prompt))
  (define lines (regexp-split #rx"\n" text))
  (for/fold ([at 0]) ([l (in-list lines)] [i (in-naturals)])
    (define n (string-length l))
    (define spans
      (for/list ([s (in-list (syntax-spans text))]
                 #:when (and (< (car s) (+ at n)) (> (cadr s) at)))
        (list (+ shift (max 0 (- (car s) at))) (+ shift (min n (- (cadr s) at))) (caddr s))))
    (add-line! r (string-append (if (= i 0) prompt (make-string shift #\space)) l)
               (cons (list 0 shift 'accent) spans))
    (+ at n 1)))

(define (add-info! r s [color 'text-faint])
  (for ([l (in-list (regexp-split #rx"\n" s))])
    (add-line! r l (list (list 0 (string-length l) color))))
  (refresh! r))

;; A port that writes to the transcript. Writes are gathered, so a program
;; that prints much doesn't redraw for each piece.
(define (make-port r color)
  (make-output-port
   'repl always-evt
   (lambda (bs start end non-block? breakable?)
     (define s (bytes->string/utf-8 (subbytes bs start end) #\?))
     (call-with-semaphore (rp-lock r) (lambda () (add-text! r s color)))
     (- end start))
   void))

;; ------------------------------------------------------------------- evaluating

(define prompt "λ> ")

(define (->image v)
  (cond
    [(is-a? v bitmap%) v]
    [(convertible? v)
     (with-handlers ([exn:fail? (lambda (e) #f)])
       (define bs (convert v 'png-bytes))
       (and bs (read-bitmap (open-input-bytes bs) 'png/alpha)))]
    [else #f]))

(define (print-value r v)
  (cond
    [(void? v) (void)]
    [(->image v) => (lambda (bm) (add-line! r "" '() bm) (refresh! r))]
    [else
     (define cols (max 40 (rp-cols r)))
     (define s (parameterize ([pretty-print-columns cols] [print-graph #t])
                 (with-handlers ([exn:fail? (lambda (e) (format "~e" v))])
                   (string-trim (pretty-format v #:mode 'print) "\n" #:left? #f))))
     (define short (if (> (string-length s) 20000) (string-append (substring s 0 20000) " …") s))
     (for ([l (in-list (regexp-split #rx"\n" short))])
       (add-line! r l (syntax-spans l)))
     (refresh! r)]))

(define (rp-cols r)
  (define win (rp-win r))
  (if win
      (let-values ([(w h) (window-content-size win)])
        (max 10 (floor->int (/ (- w pad pad 6) (font-char-width 'mono)))))
      80))

;; Evaluates the text of some forms, as if it had been typed.
(define (repl-eval! r text)
  (add-code! r prompt text)
  (run! r text))

(define (run! r text)
  (define-values (in out) (make-pipe))
  (set-rp-stdin! r out)
  (define o (make-port r 'text-dim))
  (define e (make-port r 'red))
  (define me #f)
  (define started (make-semaphore 0))
  (set! me
        (spawn (format "REPL ~a" (env-path (rp-env r)))
          (lambda ()
            (semaphore-wait started)
            (with-handlers ([exn:break? (lambda (x)
                                          (fresh-line! r)
                                          (add-info! r "stopped" 'orange))]
                            [void (lambda (x) (show-error r x))])
              (parameterize ([current-output-port o] [current-error-port e]
                             [current-input-port in]
                             [current-app #f] [current-window #f])
                (for ([f (in-list (read-forms text))])
                  (define vals (env-eval (rp-env r) (if (env-namespace (rp-env r)) f (syntax->datum f))))
                  (flush-output o)
                  (fresh-line! r)
                  (for ([v (in-list vals)])
                    (remember! r v)
                    (print-value r v)))))
            (finish! r me))))
  (set-rp-proc! r me)
  (semaphore-post started)
  (refresh! r))

(define (fresh-line! r) (set-rp-open-line?! r #f))

(define (remember! r v)
  (define ns (env-namespace (rp-env r)))
  (unless (or (void? v) (not ns))
    (namespace-set-variable-value! '$ v #t ns)))

(define (show-error r x)
  (fresh-line! r)
  (define ns (env-namespace (rp-env r)))
  (when ns (namespace-set-variable-value! '$error x #t ns))
  (add-info! r (condition->string x) 'red))

(define (finish! r p)
  (when (eq? (rp-proc r) p)
    (set-rp-proc! r #f)
    (set-rp-scroll! r 0)
    (fresh-line! r)
    (refresh! r)))

(define (stop! r)
  (define p (rp-proc r))
  (when p
    (cond
      [(eq? (proc-state p) 'stopping)
       (kill! p)
       (add-info! r "killed" 'orange)
       (finish! r p)]
      [else
       (set-proc-state! p 'stopping)
       (break-thread (proc-thread p))])))

(define (repl-print r s [color 'text-dim]) (add-info! r s color))

;; --------------------------------------------------------------------- the rows
;; A row is what one line of the screen shows: (list line start end) of the
;; transcript, or (list 'input start end).

(define (wrap-rows l text cols image)
  (define n (string-length text))
  (if (or image (<= n cols))
      (list (list l 0 n))
      (for/list ([s (in-range 0 n cols)]) (list l s (min n (+ s cols))))))

(define (line-rows* l cols)
  (unless (eqv? (line-cols l) cols)
    (set-line-rows! l (wrap-rows l (line-text l) cols (line-image l)))
    (set-line-cols! l cols))
  (line-rows l))

(define (input-prompt r) (if (rp-proc r) "» " prompt))
(define (input-text r) (edit-text (rp-edit r)))

(define (input-rows r cols)
  (define text (input-text r))
  (define in-cols (max 4 (- cols (string-length (input-prompt r)))))
  (let loop ([ls (regexp-split #rx"\n" text)] [at 0] [out '()])
    (cond
      [(null? ls) (reverse out)]
      [else
       (define n (string-length (car ls)))
       (define rows
         (if (<= n in-cols)
             (list (list 'input at (+ at n)))
             (for/list ([s (in-range 0 n in-cols)])
               (list 'input (+ at s) (+ at (min n (+ s in-cols)))))))
       (loop (cdr ls) (+ at n 1) (append (reverse rows) out))])))

(define (row-height) (+ 3 (ceil->int (font-line-height 'mono))))
(define (image-rows bm) (max 1 (ceil->int (/ (+ 8 (send bm get-height)) (row-height)))))

;; Every row, oldest first, as a vector. An image takes rows of its own.
(define (all-rows r cols)
  (define trans
    (append*
     (for/list ([l (in-list (reverse (rp-lines r)))])
       (if (line-image l)
           (for/list ([i (in-range (image-rows (line-image l)))]) (list l 0 0 i))
           (line-rows* l cols)))))
  (list->vector (append trans (input-rows r cols))))

(define (row-text r row)
  (cond [(eq? (car row) 'input) (substring (input-text r) (cadr row) (caddr row))]
        [else (substring (line-text (car row)) (cadr row) (caddr row))]))

;; --------------------------------------------------------------------- drawing

(define (repl-draw r win w h)
  (define cw (font-char-width 'mono))
  (define rh (row-height))
  (define cols (max 10 (floor->int (/ (- w pad pad 6) cw))))
  (define rows (all-rows r cols))
  (define n (vector-length rows))
  (define view (max 1 (floor->int (/ (- h pad 6) rh))))
  (define most (max 0 (- n view)))
  (set-rp-scroll! r (clamp (rp-scroll r) 0 most))
  (define top (max 0 (- n view (rp-scroll r))))
  (set-rp-rows! r rows)
  (set-rp-last-row! r top)
  (fill-box 0 0 w h 'bg-0)
  (define focused? (eq? win (focused-window)))
  (define text (input-text r))
  (define spans (syntax-spans text))
  (define match (matching-paren text (edit-caret (rp-edit r))))
  (define sel (normal-sel (rp-sel r)))
  (define shift (string-length (input-prompt r)))
  (define (spans-draw str from spans x y)
    ;; gaps between the spans are in the text's color
    (define to (+ from (string-length str)))
    (for ([s (in-list spans)] #:when (and (< (car s) to) (> (cadr s) from)))
      (define a (max from (car s)))
      (define b (min to (cadr s)))
      (draw-text (+ x (* cw (- a from))) y (substring str (- a from) (- b from))
                 (caddr s) 'mono)))
  (define cx #f)
  (define cy #f)
  (for ([i (in-range top (min n (+ top view 1)))])
    (define row (vector-ref rows i))
    (define y (+ pad (* (- i top) rh)))
    (define len (string-length (row-text r row)))
    (define input? (eq? (car row) 'input))
    (when (and sel (not input?))
      (define a (cond [(< i (caar sel)) #f] [(= i (caar sel)) (cdar sel)] [else 0]))
      (define b (cond [(> i (cadr sel)) #f] [(= i (cadr sel)) (cddr sel)] [else (max 1 len)]))
      (when (and a b (> b a)) (fill-box (+ pad (* cw a)) y (* cw (- b a)) rh 'selection)))
    (cond
      [input?
       (define first? (= (cadr row) 0))
       (define x (+ pad (* shift cw)))
       (when first? (draw-text pad y (input-prompt r) (if (rp-proc r) 'orange 'accent) 'mono-bold))
       (define e (rp-edit r))
       (when (edit-selection? e)
         (define a (max (edit-from e) (cadr row)))
         (define b (min (edit-to e) (caddr row)))
         (when (< a b)
           (fill-box (+ x (* cw (- a (cadr row)))) y (* cw (- b a)) rh 'selection)))
       (when (and match focused?)
         (for ([p (list (car match) (cdr match))])
           (when (and (>= p (cadr row)) (< p (caddr row)))
             (fill-box (+ x (* cw (- p (cadr row)))) y cw rh (alpha 'yellow 0.28) 3))))
       (spans-draw (row-text r row) (cadr row) spans x (+ y 1.5))
       (define c (edit-caret e))
       (when (and (>= c (cadr row)) (<= c (caddr row)))
         (set! cx (+ x (* cw (- c (cadr row)))))
         (set! cy y))]
      [(line-image (car row))
       (when (= 0 (cadddr row))
         (void))]
      [else
       (spans-draw (row-text r row) (cadr row) (line-spans (car row)) pad (+ y 1.5))]))
  ;; images, whole, from where they start
  (for/fold ([seen #f]) ([i (in-range (max 0 (- top 60)) (min n (+ top view 1)))])
    (define row (vector-ref rows i))
    (define bm (and (not (eq? (car row) 'input)) (line-image (car row))))
    (when (and bm (= 0 (cadddr row)))
      (with-clip (0 0 w h)
        (draw-image bm pad (+ pad 4 (* (- i top) rh)))))
    seen)
  (when (and cx focused? (= 0 (rp-scroll r)))
    (fill-box cx (+ cy 1) 2 (- rh 2) 'accent))
  ;; the scroll bar
  (when (> n view)
    (define bh (max 20 (* h (/ view n))))
    (define by (* (- h bh) (/ top (max 1 most))))
    (fill-box (- w 7) by 4 bh (alpha 'text 0.22) 2))
  (when (and (rp-complete r) cx) (draw-completions r cx cy w h)))

(define (draw-completions r cx cy w h)
  (define names (car (rp-complete r)))
  (define sel (cadr (rp-complete r)))
  (define shown 9)
  (define from (clamp (- sel 4) 0 (max 0 (- (length names) shown))))
  (define list* (take (drop names from) (min shown (- (length names) from))))
  (define rh (row-height))
  (define bw (+ 20 (text-widest list* 'mono)))
  (define bh (+ 8 (* rh (length list*))))
  (define x (clamp cx 4 (max 4 (- w bw 4))))
  (define y (if (> (+ cy rh bh 4) h) (max 2 (- cy bh 2)) (+ cy rh 2)))
  (draw-shadow x y bw bh 6 10 0.4)
  (fill-box x y bw bh 'popup-bg 6)
  (stroke-box x y bw bh (alpha 'text 0.18) 1 6)
  (for ([s (in-list list*)] [i (in-naturals)])
    (define on? (= (+ from i) sel))
    (define ry (+ y 4 (* i rh)))
    (when on? (fill-box (+ x 3) ry (- bw 6) rh 'accent 4))
    (draw-text (+ x 10) (+ ry 1.5) s (if on? 'accent-ink 'text) 'mono)))

;; -------------------------------------------------------------------- selecting

(define (normal-sel s)
  (and s
       (let ([a (car s)] [b (cdr s)])
         (if (or (< (car a) (car b)) (and (= (car a) (car b)) (<= (cdr a) (cdr b)))) s (cons b a)))))

(define (spot r x y)                   ; (row . col)
  (define rows (rp-rows r))
  (define i (clamp (+ (rp-last-row r) (floor->int (/ (- y pad) (row-height))))
                   0 (sub1 (vector-length rows))))
  (define row (vector-ref rows i))
  (define shift (if (eq? (car row) 'input) (string-length (input-prompt r)) 0))
  (cons i (clamp (- (round->int (/ (- x pad) (font-char-width 'mono))) shift)
                 0 (string-length (row-text r row)))))

(define (input-row? r i) (eq? 'input (car (vector-ref (rp-rows r) i))))
(define (spot->caret r s) (+ (cadr (vector-ref (rp-rows r) (car s))) (cdr s)))

(define (selected-text r)
  (define s (normal-sel (rp-sel r)))
  (cond
    [(and s (not (equal? (car s) (cdr s))))
     (define rows (rp-rows r))
     (define out (open-output-string))
     (for ([i (in-range (caar s) (add1 (min (cadr s) (sub1 (vector-length rows)))))])
       (define row (vector-ref rows i))
       (define t (row-text r row))
       (define a (if (= i (caar s)) (min (cdar s) (string-length t)) 0))
       (define b (if (= i (cadr s)) (min (cddr s) (string-length t)) (string-length t)))
       (write-string (substring t a (max a b)) out)
       (define wrapped? (and (line? (car row)) (< (caddr row) (string-length (line-text (car row))))))
       (unless (or wrapped? (= i (cadr s))) (newline out)))
     (get-output-string out)]
    [(edit-selection? (rp-edit r)) (edit-selected (rp-edit r))]
    [else #f]))

(define dragging #f)                   ; 'input or 'rows
(define (repl-down r win x y button clicks)
  (cond
    [(eq? button 'right)
     (define-values (cx cy cw ch) (content-rect win))
     (define s (selected-text r))
     (open-menu! (+ cx x) (+ cy y)
       (list (list "Copy" (and s (lambda () (clipboard-put! s))))
             (list "Paste" (lambda () (type! r (clipboard-text))))
             'separator
             (list "Clear" (lambda () (clear! r)))
             (list "Stop what runs" (and (rp-proc r) (lambda () (stop! r))))))]
    [(rp-rows r)
     (define s (spot r x y))
     (cond
       [(input-row? r (car s))
        (set! dragging 'input)
        (set-rp-sel! r #f)
        (define c (spot->caret r s))
        (set-rp-edit! r (if (= clicks 2)
                            (edit-select-word (rp-edit r) c)
                            (edit-move (rp-edit r) c)))]
       [else
        (set! dragging 'rows)
        (define t (row-text r (vector-ref (rp-rows r) (car s))))
        (case clicks
          [(2)
           (define e (edit-select-word (edit-of t) (cdr s)))
           (set! dragging #f)
           (set-rp-sel! r (cons (cons (car s) (edit-from e)) (cons (car s) (edit-to e))))]
          [(3)
           (set! dragging #f)
           (set-rp-sel! r (cons (cons (car s) 0) (cons (car s) (string-length t))))]
          [else (set-rp-sel! r (cons s s))])])
     (invalidate! win)]))
(define (repl-move r win x y)
  (when (and dragging (memq 'left (buttons-down)) (rp-rows r))
    (define s (spot r x y))
    (case dragging
      [(rows) (set-rp-sel! r (cons (car (rp-sel r)) s))]
      [(input) (when (input-row? r (car s))
                 (set-rp-edit! r (edit-move (rp-edit r) (spot->caret r s) #t)))])
    (invalidate! win)))

(define (clear! r)
  (set-rp-lines! r '())
  (set-rp-count! r 0)
  (set-rp-sel! r #f)
  (refresh! r))

;; ------------------------------------------------------------------------- keys

(define (set-edit! r e)
  (set-rp-edit! r e)
  (set-rp-scroll! r 0)
  (set-rp-sel! r #f)
  (refresh! r))

(define (type! r s)
  (set-edit! r (edit-insert (rp-edit r) (string-replace s "\r" "")))
  (when (rp-complete r) (start-completion r #t)))

(define (submit! r)
  (define text (input-text r))
  (cond
    [(rp-proc r)                       ; a line for what runs to read
     (add-info! r (string-append "» " text) 'text-dim)
     (write-string (string-append text "\n") (rp-stdin r))
     (set-edit! r (edit-of ""))]
    [(string=? (string-trim text) "") (add-code! r prompt "") (refresh! r)]
    [else
     (set-rp-history! r (cons text (remove text (rp-history r))))
     (set-rp-hpos! r -1)
     (set-edit! r (edit-of ""))
     (with-handlers ([exn:fail? (lambda (x) (show-error r x))])
       (repl-eval! r (string-trim text "\n" #:left? #f)))]))

(define (newline! r)
  (define e (edit-delete-selection (rp-edit r)))
  (define col (indent-at (edit-text e) (edit-caret e)))
  (set-edit! r (edit-insert e (string-append "\n" (make-string col #\space)))))

(define (history! r d)
  (define h (rp-history r))
  (define p (clamp (+ (rp-hpos r) d) -1 (sub1 (length h))))
  (unless (= p (rp-hpos r))
    (when (= -1 (rp-hpos r)) (set-rp-draft! r (input-text r)))
    (set-rp-hpos! r p)
    (set-edit! r (edit-of (if (= p -1) (rp-draft r) (list-ref h p))))))

(define (start-completion r [typing? #f])
  (define e (rp-edit r))
  (define s (symbol-before (edit-text e) (edit-caret e)))
  (define names (if (string=? s "") '() (completions (env-names (rp-env r)) s)))
  (cond
    [(null? names) (set-rp-complete! r #f)]
    [(and (null? (cdr names)) (not typing?)) (accept! r (car names) s)]
    [else (set-rp-complete! r (list names 0 s))])
  (refresh! r))
(define (accept! r name prefix)
  (set-rp-complete! r #f)
  (define e (rp-edit r))
  (define c (edit-caret e))
  (set-edit! r (edit-insert (edit (edit-text e) c (- c (string-length prefix))) name)))

(define (repl-key r win key mods)
  (define e (rp-edit r))
  (define ctrl? (memq 'ctrl mods))
  (define shift? (memq 'shift mods))
  (define super? (memq 'super mods))
  (define comp (rp-complete r))
  (define text (edit-text e))
  (define-values (ln col) (position->line+col text (edit-caret e)))
  (define last-line? (= (line-end text (edit-caret e)) (string-length text)))
  (cond
    [(and comp (memq key '(up down return tab escape)))
     (case key
       [(up) (set-rp-complete! r (list (car comp) (modulo (sub1 (cadr comp)) (length (car comp))) (caddr comp)))]
       [(down) (set-rp-complete! r (list (car comp) (modulo (add1 (cadr comp)) (length (car comp))) (caddr comp)))]
       [(escape) (set-rp-complete! r #f)]
       [else (accept! r (list-ref (car comp) (cadr comp)) (caddr comp))])
     (refresh! r)]
    [(and ctrl? (eqv? key #\c) (not shift?)) (if (rp-proc r) (stop! r) (set-edit! r (edit-of "")))]
    [(and (or super? (and ctrl? shift?)) (eqv? key #\c))
     (define s (selected-text r))
     (when s (clipboard-put! s))]
    [(and ctrl? (eqv? key #\l)) (clear! r)]
    [(and ctrl? (eqv? key #\a)) (set-edit! r (edit-move e (line-start text (edit-caret e))))]
    [(and ctrl? (eqv? key #\e)) (set-edit! r (edit-move e (line-end text (edit-caret e))))]
    [(and ctrl? (eqv? key #\u)) (set-edit! r (edit-of ""))]
    [(and ctrl? (eqv? key #\k))
     (set-edit! r (edit-delete-selection (edit text (line-end text (edit-caret e)) (edit-caret e))))]
    [(eq? key 'tab) (start-completion r)]
    [(eq? key 'return)
     (cond
       [shift? (newline! r)]
       [(or (rp-proc r) (complete-forms? text)) (submit! r)]
       [else (newline! r)])]
    [(and (eq? key 'up) (= ln 0) (not shift?)) (history! r 1)]
    [(and (eq? key 'down) last-line? (not shift?)) (history! r -1)]
    [(eq? key 'pageup) (set-rp-scroll! r (+ (rp-scroll r) 12)) (refresh! r)]
    [(eq? key 'pagedown) (set-rp-scroll! r (max 0 (- (rp-scroll r) 12))) (refresh! r)]
    [(eq? key 'escape) (set-rp-sel! r #f) (refresh! r)]
    [else
     (define n (edit-key e key mods #:multiline? #t))
     (when n
       (set-edit! r n)
       (when (and comp (eq? key 'backspace)) (start-completion r #t))
       (when (and comp (memq key '(left right home end))) (set-rp-complete! r #f)))]))

;; ------------------------------------------------------------------- the window

(define (intro r)
  (define e (rp-env r))
  (add-info! r (format "Racket World — a world made of Racket.   Racket ~a" (version)) 'accent)
  (case (env-kind e)
    [(root)
     (add-info! r "Every window, color and key here is a live Racket value. Try:")
     (for ([l '("(clock)" "(reminders)" "(recent-calendar)" "(recent-email)"
                "(set-theme! 'accent #xff9e64)" "(set-style! 'spine)" "(windows)")]
           [c '("; an app is a procedure" "; Mac reminders over iMCP"
                "; Mac calendar events over iMCP" "; recent Mac mail over iMCP"
                "; recolor the world" "; another look; (styles) lists them"
                "; live, not a copy")])
       (define head (string-append "   " l (make-string (max 1 (- 36 (string-length l))) #\space)))
       (add-line! r (string-append head c)
                  (append (map (lambda (s) (list (+ 3 (car s)) (+ 3 (cadr s)) (caddr s))) (syntax-spans l))
                          (list (list (string-length head)
                                      (+ (string-length head) (string-length c)) 'text-faint)))))
     (add-info! r "F1 apps · Ctrl+Shift+R a new REPL · (repl 'private) to try things apart")]
    [(private) (add-info! r "A private REPL: it reads the world, and what it defines stays in it.")]
    [(world) (add-info! r "A world REPL: every name of the world's; what it defines stays in it.")]
    [(pure) (add-info! r "A pure REPL: plain Racket, none of the world's names.")]
    [(module)
     (add-info! r (if (getenv "RACKET_WORLD_HACKER")
                      "Inside a module: redefine any of its names, and all its callers change."
                      "Inside a module: its names can be read; start with --hacker to redefine them."))]
    [(sandbox) (add-info! r "A sandbox: no files, no network, 128 MB, 30 seconds a form.")])
  (add-info! r "Enter runs a form · Shift+Enter newline · ↑↓ history · Ctrl+C stops")
  (add-info! r "Tab completes by parts (tdc: text-draw-centered) · Ctrl+L clears")
  (add-info! r ""))

(define (repl-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-box 1.5 2.5 21 19 (icon-ink flags 'bg-0) 4)
    (stroke-box 1.5 2.5 21 19 (icon-ink flags 'accent) 1.6 4)
    (draw-polyline '((5.5 . 8) (9 . 8) (14.5 . 17)) (icon-ink flags 'accent) 2)
    (draw-line 11 12 7 17 (icon-ink flags 'accent) 2)
    (draw-line 16.5 17 19 17 (icon-ink flags 'text) 2)))

(define (repl-title e)
  (format "REPL — ~a" (env-path e)))

(define (open-repl e own?)
  (define r (rp e '() 0 #f (edit-of "") '() -1 "" #f #f 0 #f #f #f 0 #f (make-semaphore 1)))
  (intro r)
  (define win
    (open-window (repl-title e) 'size '(700 . 430) 'min-size '(260 . 120)
      'app 'repl 'bg 'bg-0 'repl r 'cursor 'ibeam
      'open (lambda (win) (set-rp-win! r win))
      'draw (lambda (win w h) (repl-draw r win w h))
      'key (lambda (win key mods) (repl-key r win key mods))
      'text (lambda (win s) (type! r s))
      'mouse-down (lambda (win x y b c) (repl-down r win x y b c))
      'mouse-move (lambda (win x y) (repl-move r win x y))
      'mouse-up (lambda (win x y b) (set! dragging #f))
      'wheel (lambda (win dx dy)
               (set-rp-scroll! r (max 0 (+ (rp-scroll r) (round->int (* 3 dy)))))
               (invalidate! win))
      'focus (lambda (win) (invalidate! win))
      'close (lambda (win)
               (when (rp-proc r) (kill! (rp-proc r)))
               (when own? (env-drop! e)))))
  win)

(define-app (repl [kind "/"]) "REPL" 'icon repl-icon
  (cond
    [(env? kind) (open-repl kind #f)]
    [(string? kind)
     (open-repl (or (env-find kind)
                    (and (regexp-match? #rx"[.]rkt$" kind) (module-env kind))
                    (error 'repl "no environment ~s; (envs) lists them" kind)) #f)]
    [else (open-repl (env-make! kind) #t)]))

;; A REPL on a window that crashed: $w is the window, $error what was raised.
(define (debug-repl win)
  (define ns (world-namespace))
  (namespace-set-variable-value! '$w win #t ns)
  (namespace-set-variable-value! '$error (window-error win) #t ns)
  (define rw (repl))
  (define r (window-ref rw 'repl))
  (retitle rw (format "Debug — ~a" (window-title win)))
  (clear! r)
  (add-info! r (format "~a crashed. $w is the window, $error what was raised." (window-title win)) 'red)
  (for ([l (in-list (exn->lines (window-error win) 16))]) (add-info! r l 'text-dim))
  (add-info! r "Redefine what failed, then (window-retry! $w)." 'text-faint)
  (add-info! r "")
  rw)
(define (retitle w s) (set-window-title! w s))
(set-box! debug-window-proc debug-repl)
