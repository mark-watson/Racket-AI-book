#lang racket/base
;; kits/syntax: what the REPL and the editor know of Racket's text: colors,
;; matching parens, whether a form is complete, indentation, completion.

(require racket/list racket/string syntax-color/racket-lexer)
(provide syntax-spans matching-paren complete-forms? read-forms indent-at
         completions symbol-before)

(define keywords
  (for/hasheq ([k '(define define-values define-syntax define-syntax-rule define-struct
                    struct lambda λ let let* letrec let-values let*-values letrec-values
                    if cond case when unless begin begin0 set! and or do for for* for/list
                    for/vector for/hash for/fold for/sum for/or for/and for/first for*/list
                    for/hasheq in-range quote quasiquote unquote require provide module module+
                    parameterize with-handlers match match-define else => class class* new send
                    define-app open-window define-style define-palette define-wallpaper
                    define-paint with-clip with-translation with-scale with-turn
                    init field super-new inherit override define/public define/override
                    define/private define-opts define-part theme-rule syntax-rules
                    syntax-case dynamic-wind call/cc case-lambda)])
    (values k #t)))

(define cache (make-weak-hash))

;; ((start end color-key) ...), 0-based, for a text.
(define (syntax-spans text)
  (or (hash-ref cache text #f)
      (let ([v (spans text)])
        (hash-set! cache text v)
        v)))

(define (spans text)
  (define in (open-input-string text))
  (let loop ([after-open? #f] [out '()])
    (define-values (lexeme type paren start end)
      (with-handlers ([exn:fail? (lambda (e) (values eof 'eof #f #f #f))])
        (racket-lexer in)))
    (cond
      [(or (eof-object? lexeme) (eq? type 'eof) (not start)) (reverse out)]
      [else
       (define color
         (case type
           [(comment sexp-comment) 'text-faint]
           [(string) 'green]
           [(constant) 'orange]
           [(parenthesis) 'text-faint]
           [(hash-colon-keyword) 'cyan]
           [(error) 'red]
           [(symbol)
            (define s (string->symbol lexeme))
            (cond [(hash-ref keywords s #f) 'accent-2]
                  [after-open? 'accent]
                  [else 'text])]
           [else 'text]))
       (loop (and (eq? type 'parenthesis) (memq paren '(|(| |[|)) #t)
             (if (eq? type 'white-space)
                 out
                 (cons (list (sub1 start) (sub1 end) color) out)))])))

;; The tokens that are parens: ((pos open? char) ...)
(define (paren-tokens text)
  (for/list ([s (in-list (syntax-spans text))]
             #:when (and (eq? (caddr s) 'text-faint) (= 1 (- (cadr s) (car s)))
                         (memv (string-ref text (car s)) '(#\( #\) #\[ #\] #\{ #\}))))
    (define c (string-ref text (car s)))
    (list (car s) (and (memv c '(#\( #\[ #\{)) #t) c)))

;; The two positions of the paren before the caret (or at it) and its match.
(define (matching-paren text caret)
  (define toks (paren-tokens text))
  (define at
    (or (findf (lambda (t) (and (= (car t) (sub1 caret)) (not (cadr t)))) toks)
        (findf (lambda (t) (and (= (car t) caret) (cadr t))) toks)))
  (and at
       (let ([rest (if (cadr at)
                       (cdr (memq at toks))
                       (cdr (memq at (reverse toks))))])
         (let loop ([r rest] [depth 0])
           (cond [(null? r) #f]
                 [(eq? (cadr (car r)) (cadr at)) (loop (cdr r) (add1 depth))]
                 [(= depth 0) (cons (car at) (car (car r)))]
                 [else (loop (cdr r) (sub1 depth))])))))

(define (read-forms text)
  (define in (open-input-string text))
  (port-count-lines! in)
  (parameterize ([read-accept-reader #t])
    (let loop ([out '()])
      (define f (read-syntax 'repl in))
      (if (eof-object? f) (reverse out) (loop (cons f out))))))

;; #f while the text ends in the middle of a form.
(define (complete-forms? text)
  (with-handlers ([exn:fail:read:eof? (lambda (e) #f)]
                  [exn:fail? (lambda (e) #t)])
    (read-forms text)
    #t))

;; The column a new line at pos should start at.
(define (indent-at text pos)
  (define open
    (let loop ([ts (paren-tokens text)] [stack '()])
      (cond [(or (null? ts) (>= (car (car ts)) pos)) (and (pair? stack) (car stack))]
            [(cadr (car ts)) (loop (cdr ts) (cons (car (car ts)) stack))]
            [else (loop (cdr ts) (if (pair? stack) (cdr stack) stack))])))
  (cond
    [(not open) 0]
    [else
     (define bol (let loop ([i open]) (if (or (= i 0) (char=? (string-ref text (sub1 i)) #\newline)) i (loop (sub1 i)))))
     (define col (- open bol))
     (define head (regexp-match #px"^[^\\s()\\[\\]\"]+" text (add1 open)))
     (define c (string-ref text open))
     (cond
       [(or (not head) (char=? c #\[)) (+ col 1)]
       [(or (hash-ref keywords (string->symbol (car head)) #f)
            (regexp-match? #rx"^(define|with-|call-with|for|let)" (car head)))
        (+ col 2)]
       [else
        ;; line up with the first argument, if it is on the same line
        (define m (regexp-match-positions #px"^[^\\s()\\[\\]\"]+[ ]+(?=[^\\s])" text (add1 open)))
        (if (and m (<= (cdar m) pos) (not (regexp-match? #rx"\n" (substring text open (cdar m)))))
            (- (cdar m) bol)
            (+ col 2))])]))

(define (symbol-before text pos)
  (define m (regexp-match #px"[^\\s()\\[\\]{}\"'`,;]+$" (substring text 0 pos)))
  (if m (car m) ""))

;; Names that start with s, or whose parts' initials do (tdc:
;; text-draw-centered), or that hold it.
(define (completions names s)
  (define n (string-length s))
  (define (initials name)
    (list->string (for/list ([p (in-list (string-split name "-"))]
                             #:when (> (string-length p) 0))
                    (string-ref p 0))))
  (define strs (map symbol->string names))
  (define a (filter (lambda (x) (string-prefix? x s)) strs))
  (define b (filter (lambda (x) (and (not (string-prefix? x s)) (string-prefix? (initials x) s)))
                    strs))
  (define c (if (< n 3) '()
                (filter (lambda (x) (and (not (string-prefix? x s)) (string-contains? x s))) strs)))
  (define (order l) (sort l (lambda (p q) (or (< (string-length p) (string-length q))
                                              (and (= (string-length p) (string-length q)) (string<? p q))))))
  (define all (remove-duplicates (append (order a) (order b) (order c))))
  (if (> (length all) 200) (take all 200) all))
