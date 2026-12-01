#lang racket/base
;; core/base: small helpers everything else uses. No GUI here.

(require (for-syntax racket/base)
         racket/list
         racket/path
         (only-in racket/math pi)
         ffi/unsafe/atomic)
(provide (all-defined-out) pi)

(define (clamp v lo hi) (max lo (min hi v)))

(define (now-ms) (current-inexact-milliseconds))

;; Waits, letting the rest of the world run (call it in a process or REPL,
;; not in a window's handler).
(define (sleep-ms ms) (sleep (/ ms 1000.0)))

;; Runs a short body with no thread switch, so a REPL's thread and the event
;; thread never interleave inside it. The body must not block or raise.
(define-syntax-rule (atomically body ...)
  (call-as-atomic (lambda () body ...)))

;; ------------------------------------------------------------------ plists
;; Options are lists of symbols and values: '(size (300 . 200) title "x").
;; A bare symbol is a flag: '(primary).

(define (opt opts key [default #f])
  (let loop ([p opts])
    (cond [(or (null? p) (not (pair? p))) default]
          [(eq? (car p) key) (if (pair? (cdr p)) (cadr p) default)]
          [else (loop (cdr p))])))

(define (opt-flag? opts key) (and (memq key opts) #t))

;; For strict key/value lists.
(define (plist-ref p key [default #f])
  (cond [(or (null? p) (null? (cdr p))) default]
        [(eq? (car p) key) (cadr p)]
        [else (plist-ref (cddr p) key default)]))

(define (plist-set p key v)
  (let loop ([p p])
    (cond [(null? p) (list key v)]
          [(eq? (car p) key) (list* key v (cddr p))]
          [else (list* (car p) (cadr p) (loop (cddr p)))])))

(define (plist-remove p key)
  (cond [(null? p) '()]
        [(eq? (car p) key) (plist-remove (cddr p) key)]
        [else (list* (car p) (cadr p) (plist-remove (cddr p) key))]))

(define (keywords->plist kws vals)
  (append*
   (for/list ([k (in-list kws)] [v (in-list vals)])
     (list (string->symbol (keyword->string k)) v))))

;; (define-opts (name pos ... . opts) body ...)
;; A procedure whose options may be given as symbols, Schevana's way
;; ('size '(300 . 200)), or as Racket keywords (#:size '(300 . 200)).
;; A keyword given #f is the same as leaving the option out.
(define-syntax (define-opts stx)
  (syntax-case stx ()
    [(_ (name . formals) body ...)
     #'(define name
         (let ([proc (let ([name (lambda formals body ...)]) name)])
           (procedure-rename
            (make-keyword-procedure
             (lambda (kws vals . args)
               (apply proc
                      (append args
                              (keywords->plist*  kws vals))))
             proc)
            'name)))]))

;; (a #t is a flag alone, a #f is dropped)
(define (keywords->plist* kws vals)
  (append*
   (for/list ([k (in-list kws)] [v (in-list vals)] #:when v)
     (define s (string->symbol (keyword->string k)))
     (if (eq? v #t) (list s #t) (list s v)))))

;; ------------------------------------------------------------------ lists

;; Puts item in a registry list, in place of the one with the same key.
(define (registry-add lst item key)
  (define k (key item))
  (if (memf (lambda (x) (equal? (key x) k)) lst)
      (map (lambda (x) (if (equal? (key x) k) item x)) lst)
      (append lst (list item))))

(define (string-contains-ci? s sub)
  (define a (string-downcase s))
  (define b (string-downcase sub))
  (define n (string-length b))
  (for/or ([i (in-range 0 (add1 (- (string-length a) n)))])
    (string=? (substring a i (+ i n)) b)))

(define (round->int x) (inexact->exact (round x)))
(define (floor->int x) (inexact->exact (floor x)))
(define (ceil->int x) (inexact->exact (ceiling x)))

(define (~1 x)                        ; one decimal
  (define n (round->int (* 10 x)))
  (define a (abs n))
  (format "~a~a.~a" (if (< n 0) "-" "") (quotient a 10) (remainder a 10)))

(define (pad2 n) (if (< n 10) (format "0~a" n) (number->string n)))

;; Returns the message of anything raised.
(define (condition->string e)
  (cond [(exn? e) (exn-message e)]
        [else (format "raised ~s" e)]))

;; ------------------------------------------------------------------ places
;; Everything a person adds lives here. RACKET_WORLD_HOME overrides it.
(define (world-home)
  (define e (getenv "RACKET_WORLD_HOME"))
  (if e
      (simple-form-path e)
      (build-path (find-system-path 'home-dir) "racket_world.d")))

(define (write-data-file path datum)
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning "racket_world: can't save ~a: ~a"
                                            path (exn-message e)))])
    (define-values (dir name d?) (split-path path))
    (unless (directory-exists? dir)
      (let mk ([d dir])
        (unless (directory-exists? d)
          (define-values (up n x) (split-path d))
          (when (path? up) (mk up))
          (make-directory d))))
    (define tmp (path-add-extension path #".tmp"))
    (call-with-output-file tmp #:exists 'truncate
      (lambda (o) (write datum o) (newline o)))
    (rename-file-or-directory tmp path #t)))

(define (read-data-file path default)
  (if (file-exists? path)
      (with-handlers ([exn:fail? (lambda (e) default)])
        (define d (call-with-input-file path read))
        (if (eof-object? d) default d))
      default))
