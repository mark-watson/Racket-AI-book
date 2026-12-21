#lang racket/base
;; CLI: racket MCP/cli.rkt list
;;      racket MCP/cli.rkt call <tool> ['<json-args> | key=value ...]
;; e.g. racket MCP/cli.rkt call weather_current location="Cupertino, CA"

(require json racket/cmdline racket/list racket/match racket/port racket/pretty racket/string "imcp.rkt")

(define subcommand (make-parameter #f))
(define tool-name (make-parameter #f))
(define tool-args (make-parameter '()))

(command-line
 #:once-each
 #:args args
 (subcommand (and (pair? args) (car args)))
 (tool-name (and (pair? args) (pair? (cdr args)) (cadr args)))
 (tool-args (if (and (pair? args) (pair? (cdr args))) (cddr args) '())))

(define (parse-val s)
  (with-handlers ([exn:fail? (lambda (_) s)])
    (string->jsexpr s)))

(define (kv->hash kvs)
  (cond
    [(and (= (length kvs) 1)
          (regexp-match? #rx"^\\s*\\{" (car kvs)))
     (define j (string->jsexpr (car kvs)))
     (unless (hash? j) (error 'cli "expected JSON object: ~a" (car kvs)))
     j]
    [else
     (for/hash ([kv (in-list kvs)])
       (define m (regexp-match #rx"^([^=]+)=(.*)$" kv))
       (unless m (error 'cli "expected key=value: ~a" kv))
       (values (string->symbol (cadr m)) (parse-val (caddr m))))]))

(module+ main
  (unless (member (subcommand) '("list" "call"))
    (eprintf "usage: cli.rkt list | call <tool> ['<json-args>' | key=value ...]\n")
    (exit 1))
  (define srv (start-imcp))
  (dynamic-wind
    void
    (lambda ()
      (match (subcommand)
        ["list"
         (for ([t (in-list (imcp-tools srv))])
           (define lines (string-split (hash-ref t 'description "") "\n"))
           (printf "~a\t~a\n"
                   (hash-ref t 'name)
                   (if (pair? lines) (car lines) "")))]
        ["call"
         (define name (tool-name))
         (unless name (error 'cli "usage: call <tool> ['<json-args>' | key=value ...]"))
         (pretty-print (imcp-call srv name (kv->hash (tool-args))))]))
    (lambda () (stop-imcp srv))))