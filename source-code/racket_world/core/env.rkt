#lang racket/base
;; core/env: the tree of environments. "/" is the world. A child is a
;; namespace of its own, of one of these kinds:
;;
;;   private   Racket and what reads the world; a define stays in it
;;   world     the same, with every name of the world's
;;   pure      plain Racket: none of the world's names
;;   sandbox   Racket in racket/sandbox: no files, no network, limited memory

(require racket/list racket/path racket/sandbox racket/runtime-path
         "base.rkt" "world.rkt" "apps.rkt")
(provide module-env env? env-path env-kind env-namespace env-parent
         envs env-find env-make! env-drop! env-eval env-names env-own-names
         env-kinds on-envs-change! world-env)

(struct env (path kind [namespace #:mutable] evaluator parent base))

(define-runtime-path api-path "../main.rkt")
(define env-kinds '(private world pure sandbox))
(define *envs* '())
(define *hooks* '())
(define (on-envs-change! p) (set! *hooks* (cons p *hooks*)))
(define (changed!) (for ([p (in-list *hooks*)]) (p)))

(define root (env "/" 'root #f #f #f '()))
(define (world-env)
  (set-env-namespace! root (world-namespace))
  root)
(define (envs) (cons (world-env) *envs*))
(define (env-find path)
  (findf (lambda (e) (string=? (env-path e) path)) (envs)))

(define *next* 0)
(define (fresh-path kind)
  (set! *next* (add1 *next*))
  (format "/~a-~a" kind *next*))

;; The environment inside one of the world's modules, named by its file:
;; (module-env "core/windows.rkt"). Its names can be read in any edition, and
;; redefined in the hacker edition (./desktop --hacker).
(define-runtime-path project-dir "..")
(define (module-env file)
  (define path (simple-form-path (build-path project-dir file)))
  (unless (file-exists? path) (error 'module-env "no module ~a" file))
  (or (env-find file)
      (let ([e (env file 'module
                    (parameterize ([current-namespace (world-namespace)])
                      (dynamic-require path (void))
                      (module->namespace path))
                    #f "/" #f)])
        (atomically (set! *envs* (append *envs* (list e))))
        (changed!)
        e)))

;; The names a private environment has of the world's: those that only read.
(define readers
  '(theme theme-source theme-keys styles palettes wallpapers windows find-window
    window-title window-x window-y window-w window-h window-ref window-app
    focused-window apps app-title procs proc-name now-ms sleep-ms text-width
    font-line-height mix alpha rgb screen-w screen-h recent-errors env-names
    envs env-path notify))

(define (fresh-namespace) (parameterize ([current-namespace (world-namespace)])
                            (define ns (make-base-empty-namespace))
                            (define from (world-namespace))
                            (for ([m '(racket/base racket/gui/base racket/draw racket/class)])
                              (namespace-attach-module from m ns))
                            (namespace-attach-module from api-path ns)
                            ns))

(define (env-make! kind [path (fresh-path kind)] #:parent [parent "/"])
  (when (env-find path) (error 'env-make! "there is already an environment ~a" path))
  (define-values (ns evaluator)
    (case kind
      [(pure)
       (define ns (make-base-empty-namespace))
       (parameterize ([current-namespace ns]) (namespace-require 'racket))
       (values ns #f)]
      [(private world)
       (define ns (fresh-namespace))
       (parameterize ([current-namespace ns])
         (namespace-require 'racket)
         (case kind
           [(world)
            (namespace-require api-path)
            ;; and the apps, which are the world's own definitions
            (for ([n (in-list (world-definitions))])
              (namespace-set-variable-value! n (lookup n) #t ns))
            (for ([n (in-list (apps))])
              (namespace-set-variable-value! n (app-procedure n) #t ns))]
           [else
            (for ([n (in-list readers)])
              (define v (lookup n))
              (when v (namespace-set-variable-value! n v #t ns)))]))
       (values ns #f)]
      [(sandbox)
       (define ev
         (parameterize ([current-library-collection-links
                         ;; (the sandbox reads only paths there)
                         (filter (lambda (l) (not (hash? l)))
                                 (current-library-collection-links))]
                        [sandbox-output 'string] [sandbox-error-output 'string]
                        [sandbox-memory-limit 128] [sandbox-eval-limits '(30 64)])
           (make-evaluator 'racket)))
       (values #f ev)]
      [else (error 'env-make! "the kinds are ~a" env-kinds)]))
  (define e (env path kind ns evaluator parent
                 (if ns (parameterize ([current-namespace ns])
                          (for/hasheq ([s (in-list (namespace-mapped-symbols))]) (values s #t)))
                     #hasheq())))
  (atomically (set! *envs* (append *envs* (list e))))
  (changed!)
  e)

(define (lookup n) (value-in (world-namespace) n #f))

;; What "/" itself defines, beyond its modules' names.
(define (world-definitions)
  (parameterize ([current-namespace (world-namespace)])
    (for/list ([s (in-list (namespace-mapped-symbols))]
               #:when (and (not (identifier-binding (namespace-symbol->identifier s)))
                           (lookup s)))
      s)))

(define (env-drop! e)
  (unless (string=? (env-path e) "/")
    (when (env-evaluator e) (kill-evaluator (env-evaluator e)))
    (atomically (set! *envs* (remq e *envs*)))
    (changed!)))

(define (env-names e)
  (if (env-namespace e)
      (parameterize ([current-namespace (env-namespace e)])
        (sort (namespace-mapped-symbols) symbol<?))
      '()))
(define (env-own-names e)
  (cond
    [(not (env-namespace e)) '()]
    [(eq? (env-kind e) 'module)
     ;; what it defines itself
     (parameterize ([current-namespace (env-namespace e)])
       (filter (lambda (s)
                 (define b (identifier-binding (namespace-symbol->identifier s)))
                 (or (not b)
                     (and (pair? b)
                          (equal? (car b) (module-path-index-join #f #f)))))
               (env-names e)))]
    [(string=? (env-path e) "/") (sort (world-definitions) symbol<?)]
    [else (filter (lambda (s) (not (hash-ref (env-base e) s #f))) (env-names e))]))

;; Evaluates a form there; its values, as a list.
(define (env-eval e form)
  (cond
    [(env-evaluator e)
     (define ev (env-evaluator e))
     (dynamic-wind
      void
      (lambda () (call-with-values (lambda () (ev form)) list))
      (lambda ()
        (when (evaluator-alive? ev)
          (define o (get-output ev))
          (define x (get-error-output ev))
          (when (string? o) (write-string o))
          (when (string? x) (write-string x)))))]
    [else
     (define ns (if (string=? (env-path e) "/") (world-namespace) (env-namespace e)))
     (parameterize ([current-namespace ns])
       (begin0
         (call-with-values (lambda () (eval (namespace-syntax-introduce
                                             (datum->syntax #f form))))
                           list)
         (when (memq (env-kind e) '(root module)) (world-changed!))))]))
