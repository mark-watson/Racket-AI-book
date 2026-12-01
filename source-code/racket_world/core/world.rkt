#lang racket/base
;; core/world: "/", the namespace the world's REPL evaluates in; processes;
;; and the errors seen so far.

(require racket/list racket/gui/base racket/class
         "base.rkt" "theme.rkt")
(provide value-in world-namespace set-world-namespace! world-define! world-undefine!
         world-changed! run-in-world call-in-world world-eventspace
         world-thread?
         (struct-out proc) procs spawn kill! proc-done? proc-cpu-ms
         proc-changed-hook
         report-error! recent-errors clear-errors! (struct-out err)
         on-error! exn->lines
         after cancel!)

;; -------------------------------------------------------------- the namespace

(define *ns* #f)
(define (world-namespace) *ns*)
(define cache (make-hasheq))           ; name -> value, for the parts

(define (set-world-namespace! ns)
  (set! *ns* ns)
  (world-changed!))

;; What "/" defines may have changed: look names up again.
(define (world-changed!)
  (set! cache (make-hasheq)))

(define (world-define! name value)
  (when *ns*
    (namespace-set-variable-value! name value #t *ns*)
    (world-changed!)))
(define (world-undefine! name)
  (when *ns*
    (with-handlers ([void void])
      (namespace-undefine-variable! name *ns*))
    (world-changed!)))

;; A name's value in a namespace. A procedure that takes keywords is bound as
;; syntax, so it has to be evaluated.
(define (value-in ns name default)
  (with-handlers ([void (lambda (e) default)])
    (namespace-variable-value
     name #t
     (lambda ()
       (parameterize ([current-namespace ns])
         (define id (namespace-symbol->identifier name))
         (if (identifier-binding id) (eval id) default)))
     ns)))

(define none (string->uninterned-symbol "none"))
(set-world-value-proc!
 (lambda (name default)
   (cond
     [(not *ns*) default]
     [else
      (define c cache)
      (define v (hash-ref c name none))
      (define r
        (if (eq? v none)
            (let ([v (value-in *ns* name none)])
              (hash-set! c name v)
              v)
            v))
      (if (eq? r none) default r)])))

;; ------------------------------------------------------------ the event thread

(define world-eventspace (make-parameter (current-eventspace)))
(define main-thread (current-thread))
(define (world-thread?)
  (eq? (current-thread) (eventspace-handler-thread (world-eventspace))))

;; Runs thunk in the world's event thread, soon.
(define (run-in-world thunk)
  (parameterize ([current-eventspace (world-eventspace)])
    (queue-callback thunk)))

;; Runs thunk there, waits, and returns its value.
(define (call-in-world thunk)
  (cond
    [(world-thread?) (thunk)]
    [else
     (define ch (make-channel))
     (run-in-world
      (lambda ()
        (define r (with-handlers ([void (lambda (e) (lambda () (raise e)))])
                    (define v (thunk))
                    (lambda () v)))
        (thread (lambda () (channel-put ch r)))))
     ((channel-get ch))]))

;; Runs thunk in ms milliseconds. Returns a timer that (cancel! t) stops.
(define (after ms thunk)
  (parameterize ([current-eventspace (world-eventspace)])
    (new timer%
         [notify-callback (lambda ()
                            (with-handlers ([exn:fail? (lambda (e)
                                                         (report-error! 'timer e))])
                              (thunk)))]
         [interval (max 1 (round->int ms))]
         [just-once? #t])))
(define (cancel! t) (send t stop))

;; ------------------------------------------------------------------ processes

(struct proc (id name thread custodian started
                 [state #:mutable] [result #:mutable]))
(define *procs* '())
(define next-id 1)
(define proc-changed-hook (box void))
(define (procs) *procs*)
(define (proc-done? p) (not (eq? (proc-state p) 'running)))
(define (proc-cpu-ms p) (current-process-milliseconds (proc-thread p)))

(define (spawn name thunk)
  (define cust (make-custodian))
  (define go (make-semaphore 0))
  (define id (atomically (begin0 next-id (set! next-id (add1 next-id)))))
  (define p #f)
  (define th
    (parameterize ([current-custodian cust])
      (thread
       (lambda ()
         (semaphore-wait go)
         (with-handlers ([exn:break? (lambda (e) (set-proc-state! p 'stopped))]
                         [void (lambda (e)
                                 (set-proc-state! p 'failed)
                                 (set-proc-result! p e)
                                 (report-error! name e))])
           (set-proc-result! p (thunk))
           (set-proc-state! p 'done))
         (retire! p)))))
  (set! p (proc id (format "~a" name) th cust (now-ms) 'running #f))
  (atomically (set! *procs* (append *procs* (list p))))
  (semaphore-post go)
  ((unbox proc-changed-hook))
  p)

(define (retire! p)
  (atomically (set! *procs* (remq p *procs*)))
  ((unbox proc-changed-hook)))

(define (kill! p)
  (unless (proc-done? p) (set-proc-state! p 'killed))
  (retire! p)
  (custodian-shutdown-all (proc-custodian p)))

;; --------------------------------------------------------------------- errors

(struct err (time who exn))
(define *errors* '())
(define *error-hooks* '())
(define (recent-errors) *errors*)
(define (clear-errors!) (set! *errors* '()))
(define (on-error! p) (set! *error-hooks* (cons p *error-hooks*)))

(define (report-error! who e)
  (define r (err (current-seconds) who e))
  (atomically
   (set! *errors* (let ([l (cons r *errors*)])
                    (if (> (length l) 50) (take l 50) l))))
  (for ([h (in-list *error-hooks*)])
    (with-handlers ([void void]) (h r)))
  r)

;; The message, then where it was raised.
(define (exn->lines e [n 12])
  (define msg (regexp-split #rx"\n" (condition->string e)))
  (define ctx
    (if (exn? e)
        (for/list ([c (in-list (continuation-mark-set->context
                                (exn-continuation-marks e)))]
                   [i (in-range n)])
          (define s (cdr c))
          (format "   ~a~a"
                  (or (car c) "…")
                  (if (srcloc? s)
                      (format "  ~a:~a"
                              (let ([src (srcloc-source s)])
                                (if (path? src)
                                    (let-values ([(b nm d) (split-path src)])
                                      (path->string nm))
                                    src))
                              (or (srcloc-line s) "?"))
                      "")))
        '()))
  (append msg ctx))
