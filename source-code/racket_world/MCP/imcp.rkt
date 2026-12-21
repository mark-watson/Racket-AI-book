#lang racket/base
;; Minimal MCP client for the local iMCP macOS service (stdio transport).
;; Server: /Applications/iMCP.app/Contents/MacOS/imcp-server

(require json racket/port racket/system)

(provide imcp-server-path imcp-timeout (struct-out imcp) start-imcp stop-imcp
         imcp-request imcp-notify imcp-tools imcp-call)

(define imcp-server-path
  "/Applications/iMCP.app/Contents/MacOS/imcp-server")

(define imcp-timeout (make-parameter 10)) ; seconds per request

(struct imcp (proc in out err err-buf ctl [next-id #:mutable]))

(define (imcp-stderr-text s)
  (define raw (get-output-string (imcp-err-buf s)))
  (if (equal? raw "") "" (string-append ": " raw)))

(define (start-imcp [path imcp-server-path])
  (unless (file-exists? path)
    (error 'start-imcp "iMCP server not found at ~a" path))
  (define-values (in out pid err ctl) (apply values (process* path)))
  (define err-buf (open-output-string))
  (thread
   (lambda ()
     (with-handlers ([exn:fail? void])
       (copy-port err err-buf))))
  (define s (imcp pid in out err err-buf ctl 0))
  (with-handlers ([exn:fail? (lambda (e) (stop-imcp s) (raise e))])
    (imcp-request s "initialize"
                  (hash 'protocolVersion "2024-11-05"
                        'capabilities (hash)
                        'clientInfo (hash 'name "racket_world" 'version "0.1")))
    (imcp-notify s "notifications/initialized" (hash)))
  s)

(define (stop-imcp s)
  (with-handlers ([exn:fail? void]) (close-output-port (imcp-out s)))
  (with-handlers ([exn:fail? void]) (close-input-port (imcp-in s)))
  (with-handlers ([exn:fail? void]) (close-input-port (imcp-err s)))
  (with-handlers ([exn:fail? void]) ((imcp-ctl s) 'kill))
  (with-handlers ([exn:fail? void]) ((imcp-ctl s) 'wait)))

(define (imcp-notify s method params)
  (write-json (hash 'jsonrpc "2.0" 'method method 'params params) (imcp-out s))
  (newline (imcp-out s))
  (flush-output (imcp-out s)))

;; Send a request and return the decoded result; error JSON raises 'exn.
(define (imcp-request s method params)
  (define id (imcp-next-id s))
  (set-imcp-next-id! s (add1 id))
  (write-json (hash 'jsonrpc "2.0" 'id id 'method method 'params params)
              (imcp-out s))
  (newline (imcp-out s))
  (flush-output (imcp-out s))
  (define deadline (+ (current-inexact-milliseconds) (* 1000 (imcp-timeout))))
  (let loop ()
    (define rem (/ (max 0 (- deadline (current-inexact-milliseconds))) 1000.0))
    (unless (sync/timeout rem (imcp-in s))
      (error 'imcp-request "timed out waiting for iMCP (~a)~a" method (imcp-stderr-text s)))
    (define msg (read-json (imcp-in s)))
    (cond [(eof-object? msg)
           (error 'imcp-request "iMCP server closed connection (~a)~a" method (imcp-stderr-text s))]
          [(not (hash? msg)) (loop)]
          [(eq? (hash-ref msg 'id #f) id)
           (define res (hash-ref msg 'result #f))
           (define err (hash-ref msg 'error #f))
           (cond [err (error 'imcp-request
                             "~a (code ~a)"
                             (hash-ref err 'message "?")
                             (hash-ref err 'code "?"))]
                 [else res])]
          [else (loop)])))

(define (imcp-tools s)
  (hash-ref (imcp-request s "tools/list" (hash)) 'tools '()))

;; Call a tool; return its decoded result JSON (content items under "content").
(define (imcp-call s name [args (hash)])
  (imcp-request s "tools/call"
                (hash 'name name 'arguments args)))