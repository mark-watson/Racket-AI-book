#lang racket/base
;; Starts the desktop: ./desktop, or racket desktop.rkt.

(require racket/cmdline racket/class racket/gui/base racket/runtime-path
         "core/base.rkt" "core/theme.rkt" "core/windows.rkt" "core/world.rkt"
         "core/loader.rkt" "core/apps.rkt"
         "looks/palettes.rkt" "looks/wallpapers.rkt" "looks/styles.rkt"
         "desktop-ui/toasts.rkt" "desktop-ui/bars.rkt" "desktop-ui/actions.rkt"
         "desktop-ui/screen.rkt"
         (only-in "main.rkt")
         ;; the world has all of these; so do apps that require them
         (only-in racket) (only-in racket/draw) (only-in racket/sandbox))
(provide boot! pump)

(define-runtime-path main-path "main.rkt")
(define-runtime-path styles-path "looks/styles.rkt")
(define-runtime-path apps-path "apps/all.rkt")
(define-runtime-path demos-path "demo/all.rkt")
(define-namespace-anchor anchor)

(define (make-world-namespace)
  (define ns (namespace-anchor->empty-namespace anchor))
  (parameterize ([current-namespace ns])
    (namespace-require 'racket)
    (namespace-require 'racket/gui/base)
    (namespace-require 'racket/draw)
    (namespace-require main-path)
    (namespace-require styles-path))
  ns)

;; Makes the world, with no screen yet. Programs and the tests call this.
(define (boot! #:demos? [demos? #t] #:user-files? [user? #t] #:saved-look? [saved? #t])
  (collection-links-setup!)
  (define ns (make-world-namespace))
  (set-world-namespace! ns)
  (current-namespace ns)
  (install-actions!)
  (namespace-require apps-path)
  (when demos? (namespace-require demos-path))
  (on-load-event!
   (lambda (kind path msg)
     (define-values (dir name d?) (split-path path))
     (case kind
       [(added) (notify (format "~a loaded" name) 'green)]
       [(changed) (notify (format "~a reloaded" name) 'green)]
       [(removed) (notify (format "~a removed" name) 'yellow)])))
  (when user?
    (ensure-user-folders!)
    (load-user-files!))
  (when saved?
    (theme-data-load! (read-data-file (build-path (world-home) "theme.rktd") '())))
  ns)

;; Keeps the look, soon after each change.
(define (watch-look!)
  (define pending #f)
  (on-theme-change!
   (lambda ()
     (unless pending
       (set! pending #t)
       (after 1500 (lambda () (set! pending #f) (save-look!)))))))

;; Lets the world's events and timers run for ms milliseconds.
(define (pump [ms 100])
  (define end (+ (now-ms) ms))
  (let loop ()
    (when (< (now-ms) end)
      (let drain () (when (yield) (drain)))
      (sleep/yield 0.005)
      (loop))))

(module+ main
  (define headless? #f)
  (define shot #f)
  (define demos? #t)
  (define user? #t)
  (define evals '())
  (define style #f)
  (define size '(1440 . 900))
  (define repl? #t)
  (define wait 400)
  (command-line
   #:program "desktop"
   #:once-each
   [("--headless") "Run without a window: evaluate, take the screenshot, exit" (set! headless? #t)]
   [("--screenshot") file "Save the screen as a PNG and exit" (set! shot file)]
   [("--wait") ms "How long to let the world run before the screenshot" (set! wait (string->number ms))]
   [("--style") name "Start in this style" (set! style (string->symbol name))]
   [("--size") wxh "The window's size, such as 1440x900"
               (let ([m (regexp-match #rx"^([0-9]+)x([0-9]+)$" wxh)])
                 (unless m (raise-user-error 'desktop "--size wants WIDTHxHEIGHT"))
                 (set! size (cons (string->number (cadr m)) (string->number (caddr m)))))]
   [("--no-demos") "Leave the demos out" (set! demos? #f)]
   [("--no-user-files") "Load nothing from ~/racket_world.d" (set! user? #f)]
   [("--no-repl") "Open no REPL at the start" (set! repl? #f)]
   #:multi
   [("--eval" "-e") form "Evaluate a form at \"/\" once the world has started"
                    (set! evals (append evals (list form)))]
   #:args folders
   (for ([f (in-list folders)])
     (unless (directory-exists? f) (raise-user-error 'desktop "no folder ~a" f))
     (add-user-folder! f)))
  ;; Ctrl+C in the terminal, SIGTERM and SIGHUP quit, however busy the world is
  (let ([usual (uncaught-exception-handler)] [main (current-thread)])
    (uncaught-exception-handler
     (lambda (e)
       (if (and (exn:break? e) (eq? (current-thread) main))
           (begin (unless headless? (save-look!)) (exit 130))
           (usual e)))))
  (define ns (boot! #:demos? demos? #:user-files? user? #:saved-look? (not headless?)))
  (when style (set-style! style))
  (unless headless? (watch-look!))
  (set-screen-size! (car size) (cdr size))
  (unless headless? (open-screen! (car size) (cdr size)))
  (when repl? (app-launch! 'repl))
  (for ([f (in-list evals)])
    (with-handlers ([exn:fail? (lambda (e)
                                 (eprintf "~a\n" (exn-message e))
                                 (report-error! '--eval e))])
      (parameterize ([current-namespace ns])
        (for ([s (in-port read (open-input-string f))]) (eval s))))
    (world-changed!))
  (cond
    [(or headless? shot)
     (pump wait)
     (when shot (screenshot! shot))
     (exit 0)]
    [else
     (start-status!)
     (when user? (watch-user-files!))
     (yield 'wait)]))
