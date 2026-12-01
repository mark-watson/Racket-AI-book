#lang racket/base
;; desktop-ui/actions: what the desktop itself does, and the keys for it.

(require racket/class racket/draw racket/gui/base
         "../core/base.rkt" "../core/theme.rkt" "../core/windows.rkt"
         "../core/world.rkt" "../core/apps.rkt" "../core/loader.rkt"
         "toasts.rkt" "menu.rkt" "launcher.rkt")
(provide screenshot! full-screen! quit-world! render-to-bitmap set-full-screen-proc!
         install-actions! save-look! new-repl! open-folder!)

(define full-screen-box (box void))
(define (set-full-screen-proc! p) (set-box! full-screen-box p))
(define (full-screen!) ((unbox full-screen-box)))

(define (save-look!)
  (write-data-file (build-path (world-home) "theme.rktd") (theme-data)))

(define (quit-world!)
  (save-look!)
  (exit 0))

(define (render-to-bitmap)
  (define bm (make-bitmap (screen-w) (screen-h) #f #:backing-scale (backing-scale)))
  (render-world! (new bitmap-dc% [bitmap bm]))
  bm)

;; Saves the screen as a PNG: ~/racket_world-N.png, or the file given.
(define (screenshot! [file #f])
  (call-in-world
   (lambda ()
     (define path
       (or file
           (let loop ([n 1])
             (define p (build-path (find-system-path 'home-dir)
                                   (format "racket_world-~a.png" n)))
             (if (file-exists? p) (loop (add1 n)) p))))
     (send (render-to-bitmap) save-file path 'png)
     (notify (format "Saved ~a" path) 'green)
     path)))

(define (new-repl!) (app-launch! 'repl))

(define (open-folder! dir)
  (define cmd (case (system-type 'os)
                [(macosx) "open"] [(windows) "explorer"] [else "xdg-open"]))
  (define exe (find-executable-path cmd))
  (when exe
    (define-values (p o i e) (subprocess #f #f #f exe (path->string (simplify-path dir))))
    (close-output-port i) (close-input-port o) (close-input-port e)))

(define-syntax-rule (with-focused win body ...)
  (lambda () (let ([win (focused-window)]) (when win body ...))))

(define (install-actions!)
  (bind-key! '(f1) toggle-launcher!)
  (bind-key! '(ctrl tab) (lambda () (cycle-windows!)))
  (bind-key! '(ctrl shift tab) (lambda () (cycle-windows! #t)))
  (bind-key! '(ctrl shift #\w) (with-focused win (window-action! win 'close)))
  (bind-key! '(ctrl shift #\m) (with-focused win (window-action! win 'maximize)))
  (bind-key! '(ctrl shift #\n) (with-focused win (window-action! win 'minimize)))
  (bind-key! '(ctrl shift #\t) tile-windows!)
  (bind-key! '(ctrl shift #\r) new-repl!)
  (bind-key! '(f11) full-screen!)
  (bind-key! '(f12) (lambda () (screenshot!)))
  (add-launcher-action! "Tile windows" tile-windows!)
  (add-launcher-action! "Cascade windows" cascade-windows!)
  (add-launcher-action! "Reload your files" (lambda () (notify (format "Reloaded ~a files" (reload!)))))
  (add-launcher-action! "Open your apps folder"
                        (lambda () (open-folder! (build-path (world-home) "apps"))))
  (add-launcher-action! "Full screen" full-screen!)
  (add-launcher-action! "Screenshot" (lambda () (screenshot!)))
  (add-launcher-action! "Quit" quit-world!))
