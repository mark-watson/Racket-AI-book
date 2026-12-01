#lang racket/base
;; desktop-ui/launcher: the menu of apps and of what the desktop does.

(require racket/list
         "../core/base.rkt"
         "../core/theme.rkt" "../core/draw.rkt" "../core/windows.rkt"
         "../core/world.rkt" "../core/apps.rkt" "menu.rkt")
(provide open-launcher! toggle-launcher! launcher-open? add-launcher-action!
         launcher-actions launcher-apps)

(define *actions* '())                 ; ((label thunk) ...)
(define (add-launcher-action! label thunk)
  (set! *actions* (registry-add *actions* (list label thunk) car)))
(define (launcher-actions) *actions*)

(define (launcher-apps)
  (for/list ([a (in-list (sort (apps) string-ci<? #:key app-title))])
    (list (app-title a)
          (lambda () (app-launch! a))
          (lambda (x y s flags) (draw-app-icon x y s flags a)))))

(define (launcher-open?) (equal? (menu-title-open) "launcher"))
(define (open-launcher! [x 6] [y (+ 2 (theme 'topbar-height))] #:above? [above? #f])
  (open-menu! x y #:filter? #t #:title "launcher" #:width 230 #:above? above?
              (append (launcher-apps) '(separator) *actions*)))
(define (toggle-launcher!)
  (if (menu-open?) (close-menu!) (open-launcher!)))
