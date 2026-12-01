#lang racket_world
;; An app made with the widget kit, and with Racket's native file dialogs.

(define-app (notepad) "Notepad"
  (define ui (make-ui))
  (define file #f)
  (define (title! win)
    (set-window-title! win (if file (format "Notepad — ~a" (file-name-from-path file)) "Notepad")))
  (define (open! win)
    (define f (get-file "Open a text file"))
    (when f
      (set! file f)
      (window-set! win 'text (file->string f))
      (title! win)))
  (define (save! win)
    (define f (or file (put-file "Save the text")))
    (when f
      (set! file f)
      (call-with-output-file f #:exists 'truncate
        (lambda (o) (write-string (window-ref win 'text "") o)))
      (title! win)
      (notify (format "Saved ~a" f) 'green)))
  (apply open-window "Notepad" #:size '(520 . 380) #:text ""
    #:draw (lambda (win w h)
             (ui-begin! ui)
             (define y
               (ui-toolbar ui 'tools 10 8 (- w 20)
                 (list (list 'open "Open…" (lambda () (open! win)))
                       (list 'save "Save" (lambda () (save! win)) 'primary))))
             (ui-text-area ui 'text 10 (+ y 8) (- w 20) (- h y 18)
                           (window-ref win 'text "")
                           (lambda (s) (window-set! win 'text s))
                           #:font 'mono)
             (ui-end! ui w h))
    (ui-handlers ui)))
