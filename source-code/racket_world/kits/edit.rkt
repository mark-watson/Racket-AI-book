#lang racket/base
;; kits/edit: editing text, with no drawing. An edit is a text, a caret and an
;; anchor (the other end of the selection). Every change makes a new one, so
;; undoing is only keeping the old ones.

(require racket/string racket/gui/base racket/class
         "../core/base.rkt")
(provide (struct-out edit) edit-of edit-from edit-to edit-selected
         edit-insert edit-delete-selection edit-move edit-key edit-select-all
         edit-select-word edit-selection?
         line-start line-end position->line+col line+col->position
         clipboard-text clipboard-put! command-key?)

(struct edit (text caret anchor) #:transparent)

(define (edit-of s [caret (string-length s)]) (edit s caret caret))
(define (edit-from e) (min (edit-caret e) (edit-anchor e)))
(define (edit-to e) (max (edit-caret e) (edit-anchor e)))
(define (edit-selection? e) (not (= (edit-caret e) (edit-anchor e))))
(define (edit-selected e) (substring (edit-text e) (edit-from e) (edit-to e)))

(define (edit-insert e s)
  (define t (edit-text e))
  (define c (+ (edit-from e) (string-length s)))
  (edit (string-append (substring t 0 (edit-from e)) s (substring t (edit-to e))) c c))
(define (edit-delete-selection e) (edit-insert e ""))
(define (edit-select-all e) (edit (edit-text e) (string-length (edit-text e)) 0))

(define (edit-move e c [select? #f])
  (define k (clamp c 0 (string-length (edit-text e))))
  (edit (edit-text e) k (if select? (edit-anchor e) k)))

(define (line-start t i)
  (let loop ([i i]) (if (or (= i 0) (char=? (string-ref t (sub1 i)) #\newline)) i (loop (sub1 i)))))
(define (line-end t i)
  (define n (string-length t))
  (let loop ([i i]) (if (or (= i n) (char=? (string-ref t i) #\newline)) i (loop (add1 i)))))
(define (position->line+col t i)
  (values (for/sum ([c (in-string t 0 i)]) (if (char=? c #\newline) 1 0))
          (- i (line-start t i))))
(define (line+col->position t line col)
  (let loop ([i 0] [l 0])
    (cond [(= l line) (min (+ i col) (line-end t i))]
          [else
           (define e (line-end t i))
           (if (= e (string-length t)) e (loop (add1 e) (add1 l)))])))

(define (word? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\! #\? #\* #\>))))
(define (word-left t i)
  (let* ([i (let loop ([i i]) (if (and (> i 0) (not (word? (string-ref t (sub1 i))))) (loop (sub1 i)) i))])
    (let loop ([i i]) (if (and (> i 0) (word? (string-ref t (sub1 i)))) (loop (sub1 i)) i))))
(define (word-right t i)
  (define n (string-length t))
  (let* ([i (let loop ([i i]) (if (and (< i n) (not (word? (string-ref t i)))) (loop (add1 i)) i))])
    (let loop ([i i]) (if (and (< i n) (word? (string-ref t i))) (loop (add1 i)) i))))
(define (edit-select-word e i)
  (define t (edit-text e))
  (define a (let loop ([i i]) (if (and (> i 0) (word? (string-ref t (sub1 i)))) (loop (sub1 i)) i)))
  (define b (let loop ([i i]) (if (and (< i (string-length t)) (word? (string-ref t i))) (loop (add1 i)) i)))
  (edit t b a))

(define (clipboard-text)
  (or (send the-clipboard get-clipboard-string (current-milliseconds)) ""))
(define (clipboard-put! s)
  (send the-clipboard set-clipboard-string s (current-milliseconds)))

;; Is it the key of a command (copy, paste, ...) here: Cmd on a Mac, Ctrl too.
(define (command-key? mods) (or (memq 'super mods) (memq 'ctrl mods)))

;; Returns the edit after a key, or #f when the key isn't for editing.
(define (edit-key e key mods #:multiline? [multi? #f])
  (define t (edit-text e))
  (define c (edit-caret e))
  (define sel? (and (memq 'shift mods) #t))
  (define cmd? (memq 'super mods))
  (define word-mod? (or (memq 'alt mods) (memq 'ctrl mods)))
  (define (delete from to) (edit-delete-selection (edit t to from)))
  (case key
    [(left)
     (cond [cmd? (edit-move e (line-start t c) sel?)]
           [word-mod? (edit-move e (word-left t c) sel?)]
           [(and (edit-selection? e) (not sel?)) (edit-move e (edit-from e))]
           [else (edit-move e (sub1 c) sel?)])]
    [(right)
     (cond [cmd? (edit-move e (line-end t c) sel?)]
           [word-mod? (edit-move e (word-right t c) sel?)]
           [(and (edit-selection? e) (not sel?)) (edit-move e (edit-to e))]
           [else (edit-move e (add1 c) sel?)])]
    [(home) (edit-move e (line-start t c) sel?)]
    [(end) (edit-move e (line-end t c) sel?)]
    [(up down)
     (cond
       [(not multi?) #f]
       [else
        (define-values (l col) (position->line+col t c))
        (cond
          [(eq? key 'up)
           (if (= l 0) (edit-move e 0 sel?)
               (edit-move e (line+col->position t (sub1 l) col) sel?))]
          [(= (line-end t c) (string-length t)) (edit-move e (string-length t) sel?)]
          [else (edit-move e (line+col->position t (add1 l) col) sel?)])])]
    [(backspace)
     (cond [(edit-selection? e) (edit-delete-selection e)]
           [cmd? (delete (line-start t c) c)]
           [word-mod? (delete (word-left t c) c)]
           [(= c 0) e]
           [else (delete (sub1 c) c)])]
    [(delete)
     (cond [(edit-selection? e) (edit-delete-selection e)]
           [(= c (string-length t)) e]
           [else (delete c (add1 c))])]
    [(return) (and multi? (edit-insert e "\n"))]
    [else
     (cond
       [(not (command-key? mods)) #f]
       [(not (char? key)) #f]
       [else
        (case key
          [(#\a) (edit-select-all e)]
          [(#\c) (when (edit-selection? e) (clipboard-put! (edit-selected e))) e]
          [(#\x) (cond [(edit-selection? e)
                        (clipboard-put! (edit-selected e))
                        (edit-delete-selection e)]
                       [else e])]
          [(#\v)
           (define s (clipboard-text))
           (edit-insert e (if multi?
                              (string-replace s "\r" "")
                              (string-replace (string-replace s "\r" "") "\n" " ")))]
          [else #f])])]))
