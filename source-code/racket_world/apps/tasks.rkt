#lang racket/base
;; apps/tasks: a small task manager: a board and a list. The tasks are live
;; values, kept in ~/racket_world.d/tasks.rktd; a window shows each change at
;; once:
;;
;;   (tasks-list 'status 'doing)        (find-task 12)
;;   (add-task! "Fix the menu" 'priority 'high 'tags '("ui"))
;;   (set-task! 12 'status 'review)     (move-task! 12 'done)
;;   (set-task! 13 'blocked-by '(10))   (task-blockers 13)  (task-blocks 10)
;;   (delete-task! 12)
;;
;; Keys, with no field focused: n a new task, / search, v the other view.

(require "common.rkt")
(provide tasks task? find-task tasks-list add-task! set-task! move-task! delete-task!
         task-id task-title task-status task-priority task-tags task-notes
         task-assignee task-blocked-by task-blockers task-blocks)

(struct task (id [title #:mutable] [status #:mutable] [priority #:mutable] [tags #:mutable]
                 [notes #:mutable] [assignee #:mutable] [blocked-by #:mutable])
  #:property prop:custom-write
  (lambda (t port mode) (fprintf port "#<task ~a ~s ~a>" (task-id t) (task-title t) (task-status t))))

(define statuses '(todo doing review done))
(define priorities '(low normal high urgent))
(define (status-title s) (case s [(todo) "To do"] [(doing) "Doing"] [(review) "Review"] [else "Done"]))
(define (status-color s) (case s [(todo) 'text-faint] [(doing) 'accent] [(review) 'yellow] [else 'green]))
(define (priority-color p) (case p [(low) 'text-faint] [(normal) 'cyan] [(high) 'orange] [else 'red]))

(define *tasks* '())
(define (file) (build-path (world-home) "tasks.rktd"))
(define loaded? #f)
(define (load!)
  (unless loaded?
    (set! loaded? #t)
    (define d (read-data-file (file) '()))
    (set! *tasks* (for/list ([t d] #:when (and (list? t) (= 8 (length t)))) (apply task t)))))
(define (data t)
  (list (task-id t) (task-title t) (task-status t) (task-priority t) (task-tags t) (task-notes t)
        (task-assignee t) (task-blocked-by t)))
(define pending #f)
(define (changed!)
  (for ([w (windows)] #:when (eq? (window-app w) 'tasks)) (invalidate! w))
  (unless pending
    (set! pending #t)
    (after 500 (lambda () (set! pending #f) (write-data-file (file) (map data *tasks*))))))

(define (find-task id) (load!) (if (task? id) id (findf (lambda (t) (equal? (task-id t) id)) *tasks*)))
(define (get id) (or (find-task id) (error 'tasks "no task ~a" id)))
(define (tasks-list . opts)
  (load!)
  (filter (lambda (t) (let loop ([o opts])
                        (or (null? o) (and (equal? (task-ref t (car o)) (cadr o)) (loop (cddr o))))))
          *tasks*))
(define (task-ref t k)
  (case k [(title) (task-title t)] [(status) (task-status t)] [(priority) (task-priority t)]
    [(tags) (task-tags t)] [(notes) (task-notes t)] [(assignee) (task-assignee t)]
    [(blocked-by) (task-blocked-by t)] [else (error 'tasks "no field ~a" k)]))

(define-opts (add-task! title . opts)
  (load!)
  (define id (add1 (apply max 0 (map task-id *tasks*))))
  (define t (task id title (opt opts 'status 'todo) (opt opts 'priority 'normal) (opt opts 'tags '())
                  (opt opts 'notes "") (opt opts 'assignee "") '()))
  (set! *tasks* (append *tasks* (list t)))
  (when (opt opts 'blocked-by) (set-task! id 'blocked-by (opt opts 'blocked-by)))
  (changed!)
  t)
(define (set-task! id . opts)
  (define t (get id))
  (let loop ([o opts])
    (unless (null? o)
      (define v (cadr o))
      (case (car o)
        [(title) (set-task-title! t v)]
        [(status) (unless (memq v statuses) (error 'set-task! "a status is one of ~a" statuses))
                  (set-task-status! t v)]
        [(priority) (unless (memq v priorities) (error 'set-task! "a priority is one of ~a" priorities))
                    (set-task-priority! t v)]
        [(tags) (set-task-tags! t v)]
        [(notes) (set-task-notes! t v)]
        [(assignee) (set-task-assignee! t v)]
        [(blocked-by)
         (for ([b v]) (when (reaches? b (task-id t))
                        (error 'set-task! "task ~a already waits for ~a" b (task-id t))))
         (set-task-blocked-by! t v)]
        [else (error 'set-task! "no field ~a" (car o))])
      (loop (cddr o))))
  (changed!)
  t)
(define (reaches? from to)
  (or (= from to)
      (let ([t (find-task from)])
        (and t (ormap (lambda (b) (reaches? b to)) (task-blocked-by t))))))
(define (move-task! id status) (set-task! id 'status status))
(define (delete-task! id)
  (define t (get id))
  (set! *tasks* (remq t *tasks*))
  (for ([o *tasks*]) (set-task-blocked-by! o (remove (task-id t) (task-blocked-by o))))
  (changed!)
  #t)
(define (task-blockers id) (filter values (map find-task (task-blocked-by (get id)))))
(define (task-blocks id)
  (define i (task-id (get id)))
  (filter (lambda (t) (member i (task-blocked-by t))) *tasks*))

;; ------------------------------------------------------------------- the window

(define (tasks-icon x y s flags)
  (ui-icon-grid (x y s)
    (for ([i 3] [c '(green accent orange)] [hh '(19 13 16)])
      (fill-box (+ 2 (* i 7)) 2.5 6 hh (icon-ink flags c) 1.8))))

(define-app (tasks) "Tasks" 'icon tasks-icon
  (load!)
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (apply open-window "Tasks" 'size '(860 . 520) 'min-size '(520 . 300)
    'view 'board 'search "" 'selected #f 'drag #f 'asking #f 'new ""
    'key (lambda (win key mods)
           (unless (or ((plist-ref handlers 'key) win key mods) (ui-focused ui))
             (case key
               [(#\n) (new-task! ui win)]
               [(#\/) (ui-focus! ui 'search)]
               [(#\v) (window-set! win 'view (if (eq? (window-ref win 'view) 'board) 'list 'board))]
               [(delete backspace) (when (window-ref win 'selected) (window-set! win 'asking #t))]
               [(escape) (window-set! win 'selected #f)])))
    'text (lambda (win s)
            ;; the letter that opened a field isn't text for it
            (if (window-ref win 'swallow)
                (hash-remove! (window-props win) 'swallow)
                ((plist-ref handlers 'text) win s)))
    'draw (lambda (win w h) (tasks-draw ui win w h))
    (plist-remove* handlers '(key text))))
(define (plist-remove* p ks)
  (cond [(null? p) '()]
        [(memq (car p) ks) (plist-remove* (cddr p) ks)]
        [else (list* (car p) (cadr p) (plist-remove* (cddr p) ks))]))

(define (new-task! ui win [status 'todo])
  (define t (add-task! "New task" 'status status))
  (window-set! win 'selected (task-id t))
  (window-set! win 'swallow #t)
  (after 100 (lambda () (hash-remove! (window-props win) 'swallow)))
  (ui-focus! ui 'title))

(define (shown win)
  (define s (window-ref win 'search))
  (filter (lambda (t) (or (string=? s "")
                          (string-contains-ci? (task-title t) s)
                          (ormap (lambda (g) (string-contains-ci? g s)) (task-tags t))
                          (string-contains-ci? (task-assignee t) s)))
          *tasks*))

(define (tasks-draw ui win w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'new 10 10 90 ch "New task" (lambda () (new-task! ui win)) 'primary 'tip "n")
  (ui-segmented ui 'view 110 10 130 ch '(("Board" . board) ("List" . list)) (window-ref win 'view)
                (lambda (v) (window-set! win 'view v)) 'tip "v")
  (ui-text-field ui 'search 250 10 (max 60 (min 260 (- w 260))) ch (window-ref win 'search)
                 (lambda (s) (window-set! win 'search s)) 'placeholder "Search  (/)")
  (define sel (and (window-ref win 'selected) (find-task (window-ref win 'selected))))
  (define pw (if sel (min 300 (* 0.42 w)) 0))
  (define y (+ ch 20))
  (if (eq? (window-ref win 'view) 'board)
      (board-draw ui win 0 y (- w pw) (- h y))
      (list-draw ui win 0 y (- w pw) (- h y)))
  (when sel (panel-draw ui win sel (- w pw) y pw (- h y)))
  (when (and sel (window-ref win 'asking))
    (ui-dialog ui 'ask "Delete this task?" (task-title sel)
               (list (list "Cancel" (lambda () (window-set! win 'asking #f)))
                     (list "Delete" (lambda ()
                                      (delete-task! (task-id sel))
                                      (window-set! win 'asking #f)
                                      (window-set! win 'selected #f)) 'danger))
               (lambda () (window-set! win 'asking #f))))
  (ui-end! ui w h))

(define (blocked? t) (ormap (lambda (b) (not (eq? (task-status b) 'done))) (task-blockers t)))

(define (board-draw ui win x y w h)
  (define cw (/ (- w 20) 4))
  (define drag (window-ref win 'drag))        ; (id x y) while a card is dragged
  (define cards (shown win))
  (define card-h (+ 26 (* 2 (font-line-height 'ui)) (font-line-height 'ui-small)))
  (define (column-at mx) (list-ref statuses (max 0 (min 3 (floor->int (/ (- mx x 10) cw))))))
  (for ([s statuses] [i (in-naturals)])
    (define cx (+ x 10 (* i cw)))
    (define mine (filter (lambda (t) (eq? (task-status t) s)) cards))
    (define target? (and drag (eq? s (column-at (cadr drag)))))
    (fill-box (+ cx 3) y (- cw 6) (- h 10) (if target? (mix 'bg-0 'accent 0.12) (mix 'bg-1 'bg-0 0.55)) 8)
    (fill-circle (+ cx 18) (+ y 18) 5 (status-color s))
    (draw-text (+ cx 30) (+ y 10) (status-title s) 'text 'ui-bold)
    (text-draw-right cx (+ y 11) (- cw 16) (number->string (length mine)) 'text-faint 'ui-small)
    (ui-region! ui (list 'column s) (+ cx 3) y (- cw 6) (- h 10)
                'open (lambda () (new-task! ui win s)) 'tip #f)
    (ui-scroll ui (list 'col s) (+ cx 3) (+ y 36) (- cw 6) (- h 50)
      (lambda (top)
        (for/fold ([cy top]) ([t mine])
          (unless (and drag (equal? (car drag) (task-id t)))
            (draw-card ui win t (+ cx 10) cy (- cw 20) card-h))
          (card-region ui win t (+ cx 10) cy (- cw 20) card-h column-at)
          (+ cy card-h 8)))))
  (when drag
    (define t (find-task (car drag)))
    (when t (with-opacity (0.9) (draw-card ui win t (- (cadr drag) (/ cw 2)) (- (caddr drag) 20) (- cw 20) card-h)))))

(define (draw-card ui win t x y w h)
  (define on? (equal? (window-ref win 'selected) (task-id t)))
  (ui-card ui x y w h)
  (when on? (stroke-box x y w h 'accent 2 8))
  (fill-box x (+ y 8) 3 (- h 16) (priority-color (task-priority t)) 1.5)
  (define lines (text-wrap (task-title t) (- w 24) 'ui))
  (for ([l (if (> (length lines) 2) (list (car lines) (text-fit (string-append (cadr lines) "…") (- w 24) 'ui)) lines)]
        [i (in-naturals)])
    (draw-text (+ x 12) (+ y 8 (* i (font-line-height 'ui))) l 'text 'ui))
  (define fy (+ y (- h 8 (font-line-height 'ui-small))))
  (define ex (draw-text (+ x 12) fy (format "~a" (task-id t)) 'text-faint 'ui-small))
  (define ex2 (if (blocked? t) (draw-text (+ ex 8) fy "blocked" 'red 'ui-small) ex))
  (define tags (string-join (task-tags t) " · "))
  (draw-text (+ ex2 8) fy (text-fit tags (max 0 (- (+ x w) ex2 20)) 'ui-small) 'text-dim 'ui-small))

(define (card-region ui win t x y w h column-at)
  (define id (task-id t))
  (ui-region! ui (list 'card id) x y w h 'cursor 'hand
    'down (lambda (mx my b c) (hash-set! (window-props win) 'from (cons mx my)) (window-set! win 'selected id))
    'drag (lambda (mx my)
            (define from (window-ref win 'from '(0 . 0)))
            (when (or (window-ref win 'drag) (> (+ (abs (- mx (car from))) (abs (- my (cdr from)))) 6))
              (window-set! win 'drag (list id mx my))))
    'up (lambda (mx my)
          (when (window-ref win 'drag)
            (window-set! win 'drag #f)
            (move-task! id (column-at mx))))
    'menu (lambda (mx my)
            (window-set! win 'selected id)
            (ui-open-menu! ui mx my
              (append (for/list ([s statuses])
                        (list (string-append "Move to " (status-title s)) (lambda () (move-task! id s))))
                      (list 'separator
                            (list "Delete" (lambda () (window-set! win 'asking #t)))))))))

(define (list-draw ui win x y w h)
  (define sort-by (window-ref win 'sort '(id . #f)))
  (define (key t) (case (car sort-by)
                    [(id) (task-id t)] [(title) (string-downcase (task-title t))]
                    [(status) (index-of statuses (task-status t))]
                    [(priority) (- (index-of priorities (task-priority t)))]
                    [else (task-assignee t)]))
  (define (less a b) (if (string? a) (string<? a b) (< a b)))
  (define rows (let ([l (sort (shown win) less #:key key)]) (if (cdr sort-by) (reverse l) l)))
  (ui-table ui 'list x y w h
            '((id "#" 44 right) (title "Title" 0) (status "Status" 90) (priority "Priority" 90) (assignee "Who" 90))
            rows (and (window-ref win 'selected) (find-task (window-ref win 'selected)))
            (lambda (t) (window-set! win 'selected (task-id t)))
            (lambda (t key cx cy cw ch flags)
              (case key
                [(id) (number->string (task-id t))]
                [(title) (if (blocked? t) (string-append "⊘ " (task-title t)) (task-title t))]
                [(status) (status-title (task-status t))]
                [(priority) (string-titlecase (symbol->string (task-priority t)))]
                [else (task-assignee t)]))
            'sort sort-by
            'on-sort (lambda (k) (window-set! win 'sort
                                              (cons k (and (eq? k (car sort-by)) (not (cdr sort-by))))))
            'on-open (lambda (t) (ui-focus! ui 'title))))

(define (panel-draw ui win t x y w h)
  (define id (task-id t))
  (define ch (ui-control-height))
  (fill-box x y w h (mix 'bg-1 'bg-0 0.4))
  (fill-box x y 1 h (alpha 'text 0.12))
  (define ix (+ x 14))
  (define iw (- w 28))
  (define (set k) (lambda (v) (set-task! id k v)))
  (draw-text ix (+ y 10) (format "Task ~a" id) 'text-faint 'ui-small)
  (ui-button ui 'close (- (+ x w) ch 10) (+ y 4) ch ch "×" (lambda () (window-set! win 'selected #f)) 'quiet)
  (ui-text-field ui 'title ix (+ y 34) iw ch (task-title t) (set 'title))
  (define fy
    (ui-form ui 'form ix (+ y 34 ch 12) iw
      (list
       (list "Status" ch (lambda (x y w) (ui-dropdown ui 'status x y w ch
                                           (map (lambda (s) (cons (status-title s) s)) statuses)
                                           (task-status t) (set 'status))))
       (list "Priority" ch (lambda (x y w) (ui-dropdown ui 'priority x y w ch
                                             (map (lambda (s) (cons (string-titlecase (symbol->string s)) s)) priorities)
                                             (task-priority t) (set 'priority))))
       (list "Who" ch (lambda (x y w) (ui-text-field ui 'who x y w ch (task-assignee t) (set 'assignee))))
       (list "Tags" ch (lambda (x y w)
                         (ui-text-field ui 'tags x y w ch
                           (hash-ref (window-props win) (list 'tags id) (string-join (task-tags t) " "))
                           (lambda (s)
                             (hash-set! (window-props win) (list 'tags id) s)
                             (set-task! id 'tags (string-split s)))
                           'placeholder "separated by spaces")))
       (list "Waits for" ch
             (lambda (x y w)
               (define names (map (lambda (b) (number->string (task-id b))) (task-blockers t)))
               (ui-dropdown ui 'wait x y w ch
                 (append (list (cons (if (null? names) "nothing" (string-join names ", ")) #f))
                         (for/list ([o *tasks*] #:unless (reaches? (task-id o) id))
                           (cons (string-append (if (member (task-id o) (task-blocked-by t)) "✓ " "   ")
                                                (text-fit (task-title o) 180 'ui))
                                 (task-id o))))
                 #f
                 (lambda (v)
                   (when v
                     (define b (task-blocked-by t))
                     (set-task! id 'blocked-by (if (member v b) (remove v b) (append b (list v))))))))))))
  (draw-text ix fy "Notes" 'text-dim 'ui)
  (define ny (+ fy 4 (font-line-height 'ui)))
  (define nh (max 40 (- (+ y h) ny ch 24)))
  (ui-text-area ui 'notes ix ny iw nh (task-notes t) (set 'notes))
  (ui-button ui 'delete ix (+ ny nh 10) 80 ch "Delete" (lambda () (window-set! win 'asking #t)) 'danger))
