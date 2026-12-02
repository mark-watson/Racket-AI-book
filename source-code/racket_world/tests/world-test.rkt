#lang racket/base
;; Drives a whole world with no screen: raco test tests

(require (except-in rackunit after) racket/class racket/file racket/list racket/string racket/draw
         "../core/base.rkt" "../core/theme.rkt" "../core/windows.rkt"
         "../core/world.rkt" "../core/apps.rkt" "../core/loader.rkt"
         "../core/env.rkt" "../kits/edit.rkt" "../kits/syntax.rkt"
         "../desktop-ui/actions.rkt" "../desktop-ui/menu.rkt"
         "../desktop-ui/launcher.rkt" "../desktop.rkt"
         "../desktop-ui/screen.rkt" (only-in racket/gui/base key-event%)
         racket/runtime-path)
(define-runtime-path examples-dir "../examples")

(define home (make-temporary-file "racket_world~a" 'directory))
(putenv "RACKET_WORLD_HOME" (path->string home))
(define ns (boot! #:saved-look? #f))
(set-screen-size! 1200 800)
(define (ev s) (parameterize ([current-namespace ns])
                 (begin0 (eval (read (open-input-string s))) (world-changed!))))
(define call
  (make-keyword-procedure
   (lambda (kws vals name . args)
     (keyword-apply (ev (symbol->string name)) kws vals args))))
(define (frame!) (pump 30) (set! last-frame (render-to-bitmap)))
(define last-frame #f)
(define (send! . evs) (apply inject! evs) (pump 40) (frame!))
(define (press! x y [b 'left] [clicks 1])
  (send! `(mouse-move ,x ,y) `(mouse-down ,x ,y ,b ,clicks) `(mouse-up ,x ,y ,b)))
(define (type! s) (for ([c s]) (inject! (list 'key-down c '()) (list 'text (string c)))) (frame!))
(define (key! k . mods) (send! (list 'key-down k mods)))
(define (close-all!) (for ([w (windows)]) (close-window! w)) (frame!))
(define (errors) (map (lambda (e) (condition->string (err-exn e))) (recent-errors)))
(define (until ok? [ms 4000])
  (define end (+ (now-ms) ms))
  (let loop () (cond [(ok?) #t] [(> (now-ms) end) #f] [else (pump 40) (loop)])))

(test-case "every app opens, draws and closes"
  (for ([a (apps)])
    (define w (app-launch! a))
    (check-pred window? w (format "~a" a))
    (frame!) (pump 60) (frame!)
    (check-false (window-error w) (format "~a crashed: ~a" a (and (window-error w) (condition->string (window-error w))))))
  (check-equal? (errors) '())
  (close-all!)
  (check-equal? (windows) '()))

(test-case "every style draws every app"
  (for ([a '(repl settings monitor tasks widgets)]) (app-launch! a))
  (for ([s (styles)])
    (set-style! s)
    (frame!)
    (tile-windows!) (frame!)
    (maximize-window! (car (windows))) (frame!)
    (restore-window! (car (windows)))
    (shade-window! (car (windows))) (frame!)
    (shade-window! (car (windows))))
  (check-equal? (errors) '())
  (set-style! 'mac)
  (close-all!))

(test-case "handlers, properties and events"
  (define w
    (ev "(open-window \"Counter\" #:size '(240 . 100) #:count 0
          #:draw (lambda (win w h) (void))
          #:mouse-down (lambda (win x y b c) (window-set! win 'count (+ 1 (window-ref win 'count))))
          'key (lambda (win k m) (when (eqv? k #\\0) (window-set! win 'count 0))))"))
  (frame!)
  (define-values (x y cw ch) (content-rect w))
  (check-equal? (list cw ch) '(240 100))
  (press! (+ x 10) (+ y 10))
  (press! (+ x 10) (+ y 10))
  (check-equal? (window-ref w 'count) 2)
  (key! #\0)
  (check-equal? (window-ref w 'count) 0)
  (check-equal? (find-window "counter") w)
  (close-all!))

(test-case "a window is dragged, resized, maximized, closed by its buttons"
  (define w (app-launch! 'clock))
  (move-window! w 200 150)
  (frame!)
  (send! '(mouse-move 320 160) '(mouse-down 320 160 left 1) '(mouse-move 360 190) '(mouse-up 360 190 left))
  (check-equal? (list (window-x w) (window-y w)) '(240 180))
  (define-values (r b) (values (+ 240 (window-w w)) (+ 180 (window-h w))))
  (define w0 (window-w w))
  (send! `(mouse-move ,(- r 5) ,(- b 5)) `(mouse-down ,(- r 5) ,(- b 5) left 1)
         `(mouse-move ,(+ r 35) ,(+ b 15)) `(mouse-up ,(+ r 35) ,(+ b 15) left))
  (check-equal? (window-w w) (+ w0 40))
  (press! 400 195 'left 2)
  (check-true (maximized? w))
  (restore-window! w)
  (frame!)
  (press! (+ (window-x w) 18) (+ (window-y w) 15))
  (check-false (window-open? w))
  (close-all!))

(test-case "a crash stays in its own window, and can be retried"
  (clear-errors!)
  (ev "(define broken? #t)")
  (define w (ev "(open-window \"Bad\" #:draw (lambda (win w h) (when broken? (car 5))))"))
  (frame!)
  (check-true (exn? (window-error w)))
  (check-equal? (length (recent-errors)) 1)
  (ev "(set! broken? #f)")
  (window-retry! w)
  (frame!)
  (check-false (window-error w))
  (clear-errors!)
  (close-all!))

(test-case "the REPL evaluates, prints, completes and stops"
  (define w (app-launch! 'repl))
  (define r (window-ref w 'repl))
  (frame!)
  (type! "(define zork (+ 40 2))")
  (key! 'return)
  (check-true (until (lambda () (with-handlers ([exn:fail? (lambda (e) #f)]) (eqv? 42 (ev "zork"))))))
  (type! "(begin (display \"hi\") (* zork 2))")
  (key! 'return)
  (check-true (until (lambda () (equal? 84 (with-handlers ([exn:fail? (lambda (e) #f)]) (ev "$"))))))
  ;; an incomplete form gets a new line instead
  (type! "(list 1")
  (key! 'return)
  (type! "2)")
  (key! 'return)
  (check-true (until (lambda () (equal? '(1 2) (ev "$")))))
  ;; completion by parts
  (type! "(tdcen")
  (key! 'tab)
  (key! #\c 'ctrl)
  (type! "(car '())")
  (key! 'return)
  (check-true (until (lambda () (with-handlers ([exn:fail? (lambda (e) #f)]) (exn? (ev "$error"))))))
  ;; the world goes on while a loop runs, and Ctrl+C stops it
  (type! "(let loop () (loop))")
  (key! 'return)
  (check-true (until (lambda () (= 1 (length (procs))))))
  (frame!)
  (key! #\c 'ctrl)
  (check-true (until (lambda () (null? (procs)))))
  (frame!)
  (check-equal? (errors) '())
  (close-all!))

(test-case "redefining a name at / changes the desktop"
  (ev "(define drawn 0)")
  (ev "(define (draw-wallpaper w h) (set! drawn (+ drawn 1)) (fill-box 0 0 w h #xff0000))")
  (frame!)
  (define bm last-frame)
  (check-true (> (ev "drawn") 0))
  (define c (make-object color%))
  (send (new bitmap-dc% [bitmap bm]) get-pixel 600 500 c)
  (check-equal? (list (send c red) (send c green)) '(255 0))
  (ev "(define draw-wallpaper draw-wallpaper*)")
  (frame!))

(test-case "the theme's layers"
  (define a0 (theme 'accent))
  (set-theme! 'accent #xff9e64)
  (check-equal? (theme 'accent) #xff9e64)
  (check-equal? (car (theme-source 'accent)) 'changes)
  (set-style! 'spine)
  (check-equal? (theme 'accent) a0)
  (override! 'accent #x112233)
  (set-style! 'mac)
  (check-equal? (theme 'accent) #x112233)
  (override! 'accent)
  (check-equal? (theme 'accent) #xff9e64)
  (reset-style! 'accent)
  (check-equal? (theme 'accent) a0)
  (set-theme! 'palette 'nord)
  (check-equal? (theme 'accent) #x88c0d0)
  (reset-style!)
  (define d (theme-data))
  (theme-data-load! d)
  (theme-data-load! '(garbage))
  (theme-data-load! 'garbage)
  (check-equal? (current-style) 'mac)
  (check-exn #rx"computed from itself"
             (lambda () (override! 'loop (theme-rule (theme 'loop))) (theme 'loop)))
  (override! 'loop))

(test-case "the launcher lists, filters and opens"
  (frame!)
  (key! 'f1)
  (check-true (launcher-open?))
  (type! "cloc")
  (key! 'return)
  (check-false (menu-open?))
  (check-pred window? (find-window 'clock))
  (key! 'f1) (key! 'escape)
  (check-false (menu-open?))
  (close-all!))

;; ----------------------------------------------------------- files dropped in

(define apps-dir (build-path home "apps"))
(define (drop! name text)
  (call-with-output-file (build-path apps-dir name) #:exists 'truncate
    (lambda (o) (write-string text o)))
  (scan-user-files!))

(test-case "the example apps load from the apps folder and run"
  (for ([f (directory-list examples-dir #:build? #t)]
        #:unless (regexp-match? #rx"compiled" (path->string f)))
    (define-values (d n x) (split-path f))
    (define dir (if (equal? (path->string n) "dusk.rkt") "palettes" "apps"))
    (copy-file f (build-path home dir n)))
  (scan-user-files!)
  (check-equal? (errors) '())
  (for ([a '(counter stopwatch notepad sine-plot)])
    (check-not-false (memq a (apps)) (format "~a" a))
    (define w (app-launch! a))
    (frame!)
    (check-false (window-error w) (format "~a: ~a" a (window-error w))))
  (check-not-false (memq 'dusk (palettes)))
  (check-equal? (ev "(stopwatch-text 12345)") "12.3 s")
  (check-equal? (errors) '())
  (close-all!))

(test-case "an app dropped in, changed and removed while the world runs"
  (define (app v) (format "#lang racket_world\n(define label ~s)\n(define-app (dropped) \"Dropped ~a\" (open-window label))\n" v v))
  (drop! "dropped.rkt" (app "one"))
  (check-equal? (app-title 'dropped) "Dropped one")
  (check-equal? (window-title (app-launch! 'dropped)) "one")
  (check-equal? (window-title (ev "(dropped)")) "one")
  (drop! "dropped.rkt" (app "version two"))
  (check-equal? (app-title 'dropped) "Dropped version two")
  (check-equal? (window-title (app-launch! 'dropped)) "version two")
  (check-equal? (window-title (ev "(dropped)")) "version two")
  (delete-file (build-path apps-dir "dropped.rkt"))
  (scan-user-files!)
  (check-false (memq 'dropped (apps)))
  (close-all!))

(test-case "a file that doesn't load is reported, and loads once mended"
  (clear-errors!)
  (drop! "bad.rkt" "#lang racket_world\n(define-app (bad) \"Bad\" (open-window")
  (check-equal? (length (recent-errors)) 1)
  (check-false (memq 'bad (apps)))
  (scan-user-files!)
  (check-equal? (length (recent-errors)) 1)
  (drop! "bad.rkt" "#lang racket_world\n(define-app (bad) \"Bad\" (open-window \"ok\"))")
  (check-not-false (memq 'bad (apps)))
  (clear-errors!)
  (check-true (> (reload!) 3))
  (check-equal? (errors) '()))

(test-case "another #lang that requires racket_world"
  (drop! "other.rkt" "#lang racket/base\n(require racket_world)\n(define-app (other) \"Other\" 'icon void (open-window \"Other\" 'size '(99 . 99)))")
  (check-equal? (errors) '())
  (define w (app-launch! 'other))
  (define-values (x y cw ch) (content-rect w))
  (check-equal? ch 99)
  (close-all!))

;; ------------------------------------------------------------------- the rest

(test-case "environments"
  (define p (env-make! 'private "/lab"))
  (env-eval p '(define only-here 1))
  (check-equal? (env-own-names p) '(only-here))
  (check-equal? (env-eval p '(windows)) (list (windows)))
  (check-exn exn:fail? (lambda () (ev "only-here")))
  (check-equal? (env-eval (env-make! 'pure "/pure") '(length '(1 2))) '(2))
  (check-exn exn:fail? (lambda () (env-eval (env-find "/pure") '(windows))))
  (define w (env-make! 'world "/w"))
  (check-equal? (env-eval w '(procedure? clock)) '(#t))
  (define s (env-make! 'sandbox "/s"))
  (check-equal? (env-eval s '(+ 1 2)) '(3))
  (check-exn exn:fail? (lambda () (env-eval s '(open-input-file "/etc/passwd"))))
  (for ([e (cdr (envs))]) (env-drop! e))
  (check-equal? (length (envs)) 1))

(test-case "tasks"
  (define t (call 'add-task! "One" 'priority 'high))
  (define id (call 'task-id t))
  (define t2 (call 'add-task! "Two" #:blocked-by (list id)))
  (check-equal? (call 'task-blockers (call 'task-id t2)) (list t))
  (check-exn #rx"already waits" (lambda () (call 'set-task! id 'blocked-by (list (call 'task-id t2)))))
  (call 'move-task! id 'done)
  (check-equal? (call 'tasks-list 'status 'done) (list t))
  (pump 700)
  (check-equal? (length (file->value (build-path home "tasks.rktd"))) 2)
  (call 'delete-task! id)
  (check-equal? (call 'task-blocked-by t2) '()))

(test-case "editing"
  (define e (edit-of "hello world"))
  (check-equal? (edit-text (edit-key e 'backspace '())) "hello worl")
  (check-equal? (edit-text (edit-key e 'backspace '(alt))) "hello ")
  (check-equal? (edit-selected (edit-key e 'home '(shift))) "hello world")
  (check-equal? (edit-caret (edit-key (edit "ab\ncd" 4 4) 'up '() #:multiline? #t)) 1)
  (check-equal? (edit-text (edit-insert (edit-select-all e) "x")) "x"))

(test-case "Racket's text"
  (check-true (complete-forms? "(a b)"))
  (check-false (complete-forms? "(a (b)"))
  (check-true (complete-forms? "(a))"))
  (check-equal? (matching-paren "(a (b))" 7) '(6 . 0))
  (check-equal? (indent-at "(define (f x)" 13) 2)
  (check-equal? (indent-at "(foo bar" 8) 5)
  (check-equal? (take (completions '(text-draw-centered text-width car) "tdc") 1) '("text-draw-centered")))

(test-case "processes and timers"
  (define p (spawn "busy" (lambda () (let loop () (loop)))))
  (check-not-false (memq p (procs)))
  (kill! p)
  (check-false (memq p (procs)))
  (define hit #f)
  (after 20 (lambda () (set! hit #t)))
  (check-true (until (lambda () hit))))

(test-case "a key-event% becomes the world's events"
  (define (ke code #:ctrl [c #f] #:shift [s #f] #:meta [m #f] #:alt [a #f])
    (key->events (new key-event% [key-code code] [control-down c] [shift-down s]
                      [meta-down m] [alt-down a])))
  (check-equal? (ke #\a) '((key-down #\a ()) (text "a")))
  (check-equal? (ke #\A #:shift #t) '((key-down #\a (shift)) (text "A")))
  (check-equal? (ke #\space) '((key-down #\space ()) (text " ")))
  (check-equal? (ke #\c #:ctrl #t) '((key-down #\c (ctrl))))
  (check-equal? (ke #\u3 #:ctrl #t) '((key-down #\c (ctrl))))
  (check-equal? (ke #\R #:ctrl #t #:shift #t) '((key-down #\r (ctrl shift))))
  (check-equal? (ke #\tab #:ctrl #t) '((key-down tab (ctrl))))
  (check-equal? (ke #\return) '((key-down return ())))
  (check-equal? (ke #\backspace) '((key-down backspace ())))
  (check-equal? (ke 'f1) '((key-down f1 ())))
  (check-equal? (ke 'release) '())
  (check-equal? (ke 'shift) '()))

(test-case "the widgets: typing, sliding, choosing, undoing"
  (define w (ev "(let ([ui (make-ui)])
     (apply open-window \"W\" #:size '(300 . 200) #:pos '(100 . 100) #:name \"\" #:v 0 #:on 'no
       #:draw (lambda (win w h)
         (ui-begin! ui)
         (ui-text-field ui 'name 10 10 200 28 (window-ref win 'name) (lambda (s) (window-set! win 'name s)))
         (ui-slider ui 'v 10 50 200 (window-ref win 'v) 0 100 (lambda (v) (window-set! win 'v v)))
         (ui-checkbox ui 'on 10 90 100 28 \"On\" (eq? 'yes (window-ref win 'on)) (lambda (v) (window-set! win 'on (if v 'yes 'no))))
         (ui-dropdown ui 'd 10 130 120 28 '((\"One\" . 1) (\"Two\" . 2)) (window-ref win 'd) (lambda (v) (window-set! win 'd v)))
         (ui-end! ui w h))
       (ui-handlers ui)))"))
  (frame!)
  (define-values (x y cw ch) (content-rect w))
  (press! (+ x 50) (+ y 24))
  (type! "Ada")
  (check-equal? (window-ref w 'name) "Ada")
  (key! 'backspace)
  (check-equal? (window-ref w 'name) "Ad")
  (key! #\z 'ctrl)
  (check-equal? (window-ref w 'name) "Ada")
  (press! (+ x 209) (+ y 60))
  (check-equal? (window-ref w 'v) 100)
  (press! (+ x 18) (+ y 104))
  (check-equal? (window-ref w 'on) 'yes)
  (press! (+ x 50) (+ y 144))
  (check-equal? (errors) '())
  (check-true (menu-open?))
  (key! 'down) (key! 'down)
  (key! 'return)
  (check-equal? (window-ref w 'd) 2)
  (check-equal? (errors) '())
  (close-all!))

(test-case "mark-info parses HTML and renders cleanly"
  (define sample-html
    "<!DOCTYPE html><html><head>
      <title>Mark Watson: Systems Thinker &amp; Generalist AI Expert</title>
      <meta name=\"description\" content=\"Systems thinker and AI author with 20+ books and 55 US patents.\">
      <script type=\"application/ld+json\">
        {\"name\": \"Mark Watson\", \"jobTitle\": \"Systems Thinker & Generalist AI Expert\",
         \"sameAs\": [\"https://github.com/mark-watson\", \"https://leanpub.com/u/markwatson\"]}
      </script>
     </head><body>
      <span class=\"stat-number\">40+</span><span class=\"stat-label\">Years in AI</span>
      <span class=\"stat-number\">55</span><span class=\"stat-label\">US Patents</span>
      <section id=\"systems\"><h2>Systems Thinking</h2><h3>Neuro-Symbolic</h3><p>Bridging LLMs and knowledge graphs.</p></section>
     </body></html>")
  (define info (call 'parse-mark-info sample-html))
  (check-equal? (hash-ref info 'title) "Mark Watson")
  (check-equal? (hash-ref info 'stats) '(("40+" . "Years in AI") ("55" . "US Patents")))
  (check-equal? (length (hash-ref info 'sections)) 1)
  (check-true (string-contains? (call 'mark-info->text info) "Systems Thinking"))
  (define w (app-launch! 'mark-info))
  (window-set! w 'loading? #f)
  (window-set! w 'info info)
  (frame!)
  (check-false (window-error w))
  (check-equal? (errors) '())
  (close-all!))

(test-case "flagstaff parses RSS items and renders cleanly"
  (define sample-rss
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
     <rss version=\"2.0\"><channel><title>Flagstaff Local</title>
       <item>
         <title>Snowfall &amp; Trail Conditions on San Francisco Peaks</title>
         <link>https://azdailysun.com/story-1</link>
         <pubDate>Tue, 02 Dec 2026 12:00:00 -0700</pubDate>
         <description><![CDATA[<p>Fresh powder arrived overnight in <b>Flagstaff</b>.</p>]]></description>
       </item>
       <item>
         <title>NAU Hosts Local Science Fair</title>
         <link>https://azdailysun.com/story-2</link>
         <pubDate>Tue, 02 Dec 2026 09:30:00 -0700</pubDate>
         <description>Students from across Coconino County presented projects.</description>
       </item>
     </channel></rss>")
  (define items (call 'parse-rss-items sample-rss "Daily Sun" 'daily-sun))
  (check-equal? (length items) 2)
  (check-equal? (call 'news-item-title (car items)) "Snowfall & Trail Conditions on San Francisco Peaks")
  (check-equal? (call 'news-item-summary (car items)) "Fresh powder arrived overnight in Flagstaff.")
  (define w (app-launch! 'flagstaff))
  (window-set! w 'loading? #f)
  (window-set! w 'items items)
  (window-set! w 'selected (call 'news-item-id (car items)))
  (frame!)
  (check-false (window-error w))
  (check-equal? (errors) '())
  (close-all!))

(delete-directory/files home)
