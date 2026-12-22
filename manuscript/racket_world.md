# Racket World: A live Lisp desktop, ported from Schevana

## Credit to the authors of Schevana

Before anything else, I want to thank the people whose work makes this chapter possible. **Racket World is a simple port to Racket of [Schevana](https://github.com/paveluv/Schevana), a desktop written in Chez Scheme.** Its authors are:

- **Pavel Uvarov** ([paveluv](https://github.com/paveluv)) wrote Schevana. The idea, the design, the API, the palettes, the styles, the model for the widget kit, and the apps are Pavel's.
- **Eduardo Cavazos** ([dharmatech](https://github.com/dharmatech)) contributed to Schevana. Its Boids and Springies demos come from Eduardo's earlier programs, [Boids in Niva](https://github.com/dharmatech/boids-niva) and Springies in [Agave](https://github.com/dharmatech/agave). Behind those are Craig Reynolds' flocking model (1987) and Douglas DeCarlo's XSpringies.

The good ideas in this chapter are theirs. Some of the Racket code (styles, palettes, the clock, and icons) translates theirs directly. The rest follows their design, rewritten for Racket. Any bugs belong to the port.

Schevana does much more than this port. It compiles shaders written in Scheme for the GPU, uses SDL3 for windows and input, and calls SDL3, FreeType, and fontconfig through Chez Scheme's foreign function interface. Racket World uses Racket's own GUI and drawing libraries and leaves a good deal out. If you like what you see here, please try [Schevana](https://github.com/paveluv/Schevana), read its source, and star the project. Schevana builds on the work of others too, and lists them in [its credits](https://github.com/paveluv/Schevana/blob/HEAD/CREDITS.md).

Schevana is MIT licensed, copyright (c) 2026 Pavel Uvarov. The port uses the same license. I wrote the port with Claude Code. The files **LICENSE** and **CREDITS.md** in the example directory hold the full notices. Please keep them with any copy you make.

## Why a live desktop?

Most programs separate the time you write code from the time you run it. You edit a file, stop the program, start it again, and bring it back to the state you were testing.

The Lisp Machines worked another way. The window system, the editor, and the tools were Lisp code in one running system. You could inspect any of it and change it while it ran. Schevana brings that style to a modern computer: its desktop lives inside one window, and you change the desktop from a REPL that runs inside it. Racket World does the same in Racket.

Four ideas make this work:

1. **Late binding.** The desktop looks up a name each time it needs it, so a new definition takes effect at once.
2. **Live loading.** The desktop watches folders. It loads a file you save and drops the app when you delete the file.
3. **Error containment.** You will break things in a system you change as it runs. A broken window must not stop the others.
4. **Environments.** Sometimes you want to try code apart from the world, so a REPL can have its own namespace.

These ideas also matter for AI work. A program that hosts code written by a coding agent needs fast feedback, a record of errors, and a way to limit what a bad definition can break. Note that Racket World does not sandbox its apps. They run with your permissions, so read generated code before you load it.

![Racket World with a REPL, Clock, Boids, and Widgets](images/racket_world.png)

## Project structure

The code for this chapter is in the directory **Racket-AI-book/source-code/racket_world**. It has about 8,200 lines of Racket plus the tests, so this chapter shows the parts that carry the four ideas and gives complete listings for the small apps.

| Folder | What it holds |
| --- | --- |
| `core/` | theme, drawing, windows and events, environments, the loader |
| `kits/` | widgets, text editing, pixmaps and paints |
| `looks/` | 11 styles, 18 palettes, 5 wallpapers |
| `desktop-ui/` | the native window, bars, menus, toasts, keys |
| `apps/` | REPL, Clock, Settings, Monitor, Tasks, Environments, Reminders, Calendar, Mail |
| `MCP/` | iMCP stdio JSON-RPC client, macOS data adapters, CLI |
| `demo/` | Life, Boids, Sketch, Springies, Rings, Widgets |
| `lang/` | the `#lang racket_world` language |
| `examples/` | four small apps and a palette |

The project needs only the full Racket distribution.

## A first app

One file is one app. Here is the complete file **examples/counter.rkt**. A click adds one to the count, and the 0 key resets it:

```racket
#lang racket_world
;; The smallest app. Copy it to ~/racket_world.d/apps/ while the desktop runs:
;; it is in the launcher within a second.

(define-app (counter) "Counter"
  (open-window "Counter" #:size '(240 . 100)
    #:count 0
    #:draw (lambda (win w h)
             (text-draw-centered 0 0 w h
                                 (number->string (window-ref win 'count 0))
                                 'accent 'big))
    #:mouse-down (lambda (win x y button clicks)
                   (window-set! win 'count (add1 (window-ref win 'count 0))))
    #:key (lambda (win key mods)
            (when (eqv? key #\0) (window-set! win 'count 0)))))
```

The form `define-app` defines a procedure named `counter` and lists it in the launcher. The procedure opens one window. Each handler is a keyword argument that takes a procedure, and the desktop calls the handler when its event occurs.

Any option that is not a handler or a placement option is a property of the window. Here `#:count 0` makes a property, `window-ref` reads it, and `window-set!` changes it and asks for a redraw. The `#:draw` handler is the only place to draw. The color `'accent` is a theme key, so the number changes color when the theme changes.

Copy the file into **~/racket_world.d/apps/** while the desktop runs, and within about a second the launcher lists it.

### Options in two spellings

Schevana passes options as quoted symbols: `'size '(240 . 100)`. Racket programmers expect keywords: `#:size '(240 . 100)`. The port accepts both, so you can move Schevana examples over with few changes. This macro from **core/base.rkt** does the work:

```racket
;; (define-opts (name pos ... . opts) body ...)
;; A procedure whose options may be given as symbols, Schevana's way
;; ('size '(300 . 200)), or as Racket keywords (#:size '(300 . 200)).
;; A keyword given #f is the same as leaving the option out.
(define-syntax (define-opts stx)
  (syntax-case stx ()
    [(_ (name . formals) body ...)
     #'(define name
         (let ([proc (let ([name (lambda formals body ...)]) name)])
           (procedure-rename
            (make-keyword-procedure
             (lambda (kws vals . args)
               (apply proc
                      (append args
                              (keywords->plist*  kws vals))))
             proc)
            'name)))]))

;; (a #t is a flag alone, a #f is dropped)
(define (keywords->plist* kws vals)
  (append*
   (for/list ([k (in-list kws)] [v (in-list vals)] #:when v)
     (define s (string->symbol (keyword->string k)))
     (if (eq? v #t) (list s #t) (list s v)))))
```

The procedure **make-keyword-procedure** wraps a procedure that takes a property list. The wrapper turns keywords into symbol and value pairs and appends them to the other arguments.

### An app that the REPL can change

A file with no `#lang` line holds plain forms. The desktop evaluates them in the world's own namespace, which Racket World calls "/". Here is the complete file **examples/stopwatch.rkt**:

```racket
;; An app of plain forms, with no #lang: what it defines belongs to the world,
;; so redefining stopwatch-text at a REPL changes the open window at once.

(define (stopwatch-text ms)
  (define tenths (quotient (exact-round ms) 100))
  (format "~a.~a s" (quotient tenths 10) (remainder tenths 10)))

(define (stopwatch-icon x y s flags)
  (ui-icon-grid (x y s)
    (fill-box 10 1.5 4 3 (icon-ink flags 'accent) 1)
    (stroke-circle 12 13.5 8.5 (icon-ink flags 'accent) 2)
    (draw-line 12 13.5 15.5 9.5 (icon-ink flags 'text) 2)))

(define-app (stopwatch) "Stopwatch" #:icon stopwatch-icon
  (define start (now-ms))
  (define stopped #f)
  (open-window "Stopwatch" #:size '(240 . 100)
    #:open window-frame-soon!
    #:frame (lambda (win t)
              (unless stopped
                (invalidate! win)
                (window-frame-soon! win)))
    #:mouse-down (lambda (win x y button clicks)
                   (if stopped
                       (begin (set! start (now-ms)) (set! stopped #f) (window-frame-soon! win))
                       (set! stopped (- (now-ms) start)))
                   (invalidate! win))
    #:draw (lambda (win w h)
             (text-draw-centered 0 0 w h (stopwatch-text (or stopped (- (now-ms) start)))
                                 (if stopped 'green 'text) 'big))))
```

The app opens a window that redraws each frame until you click it. The draw handler calls `stopwatch-text`, a name in "/". If you redefine `stopwatch-text` at the REPL, the open window shows the new format on its next frame. A module app does not offer this, because a module's names are its own. Use a module to protect names and plain forms to expose them.

## Idea 1: Late binding

The wallpaper, the bars, the menus, and the toasts are parts of the desktop that a user may redefine. The macro `define-part` in **core/theme.rkt** makes each one:

```racket
(define-syntax-rule (define-part (name name* arg ...) body ...)
  (begin
    (define (name* arg ...) body ...)
    (define (name arg ...)
      (define w (world-value 'name))
      (if (and (procedure? w) (not (eq? w name)))
          (w arg ...)
          ((theme-part 'name) arg ...)))
    (theme-default! 'name name*)))
```

A part has two names. For the wallpaper, `draw-wallpaper*` is the built-in version, and `draw-wallpaper` is the name the desktop calls. Each call checks "/" for a procedure with that name. If you defined one, the call runs yours. If not, the call runs the one the theme names, which is the built-in version by default. To undo a change, evaluate `(define draw-wallpaper draw-wallpaper*)`.

A lookup by name costs more than a direct call, and the desktop makes many each frame. The file **core/world.rkt** caches the values, and `world-changed!` clears the cache after each evaluation in "/":

```racket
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
```

### Theme layers

Late binding covers looks as well as code. A theme setting, such as `'accent`, comes from the first layer that has it. This is the lookup from **core/theme.rkt**:

```racket
;; Returns (values value layer) before any rule is run.
(define (lookup style key)
  (define-syntax-rule (try e layer next)
    (let ([v e]) (if (eq? v absent) next (values v layer))))
  (try (plist-ref *overrides* key absent) 'overrides
   (try (plist-ref (style-changes style) key absent) 'changes
    (try (style-lookup style key) 'style
     (try (if (eq? key 'palette)
              absent
              (plist-ref (palette-colors (theme-in style 'palette)) key absent))
          'palette
      (try (hash-ref *defaults* key absent) 'built-in
       (values absent #f)))))))
```

The local macro `try` uses the first value found and otherwise goes on to the next layer. The layers, in order, are your overrides for every style, your changes to this style, the style and its parents, the palette, and the built-in defaults. A setting may also be a rule: a delayed expression that reads other settings. The theme computes a rule when code first reads it, and reports an error if a rule depends on itself.

## Idea 2: Live loading

The file **core/loader.rkt** watches the folders. For each file that loads, it keeps a stamp made from the modification time and the file size. A timer calls this procedure about once a second:

```racket
;; Loads what is new or changed, unloads what is gone.
(define (scan-user-files!)
  (define files (map simple-form-path (all-files)))
  (for ([p (in-list (hash-keys *loaded*))] #:unless (member p files))
    (unload! p)
    (tell 'removed p))
  (for ([p (in-list files)])
    (define l (hash-ref *loaded* p #f))
    (define s (stamp-of p))
    (when (and s (or (not l) (not (equal? s (loaded-stamp l)))))
      (define ok? (load-app-file! p))
      (tell (cond [(not ok?) 'failed] [l 'changed] [else 'added]) p)
      (invalidate-all!))))
```

The first loop unloads apps whose files are gone. The second loads files that are new or that have a changed stamp. Comparing stamps once a second is a simple method that works on every platform.

Loading a Racket module a second time takes some care:

```racket
(define (load-module! path)
  (define name (make-resolved-module-path path))
  (define stx
    (parameterize ([read-accept-reader #t] [read-accept-lang #t]
                   [read-accept-compiled #f] [current-load-relative-directory (path-only path)])
      (call-with-input-file path
        (lambda (in)
          (port-count-lines! in)
          (with-module-reading-parameterization
            (lambda () (check-module-form (read-syntax path in)
                                          (object-name-of path) path)))))))
  (parameterize ([current-module-declare-name name]
                 [current-load-relative-directory (path-only path)]
                 ;; so that it can be declared again when the file changes
                 [compile-enforce-module-constants #f])
    (eval stx))
  (dynamic-require path #f)
  ;; what it provides is the world's too
  (namespace-require path))
```

The loader reads the source and evaluates the module form itself. Setting **compile-enforce-module-constants** to `#f` lets the loader declare the module again when the file changes. The last line requires the module into "/", so a REPL can call what the app provides.

The procedure `load-app-file!` records the result:

```racket
;; Loads one file, remembering what it registers. Returns #t if it loaded.
(define (load-app-file! path0)
  (define path (simple-form-path path0))
  (define before-looks (list (styles) (palettes) (wallpapers)))
  (define err
    (with-handlers ([exn:break? (lambda (e) (raise e))]
                    [void (lambda (e) e)])
      (parameterize ([current-namespace (world-namespace)]
                     [current-app-source path])
        (if (module-file? path) (load-module! path) (load-forms! path)))
      #f))
  (world-changed!)
  (define now-apps (filter (lambda (a) (equal? (app-source a) path)) (apps)))
  (define old (hash-ref *loaded* path #f))
  (define new-looks
    (append (for/list ([n (remove* (car before-looks) (styles))]) (cons 'style n))
            (for/list ([n (remove* (cadr before-looks) (palettes))]) (cons 'palette n))
            (for/list ([n (remove* (caddr before-looks) (wallpapers))]) (cons 'wallpaper n))))
  (hash-set! *loaded* path
             (loaded path (stamp-of path) err now-apps
                     (remove-duplicates (append new-looks (if old (loaded-looks old) '())))))
  (when err
    (report-error! (path->string (file-name-from-path path)) err))
  (not err))
```

It catches all errors except a break, which is how a user interrupts the program. A file that fails to load keeps its stamp, so the desktop reports the error once and tries again when you save the file.

## Idea 3: Error containment

Every window handler except `draw` runs through this procedure in **core/windows.rkt**:

```racket
;; Calls one of win's handlers, if it has it; #t if it did. An error crashes
;; only this window.
(define (call-handler win key . args)
  (define h (hash-ref (window-handlers win) key #f))
  (cond
    [(and h (or (not (window-error win)) (eq? key 'close)))
     (define t0 (now-ms))
     (with-handlers ([not-break? (lambda (e) (crash! win key e))])
       (parameterize ([current-window win] [current-app (window-app win)])
         (with-style (window-style win)
           (lambda () (apply h win args)))))
     (set-window-cost! win (+ (window-cost win) (- (now-ms) t0)))
     #t]
    [else #f]))

(define (crash! win key e)
  (report-error! (format "~a's ~a" (window-title win) key) e)
  (set-window-error! win e)
  (invalidate! win))

(define (window-retry! win)
  (set-window-error! win #f)
  (when (hash-ref (window-handlers win) 'frame #f) (window-frame-soon! win))
  (invalidate! win))
```

If a handler raises an error, `crash!` records it and marks that window. The window then shows a page with the error in place of its content, and the rest of the desktop goes on. Drawing code uses the same method. Once you fix the problem, `window-retry!` clears the error.

Error handling alone cannot stop an endless loop. All window handlers run in one event thread, so a loop in a handler freezes the desktop, and you must press Ctrl+C in the terminal to quit. For long work, use `spawn`, from **core/world.rkt**:

```racket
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
```

Each process has its own thread and its own **custodian**, the Racket object that manages threads, ports, and similar resources. The procedure `kill!` shuts down the custodian, which frees them all. The new thread waits on a semaphore so that it cannot finish before `spawn` has stored the `proc` structure.

## Idea 4: Environments

A REPL can work in "/" or in an environment of its own. The file **core/env.rkt** makes four kinds:

| REPL | What a `define` does |
| --- | --- |
| `(repl)` | changes the running world |
| `(repl 'private)` | stays in an environment that only reads the world |
| `(repl 'world)` | stays in an environment with all the world's names |
| `(repl 'pure)` | plain Racket |
| `(repl 'sandbox)` | `racket/sandbox`: no files or network |
| `(repl "core/windows.rkt")` | works inside one of the world's modules |

The first five rows are the world itself and the four kinds. The last row is an environment inside a module. Start the desktop with `./desktop --hacker` to redefine names there.

This procedure makes the four kinds:

```racket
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
```

Racket's namespaces do most of the work. A `pure` environment starts empty and requires **racket**. The `private` and `world` kinds share the module instances of the running world, and the `case` expression decides which names to add. The `sandbox` kind uses **racket/sandbox**, with a memory limit of 128 MB, and limits each evaluation to 30 seconds and 64 MB.

Only the `sandbox` kind guards against hostile code. The `private` kind keeps your definitions apart, but code there can still use files and the network.

## A widget app

The widget kit in **kits/ui.rkt** follows Schevana's immediate-mode model. The draw handler calls one procedure for each widget, where the widget goes, between `ui-begin!` and `ui-end!`. The kit draws the widget, notes where you can press it, and the app keeps only its own data.

This is the tip calculator from the project's README. Save it as **~/racket_world.d/apps/tip.rkt**:

```racket
#lang racket_world

(define-app (tip) "Tip"
  (define ui (make-ui))
  (define bill "42.00")
  (define percent 18)
  (define (money x) (string-append "$" (~r x #:precision '(= 2))))
  (define (draw win w h)
    (define ch (ui-control-height))
    (define amount (or (string->number bill) 0))
    (define extra (if (real? amount) (* amount percent 1/100) 0))
    (ui-begin! ui)
    (define y
      (ui-form ui 'form 20 20 (- w 40)
        (list
         (list "Bill" ch
               (lambda (x y w)
                 (ui-text-field ui 'bill x y w ch bill
                                (lambda (s) (set! bill s) (invalidate! win)))))
         (list "Percent" (ui-slider-height)
               (lambda (x y w)
                 (ui-slider ui 'percent x y w percent 0 30
                            (lambda (v) (set! percent v) (invalidate! win))))))))
    (draw-text 20 y (format "~a% is ~a" percent (money extra)) 'accent 'heading)
    (ui-button ui 'copy 20 (+ y 34) 90 ch "Copy"
               (lambda ()
                 (clipboard-put! (money extra))
                 (notify "Copied" 'green)))
    (ui-end! ui w h))
  (apply open-window "Tip" #:size '(300 . 180)
    #:draw draw
    (ui-handlers ui)))
```

The three variables `ui`, `bill`, and `percent` hold all of the app's state. There is no event code for the slider. Its callback sets `percent` and asks for a redraw, and the next draw shows the new tip. The call to `ui-handlers` supplies the mouse and key handlers for the kit.

## Connecting to macOS over MCP

A desktop needs real data to be useful. Reminders, calendar events, and email already live on macOS, managed by system databases and privacy permissions. Writing native Objective-C or Swift bindings for each Apple framework inside Racket would take thousands of lines of foreign-function code and break across OS updates.

The **Model Context Protocol (MCP)** solves this problem with a small, language-neutral boundary. An MCP server runs as a child process and speaks **JSON-RPC 2.0** over standard input and standard output, one JSON object per line. Any client that can spawn a process and parse JSON can discover the server's tools and call them.

On macOS, [iMCP](https://github.com/mattt/iMCP) exposes Reminders, Calendar, Mail, Contacts, Weather, and other local services as MCP tools. By adding an 84-line MCP client to Racket World, we can build live desktop apps that read and update real macOS data while keeping the same immediate-mode UI and error containment:

1. **Never block the UI event thread.** Racket World runs all window drawing and input handlers on one eventspace thread. Spawning a subprocess and waiting for iMCP takes tens or hundreds of milliseconds. Calling MCP inside a `#:draw` handler would freeze the entire desktop. Instead, apps schedule refreshes with `(after 0 ...)` and draw a `"Loading…"` state until the data arrives.
2. **Normalize at the boundary.** iMCP returns Schema.org JSON-LD objects with keys like `@graph`, `@id`, and `itemListElement`. A thin adapter module translates those payloads into plain Racket hashes with predictable keys (`'id`, `'title`, `'when`, `'done`) so each app stays short and readable.

The file **apps/all.rkt** exports the built-in MCP apps alongside the rest of the desktop apps:

```racket
#lang racket/base
;; The built-in apps. What each one exports is the world's.
(require "repl.rkt" "clock.rkt" "settings.rkt" "monitor.rkt" "tasks.rkt" "envs.rkt"
         "reminders.rkt" "recent-calendar.rkt" "recent-email.rkt")
(provide (all-from-out "repl.rkt" "clock.rkt" "settings.rkt" "monitor.rkt" "tasks.rkt" "envs.rkt"
                       "reminders.rkt" "recent-calendar.rkt" "recent-email.rkt"))
```

### Wire protocol and sample iMCP payloads

When the client starts `imcp-server`, it sends an `initialize` request, waits for the server's response, and sends a `notifications/initialized` notification (which has no `id` and expects no reply):

```json
{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2024-11-05","capabilities":{},"clientInfo":{"name":"racket_world","version":"0.1"}}}
```

After initialization, the client lists tools with `tools/list` or invokes one with `tools/call`:

```json
{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"reminders_fetch","arguments":{}}}
```

The server replies with a JSON-RPC result containing a `content` array of text items. Each text item holds a JSON-encoded string representing the tool's output.

For Reminders (`reminders_fetch`) and Calendar (`events_fetch`), iMCP wraps items in a JSON-LD `@graph` array:

```json
{
  "@graph": [
    {
      "@id": "x-apple-reminder://6A1B2C3D",
      "name": "Buy coffee beans",
      "scheduledTime": "2026-12-22T09:00:00-07:00",
      "description": "Whole bean, medium roast",
      "actionStatus": "PotentialAction",
      "object": { "name": "Errands" }
    }
  ]
}
```

Calendar events follow the same `@graph` shape, using `startDate`, `calendar`, and `isAllDay`:

```json
{
  "@graph": [
    {
      "@id": "E1F2A3B4",
      "name": "Compiler reading group",
      "calendar": "Work",
      "startDate": "2026-12-22T14:00:00-07:00",
      "isAllDay": false
    }
  ]
}
```

Mail search (`mail_messages_search`) returns an `itemListElement` array with nested `sender` objects:

```json
{
  "itemListElement": [
    {
      "@id": "message://%3Cabc123@example.com%3E",
      "sender": { "name": "Alice", "email": "alice@example.com" },
      "subject": "Notes from today",
      "dateReceived": "2026-12-22T11:15:00Z",
      "isRead": false
    }
  ]
}
```

### The stdio MCP client: MCP/imcp.rkt

Here is the complete file **MCP/imcp.rkt**:

```racket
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
```

`start-imcp` launches the binary with `process*` (avoiding shell expansion) and spawns a background thread to drain `err` into `err-buf`. Without that thread, a noisy child process could fill its stderr pipe buffer and deadlock. If the `initialize` handshake fails, the exception handler calls `stop-imcp` before re-raising so no zombie process remains.

`imcp-request` assigns a monotonically increasing `id`, flushes the JSON line, and waits using `sync/timeout` against a wall-clock deadline. Ignoring messages whose `id` does not match lets the loop skip server-initiated notifications while waiting for the matching reply. Any timeout or EOF appends `imcp-stderr-text` to the error message, which surfaces diagnostics directly in the app window.

### Inspecting tools from the shell: MCP/cli.rkt

A small CLI lets you test tool discovery and payloads from the terminal. Here is the complete file **MCP/cli.rkt**:

```racket
#lang racket/base
;; CLI: racket MCP/cli.rkt list
;;      racket MCP/cli.rkt call <tool> ['<json-args>' | key=value ...]
;; e.g. racket MCP/cli.rkt call weather_current location="Cupertino, CA"

(require json racket/cmdline racket/list racket/match racket/port racket/pretty racket/string "imcp.rkt")

(define subcommand (make-parameter #f))
(define tool-name (make-parameter #f))
(define tool-args (make-parameter '()))

(command-line
 #:once-each
 #:args args
 (subcommand (and (pair? args) (car args)))
 (tool-name (and (pair? args) (pair? (cdr args)) (cadr args)))
 (tool-args (if (and (pair? args) (pair? (cdr args))) (cddr args) '())))

(define (parse-val s)
  (with-handlers ([exn:fail? (lambda (_) s)])
    (string->jsexpr s)))

(define (kv->hash kvs)
  (cond
    [(and (= (length kvs) 1)
          (regexp-match? #rx"^\\s*\\{" (car kvs)))
     (define j (string->jsexpr (car kvs)))
     (unless (hash? j) (error 'cli "expected JSON object: ~a" (car kvs)))
     j]
    [else
     (for/hash ([kv (in-list kvs)])
       (define m (regexp-match #rx"^([^=]+)=(.*)$" kv))
       (unless m (error 'cli "expected key=value: ~a" kv))
       (values (string->symbol (cadr m)) (parse-val (caddr m))))]))

(module+ main
  (unless (member (subcommand) '("list" "call"))
    (eprintf "usage: cli.rkt list | call <tool> ['<json-args>' | key=value ...]\n")
    (exit 1))
  (define srv (start-imcp))
  (dynamic-wind
    void
    (lambda ()
      (match (subcommand)
        ["list"
         (for ([t (in-list (imcp-tools srv))])
           (define lines (string-split (hash-ref t 'description "") "\n"))
           (printf "~a\t~a\n"
                   (hash-ref t 'name)
                   (if (pair? lines) (car lines) "")))]
        ["call"
         (define name (tool-name))
         (unless name (error 'cli "usage: call <tool> ['<json-args>' | key=value ...]"))
         (pretty-print (imcp-call srv name (kv->hash (tool-args))))]))
    (lambda () (stop-imcp srv))))
```

`kv->hash` accepts either a single JSON object string or `key=value` pairs. `parse-val` tries `string->jsexpr` first so numbers and booleans (`limit=10`, `completed=true`) become Racket numbers and booleans, while plain words fall back to strings. `dynamic-wind` guarantees `stop-imcp` runs when the command finishes or raises an error.

### Normalizing macOS data and dates: MCP/mac.rkt

**MCP/mac.rkt** wraps `MCP/imcp.rkt` with functions that return clean Racket hashes and convert ISO-8601 timestamps into local time. Here is the complete file:

```racket
#lang racket/base
;; MCP/mac: macOS data over iMCP — reminders, calendar events, mail — plus
;; ISO-8601 date helpers. Calls are synchronous (the server is local); call
;; them from a refresh thunk, not from a draw handler.

(require json racket/date racket/format racket/port racket/string "imcp.rkt")

(provide mac-json mac-reminders mac-events mac-mail mac-mail-body
         iso->seconds fmt-time fmt-day fmt-heading day-midnight)

(define (jget h k [d #f])
  (if (hash? h)
      (let ([v (hash-ref h k d)])
        (if (eq? v 'null) d v))
      d))

(define (jstr h k [d ""])
  (define v (jget h k d))
  (if (string? v) v d))

;; Call a tool on a fresh server; return the parsed JSON of its first text item.
(define (mac-json tool args)
  (define s (start-imcp))
  (dynamic-wind
    void
    (lambda ()
      (define res (imcp-call s tool args))
      (define content (jget res 'content '()))
      (define text (if (and (pair? content) (hash? (car content)))
                       (jstr (car content) 'text "")
                       ""))
      (when (jget res 'isError #f)
        (error 'mac-json "~a: ~a" tool (if (string=? text "") "tool error" text)))
      (if (string=? text "")
          (hash)
          (let ([v (with-input-from-string text read-json)])
            (if (eof-object? v) (hash) v))))
    (lambda () (stop-imcp s))))

;; ------------------------------------------------------------------- macOS data

;; Each reminder: hash id title list when notes done?
(define (mac-reminders)
  (define j (mac-json "reminders_fetch" (hash)))
  (for/list ([e (in-list (jget j '@graph '()))])
    (define o (jget e 'object #f))
    (hash 'id (jget e '@id)
          'title (jstr e 'name "")
          'list (if (hash? o) (jstr o 'name "") "")
          'when (jget e 'scheduledTime #f)
          'notes (jstr e 'description "")
          'done (equal? "CompletedAction" (jstr e 'actionStatus "")))))

;; Each event: hash id title calendar when all-day?
(define (mac-events [days-back 7] [days-ahead 7])
  (define now (current-seconds))
  (define j (mac-json "events_fetch"
                      (hash 'start (epoch->iso (- now (* days-back 86400)))
                            'end (epoch->iso (+ now (* days-ahead 86400))))))
  (for/list ([e (in-list (jget j '@graph '()))])
    (hash 'id (jget e '@id)
          'title (jstr e 'name "(no title)")
          'calendar (jstr e 'calendar "")
          'when (jget e 'startDate #f)
          'all-day (and (jget e 'isAllDay #f) #t))))

;; Each message: hash id from subject when unread?
(define (mac-mail [limit 50])
  (define j (mac-json "mail_messages_search" (hash 'limit limit)))
  (for/list ([m (in-list (jget j 'itemListElement '()))])
    (define s (jget m 'sender #f))
    (hash 'id (jget m '@id)
          'from (if (hash? s)
                    (let ([em (jstr s 'email "")])
                      (if (string=? em "") (jstr s 'name "") em))
                    "")
          'subject (jstr m 'subject "(no subject)")
          'when (jget m 'dateReceived #f)
          'unread (not (jget m 'isRead #f)))))

;; The local MIME content of a message, as a string.
(define (mac-mail-body id)
  (define s (start-imcp))
  (dynamic-wind
    void
    (lambda ()
      (define res (imcp-call s "mail_messages_read" (hash 'id id)))
      (define content (jget res 'content '()))
      (define raw (string-join (map (lambda (c) (jstr c 'text "")) content) "\n"))
      (when (jget res 'isError #f)
        (error 'mac-mail-body "~a" (if (string=? raw "") "tool error" raw)))
      (with-handlers ([exn:fail? (lambda (_) raw)])
        (define parsed (with-input-from-string raw read-json))
        (if (and (hash? parsed) (string? (jget parsed 'text #f)))
            (jget parsed 'text raw)
            raw)))
    (lambda () (stop-imcp s))))

;; ---------------------------------------------------------------------- dates

;; ISO-8601 ("2026-12-21T19:31:03Z" or "…-07:00") -> seconds since epoch, or #f.
(define (iso->seconds s)
  (define m (and (string? s)
              (regexp-match #px"^([0-9]{4})-([0-9]{2})-([0-9]{2})[T ]([0-9]{2}):([0-9]{2}):([0-9]{2})(?:\\.[0-9]+)?([Zz]|[+-][0-9]{2}:?[0-9]{2})?$"
                            s)))
  (and m
    (let ([f (map (lambda (i) (string->number (list-ref m i))) '(6 5 4 3 2 1))]) ; sec min hr day mo yr
      ;; find-seconds with #f treats the fields as UTC: epoch = naive - offset
      (- (apply find-seconds (append f (list #f))) (tz-offset (list-ref m 7))))))

;; "Z"/absent -> 0; "+05:30" -> +19800; "-07:00" -> -25200; "-0700" -> -25200.
(define (tz-offset tz)
  (if (or (not tz) (equal? tz "Z") (equal? tz "z"))
      0
      (let* ([sign (if (eq? #\- (string-ref tz 0)) -1 1)]
             [len (string-length tz)]
             [hr (string->number (substring tz 1 3))]
             [mn (cond [(= len 6) (string->number (substring tz 4 6))]
                       [(= len 5) (string->number (substring tz 3 5))]
                       [else 0])])
        (* sign (+ (* 3600 hr) (* 60 mn))))))

(define (epoch->iso e)
  (define d (seconds->date e))
  (define (p2 n) (~r n #:min-width 2 #:pad-string "0"))
  (format "~a-~a-~aT~a:~a:00" (date-year d) (p2 (date-month d)) (p2 (date-day d))
          (p2 (date-hour d)) (p2 (date-minute d))))

(define week-days '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))
(define months '("January" "February" "March" "April" "May" "June"
                 "July" "August" "September" "October" "November" "December"))

;; "3:31 PM"
(define (fmt-time e)
  (define d (seconds->date e))
  (define h (date-hour d))
  (format "~a:~a ~a"
          (let ([h12 (modulo h 12)]) (if (zero? h12) 12 h12))
          (~r (date-minute d) #:min-width 2 #:pad-string "0")
          (if (< h 12) "AM" "PM")))

;; "Monday, December 21"
(define (fmt-day e)
  (define d (seconds->date e))
  (format "~a, ~a ~a" (list-ref week-days (date-week-day d))
          (list-ref months (- (date-month d) 1)) (date-day d)))

;; "Today" / "Yesterday" / "Tomorrow" / fmt-day
(define (fmt-heading e)
  (define today (day-midnight (current-seconds)))
  (define m (day-midnight e))
  (cond [(= m today) "Today"]
        [(= m (- today 86400)) "Yesterday"]
        [(= m (+ today 86400)) "Tomorrow"]
        [else (fmt-day e)]))

;; Local midnight of the day containing e, as seconds since epoch.
(define (day-midnight e)
  (define d (seconds->date e))
  (find-seconds 0 0 0 (date-day d) (date-month d) (date-year d)))
```

`mac-json` opens a fresh `imcp` process per call and closes it in `dynamic-wind`. That avoids keeping an idle child process running between refreshes and resets state cleanly if a call fails.

`jget` and `jstr` guard against JSON `null` (which Racket's `json` library decodes as `'null`) and missing keys. `iso->seconds` parses ISO-8601 strings with `Z`, `+HH:MM`, `-HH:MM`, or `-HHMM` offsets. Calling `find-seconds` with `#f` as its last argument interprets the date fields as UTC, so subtracting `tz-offset` yields the exact Unix epoch seconds.

### Reminders: apps/reminders.rkt

All three macOS apps store fetched data and any `'error` string on the window with `window-set!`, clear the data and call `invalidate!` in `refresh` to paint `"Loading…"`, and schedule the MCP call inside `(after 0 ...)`.

Here is the complete file **apps/reminders.rkt**:

```racket
#lang racket/base
;; apps/reminders: live Reminders from the Mac, over iMCP (MCP/mac.rkt).
;; Click a reminder to complete it; click a done one to reopen it.

(require "common.rkt" "../MCP/mac.rkt")
(provide reminders)

(define (reminders-icon x y s flags)
  (ui-icon-grid (x y s)
                (stroke-circle 12 12 9 (icon-ink flags 'accent) 2)
                (draw-line 8 12 11 15 (icon-ink flags 'accent) 2)
                (draw-line 11 15 16 9 (icon-ink flags 'accent) 2)))

(define (sorted-reminders)
  (sort (mac-reminders)
        (lambda (a b)
          (define da (hash-ref a 'done))
          (define db (hash-ref b 'done))
          (define wa (hash-ref a 'when))
          (define wb (hash-ref b 'when))
          (cond [(not (eq? da db)) (not da)] ; open first
                [(and wa wb)
                 (if (string=? wa wb)
                     (string<? (hash-ref a 'title) (hash-ref b 'title))
                     (string<? wa wb))]
                [wa #t] ; dated first
                [wb #f]
                [else (string<? (hash-ref a 'title) (hash-ref b 'title))]))))

;; ((list-name item ...) ...) in sorted-list order.
(define (by-list items)
  (define (list-of r)
    (define l (hash-ref r 'list #f))
    (if (and (string? l) (not (string=? l ""))) l "Reminders"))
  (for/list ([name (in-list (sort (remove-duplicates (map list-of items) equal?) string<?))])
    (cons name (filter (lambda (r) (equal? name (list-of r))) items))))

(define-app (reminders) "Reminders" 'icon reminders-icon
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (define (refresh win)
    (window-set! win 'items #f)
    (window-set! win 'error #f)
    (invalidate! win)
    (after 0
           (lambda ()
             (with-handlers ([exn:fail? (lambda (exn) (window-set! win 'error (exn-message exn)))])
               (window-set! win 'items (sorted-reminders)))
             (when (window-open? win) (invalidate! win)))))
  (apply open-window "Reminders" 'size '(560 . 480) 'min-size '(380 . 240)
         'items #f 'error #f
         'open refresh
         'draw (lambda (win w h) (reminders-draw ui win refresh w h))
         handlers))

(define row-h 32)

(define (reminders-draw ui win refresh w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'refresh 10 10 84 ch "Refresh" (lambda () (refresh win)) 'tip "fetch from the Mac")
  (define err (window-ref win 'error))
  (define items (window-ref win 'items))
  (cond
    [err (draw-text 10 (+ 24 ch) (text-fit (string-append "Error: " err) (- w 20) 'ui) 'red 'ui)]
    [(not items) (draw-text 10 (+ 24 ch) "Loading…" 'text-faint 'ui)]
    [(null? items) (draw-text 10 (+ 24 ch) "No reminders." 'text-faint 'ui)]
    [else
      (ui-scroll ui 'list 0 (+ ch 20) w (- h ch 20)
                 (lambda (top)
                   (for/fold ([y top]) ([group (in-list (by-list items))])
                     (define mine (cdr group))
                     (draw-text 14 y (car group) 'text-dim 'ui-bold)
                     (for/fold ([y (+ y (+ 8 (font-line-height 'ui)))]) ([r (in-list mine)])
                       (reminder-row ui win r refresh 14 y (- w 28))
                       (+ y row-h)))))])
  (ui-end! ui w h))

(define (reminder-row ui win r refresh x y w)
  (define id (hash-ref r 'id))
  (define rid (list 'row id))
  (define done (hash-ref r 'done))
  (define when-str (hash-ref r 'when #f))
  (define cy (+ y (/ row-h 2)))
  (when (ui-hover? ui rid) (fill-box x y w row-h (alpha 'text 0.06) 6))
  (if done
      (begin (fill-circle (+ x 9) cy 8 (alpha 'green 0.9))
        (draw-line (+ x 5.5) cy (+ x 8) (+ cy 3) 'bg-1 1.8)
        (draw-line (+ x 8) (+ cy 3) (+ x 13) (- cy 3.5) 'bg-1 1.8))
      (stroke-circle (+ x 9) cy 8 (alpha 'text 0.35) 1.8))
  (define tx (+ x 26))
  (define tw (max 60 (- (+ x w) tx 90)))
  (define ex (draw-text tx y (text-fit (hash-ref r 'title) tw 'ui)
                        (if done 'text-faint 'text) 'ui))
  (when done (draw-line tx cy ex cy (alpha 'text 0.35) 1))
  (define due-sec (and when-str (iso->seconds when-str)))
  (when due-sec
    (text-draw-right tx y (- (+ x w) tx) (fmt-time due-sec) 'text-faint 'ui-small))
  (ui-region! ui rid x y w row-h 'cursor 'hand
              'tip (if done "Click to reopen" "Click to complete")
              'press (lambda ()
                       (after 0
                              (lambda ()
                                (with-handlers ([exn:fail? (lambda (exn)
                                                             (when (window-open? win)
                                                               (window-set! win 'error (exn-message exn))))])
                                  (mac-json "reminders_update" (hash 'identifier id 'completed (not done)))
                                  (when (window-open? win) (refresh win))))))))
```

`ui-scroll` takes a drawing procedure that receives `top` (the scrolled starting `y` coordinate) and returns the final `y` coordinate after drawing all rows, which tells the scrollbar the total content height. Clicking a row invokes `reminders_update` with `(not done)` and then calls `refresh` so the list reflects the change.

### Calendar: apps/recent-calendar.rkt

Here is the complete file **apps/recent-calendar.rkt**:

```racket
#lang racket/base
;; apps/recent-calendar: recent and upcoming calendar events from the Mac,
;; over iMCP (MCP/mac.rkt). A week back, a week ahead, grouped by day.

(require "common.rkt" "../MCP/mac.rkt")
(provide recent-calendar)

(define (cal-icon x y s flags)
  (ui-icon-grid (x y s)
                (stroke-box 3 4 18 17 (icon-ink flags 'red) 2 3)
                (fill-box 3 4 18 5 (icon-ink flags 'red) 0)
                (draw-line 8 2 8 7 (icon-ink flags 'text-dim) 2)
                (draw-line 16 2 16 7 (icon-ink flags 'text-dim) 2)
                (fill-circle 9 14 1.6 (icon-ink flags 'text))
                (fill-circle 14 14 1.6 (icon-ink flags 'text))
                (fill-circle 9 18 1.6 (icon-ink flags 'text-faint))))

(define-app (recent-calendar) "Calendar" 'icon cal-icon
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (define (refresh win)
    (window-set! win 'events #f)
    (window-set! win 'error #f)
    (invalidate! win)
    (after 0
           (lambda ()
             (with-handlers ([exn:fail? (lambda (exn) (window-set! win 'error (exn-message exn)))])
               (window-set! win 'events (mac-events 7 7)))
             (when (window-open? win) (invalidate! win)))))
  (apply open-window "Calendar" 'size '(620 . 500) 'min-size '(420 . 260)
         'events #f 'error #f
         'open refresh
         'draw (lambda (win w h) (cal-draw ui win refresh w h))
         handlers))

(define (cal-draw ui win refresh w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'refresh 10 10 84 ch "Refresh" (lambda () (refresh win)) 'tip "fetch from the Mac")
  (ui-button ui 'today (- w 94) 10 84 ch "Today"
             (lambda () (ui-scroll-to! ui 'list 0)) 'tip "scroll to the top")
  (define err (window-ref win 'error))
  (define events (window-ref win 'events))
  (cond
    [err (draw-text 10 (+ 24 ch) (text-fit (string-append "Error: " err) (- w 20) 'ui) 'red 'ui)]
    [(not events) (draw-text 10 (+ 24 ch) "Loading…" 'text-faint 'ui)]
    [(null? events) (draw-text 10 (+ 24 ch) "Nothing on the calendar this week." 'text-faint 'ui)]
    [else
      (ui-scroll ui 'list 0 (+ ch 20) w (- h ch 20)
                 (lambda (top)
                   (define today (day-midnight (current-seconds)))
                   (for/fold ([y top]) ([day (in-list (cal-days events))])
                     (define evs (cdr day))
                     (define today? (= (car day) today))
                     (draw-text 14 y (fmt-heading (car day))
                                (if today? 'accent 'text-dim) 'ui-bold)
                     (for/fold ([y (+ y (+ 8 (font-line-height 'ui)))]) ([e (in-list evs)])
                       (cal-row e 14 y (- w 28))
                       (+ y row-h)))))])
  (ui-end! ui w h))

;; ((epoch event ...) ...) grouped and sorted by day.
(define (cal-days events)
  (define (ev-sec e) (iso->seconds (hash-ref e 'when #f)))
  (define timed (filter ev-sec events))
  (define undated (filter (lambda (e) (not (ev-sec e))) events))
  (define today (day-midnight (current-seconds)))
  (define buckets (make-hasheqv))
  (for ([e (in-list timed)])
    (define t (day-midnight (ev-sec e)))
    (hash-set! buckets t (cons e (hash-ref buckets t '()))))
  (when (pair? undated)
    (hash-set! buckets today (append undated (hash-ref buckets today '()))))
  (sort (for/list ([(t evs) (in-hash buckets)])
          (cons t (sort evs < #:key (lambda (e) (or (ev-sec e) 0)))))
        < #:key car))

(define row-h 30)

(define (cal-row e x y w)
  (define when-str (hash-ref e 'when #f))
  (define t (and when-str (iso->seconds when-str)))
  (draw-text x y (if (hash-ref e 'all-day)
                     "all-day"
                     (if t (fmt-time t) "--:--"))
             (if (hash-ref e 'all-day) 'text-dim 'accent) 'ui-small)
  (define tx (+ x 64))
  (define tw (max 60 (- (+ x w) tx 130)))
  (draw-text tx y (text-fit (hash-ref e 'title) tw 'ui) 'text 'ui)
  (when (> (string-length (hash-ref e 'calendar)) 0)
    (text-draw-right tx y (- (+ x w) tx)
                     (text-fit (hash-ref e 'calendar) 120 'ui-small) 'text-faint 'ui-small)))
```

`cal-days` buckets events by `day-midnight` in a fixnum hash table (`make-hasheqv`), sorts events within each day by timestamp, and sorts the days chronologically. Today's heading renders in `'accent` instead of `'text-dim`, and the "Today" button resets the scroll offset via `ui-scroll-to!`.

### Mail: apps/recent-email.rkt

Here is the complete file **apps/recent-email.rkt**:

```racket
#lang racket/base
;; apps/recent-email: recent Mail messages from the Mac, over iMCP
;; (MCP/mac.rkt). Click a message to read its local MIME content.

(require "common.rkt" "../MCP/mac.rkt")
(provide recent-email)

(define (mail-icon x y s flags)
  (ui-icon-grid (x y s)
                (stroke-box 2 5 20 14 (icon-ink flags 'accent) 2 3)
                (draw-line 3 6 12 13 (icon-ink flags 'accent) 1.8)
                (draw-line 21 6 12 13 (icon-ink flags 'accent) 1.8)))

(define-app (recent-email) "Mail" 'icon mail-icon
  (define ui (make-ui))
  (define handlers (ui-handlers ui))
  (define (refresh win)
    (window-set! win 'messages #f)
    (window-set! win 'error #f)
    (window-set! win 'sel #f)
    (window-set! win 'body #f)
    (invalidate! win)
    (after 0
           (lambda ()
             (with-handlers ([exn:fail? (lambda (exn) (window-set! win 'error (exn-message exn)))])
               (window-set! win 'messages (mac-mail 50)))
             (when (window-open? win) (invalidate! win)))))
  (apply open-window "Mail" 'size '(780 . 520) 'min-size '(520 . 280)
         'messages #f 'error #f 'sel #f 'body #f
         'open refresh
         'draw (lambda (win w h) (mail-draw ui win refresh w h))
         handlers))

(define row-h 30)

(define (mail-draw ui win refresh w h)
  (ui-begin! ui)
  (define ch (ui-control-height))
  (ui-button ui 'refresh 10 10 84 ch "Refresh" (lambda () (refresh win)) 'tip "fetch from the Mac")
  (define sel (window-ref win 'sel))
  (define reading? (and sel (window-ref win 'reading)))
  (define err (window-ref win 'error))
  (define messages (window-ref win 'messages))
  (cond
    [err (draw-text 10 (+ 24 ch) (text-fit (string-append "Error: " err) (- w 20) 'ui) 'red 'ui)]
    [(not messages) (draw-text 10 (+ 24 ch) "Loading…" 'text-faint 'ui)]
    [(null? messages) (draw-text 10 (+ 24 ch) "No recent messages." 'text-faint 'ui)]
    [else
      (define split (min 420 (- w 200)))
      (ui-scroll ui 'list 0 (+ ch 20) split (- h ch 20)
                 (lambda (top)
                   (for/fold ([y top]) ([m (in-list messages)])
                     (mail-row ui win m (window-ref win 'sel) refresh 8 y (- split 20))
                     (+ y row-h))))
      (when sel
        (define px (+ split 8))
        (define pw (max 100 (- w px 8)))
        (define msg (or (findf (lambda (m) (equal? (hash-ref m 'id) sel)) messages)
                      (hash 'from "" 'subject "" 'when #f)))
        (fill-box px (+ ch 20) pw (- h ch 20) (mix 'bg-1 'bg-0 0.4) 8)
        (mail-body-draw ui win sel msg (+ px 8) (+ ch 28) (max 60 (- pw 16)) (- h ch 36)))])
  (ui-end! ui w h))

(define (mail-row ui win m sel refresh x y w)
  (define id (hash-ref m 'id))
  (define unread (hash-ref m 'unread))
  (define on? (equal? sel id))
  (when on? (fill-box x y w row-h (alpha 'accent 0.18) 6))
  (when (and (not on?) (ui-hover? ui (list 'msg id)))
    (fill-box x y w row-h (alpha 'text 0.06) 6))
  (when unread (fill-circle (+ x 6) (+ y (/ row-h 2)) 3.5 'accent))
  (define fx (+ x 16))
  (define fw (max 80 (/ w 3)))
  (draw-text fx y (text-fit (hash-ref m 'from) fw 'ui)
             (if unread 'text 'text-dim) 'ui)
  (define sx (+ fx fw 8))
  (define when-str (hash-ref m 'when #f))
  (define e (and when-str (iso->seconds when-str)))
  (define date-str (if e (text-fit (fmt-heading e) 90 'ui-small) ""))
  (define date-w (if (string=? date-str "") 0 (+ (text-width date-str 'ui-small) 8)))
  (when (> date-w 0)
    (text-draw-right sx y (- (+ x w) sx) date-str 'text-faint 'ui-small))
  (define subj-w (max 40 (- (+ x w) sx date-w)))
  (draw-text sx y (text-fit (hash-ref m 'subject) subj-w 'ui)
             (if unread 'text 'text-dim) 'ui)
  (ui-region! ui (list 'msg id) x y w row-h 'cursor 'hand 'tip "Click to read"
              'press (lambda ()
                       (window-set! win 'sel id)
                       (window-set! win 'body #f)
                       (window-set! win 'reading #t)
                       (invalidate! win)
                       (after 0
                              (lambda ()
                                (define text
                                  (with-handlers ([exn:fail? (lambda (exn) (string-append "(error: " (exn-message exn) ")"))])
                                    (mac-mail-body id)))
                                (window-set! win 'body (limit-body text))
                                (window-set! win 'reading #f)
                                (when (window-open? win) (invalidate! win)))))))

(define (limit-body text)
  (if (> (string-length text) 20000) (substring text 0 20000) text))

(define (mail-body-draw ui win id m x y w h)
  (draw-text x y (text-fit (hash-ref m 'from) w 'ui-bold) 'text 'ui-bold)
  (draw-text x (+ y (font-line-height 'ui-bold)) (text-fit (hash-ref m 'subject) w 'ui) 'text-dim 'ui)
  (define body (window-ref win 'body))
  (define id-line (+ y 4 (font-line-height 'ui-bold) (font-line-height 'ui)))
  (cond
    [(not body) (draw-text x id-line "Loading…" 'text-faint 'ui)]
    [else
      (define lines (text-wrap body (max 60 (- w 16)) 'ui))
      (ui-scroll ui (list 'body id) x id-line w (max 20 (- h (- id-line y) 8))
                 (lambda (top)
                   (for/fold ([ly top]) ([line (in-list lines)])
                     (draw-text x ly line 'text 'ui)
                     (+ ly (font-line-height 'ui)))))]))
```

`recent-email` uses two independent `ui-scroll` views: `'list` on the left and `(list 'body id)` on the right. Keying the body scroll region by message `id` gives each selected message its own scroll offset instead of inheriting the previous message's scroll position. `limit-body` caps message text at 20,000 characters so `text-wrap` stays fast on large HTML or MIME payloads.

## Running the code

Start the desktop from the project directory:

```bash
./desktop
```

Press F1 to open the launcher (Cmd+K also works on a Mac), type a few letters of an app's name, and press Enter. On a Mac, you may need to hold Fn with the F keys. At the REPL in the desktop, try:

```racket
(clock)                                    ; an app is a procedure
(reminders)                                ; Mac reminders over iMCP
(recent-calendar)                          ; Mac calendar events over iMCP
(recent-email)                             ; recent Mac mail over iMCP
(set-theme! 'accent #xff9e64)              ; recolor the world
(set-style! 'spine)                        ; (styles) and (palettes) list them
(move-window! (find-window 'clock) 40 60)
(define (draw-wallpaper w h)               ; redefine part of the desktop
  (fill-gradient 0 0 w h #x102030 #x301020))
```

With iMCP.app running on macOS, you can also test tool discovery and calls directly from the shell:

```bash
racket MCP/cli.rkt list
```

```console
calendars_list	List available calendars
events_create	Create a new calendar event
events_fetch	Fetch calendar events within a date range
mail_messages_read	Read the content of a specific email message
mail_messages_search	Search email messages
reminders_fetch	Fetch reminders
reminders_update	Update an existing reminder
```

Call a tool directly with `key=value` arguments or a JSON string:

```bash
racket MCP/cli.rkt call mail_messages_search limit=1
```

```console
'#hasheq((content
          .
          (#hasheq((text
                    .
                    "{\"itemListElement\":[{\"@id\":\"message://...\",\"dateReceived\":\"2026-12-22T11:15:00Z\",\"isRead\":false,\"sender\":{\"email\":\"alice@example.com\",\"name\":\"Alice\"},\"subject\":\"Notes from today\"}]}")
                   (type . "text")))))
```

You can also run the world with no window, which helps with scripts and tests. The `-e` option evaluates a form:

```bash
./desktop --headless --no-repl \
  -e "(begin (set-theme! 'accent #xff9e64) (printf \"accent: ~a\n\" (theme-source 'accent)))" \
  -e "(begin (set-style! 'spine) (printf \"in spine: ~a\n\" (theme-source 'accent)))" \
  -e "(begin (set-style! 'mac) (printf \"back in mac: ~a\n\" (theme-source 'accent)))" \
  -e "(begin (define p (env-make! 'private \"/lab\")) (env-eval p '(define only-here 1)) (printf \"/lab defines: ~a\n\" (env-own-names p)))" \
  -e "only-here"
```

Here is the output. Error messages go to standard error, so the last message may appear before the other lines:

```console
accent: (changes mac 16752228)
in spine: (built-in 8037111)
back in mac: (changes mac 16752228)
/lab defines: (only-here)
only-here: undefined;
 cannot reference an identifier before its definition
  in module: top-level
```

The second example needs **counter.rkt**, **stopwatch.rkt**, and **tip.rkt** in your apps folder. It prints each file's apps and load error, opens the three apps, and redefines a name that the stopwatch uses:

```bash
./desktop --headless --no-repl \
  -e "(for ([f (loaded-files)]) (printf \"~a ~a\n\" (loaded-apps f) (loaded-error f)))" \
  -e "(begin (counter) (tip) (stopwatch) (printf \"~a\n\" (map window-title (windows))))" \
  -e "(begin (printf \"~a\n\" (stopwatch-text 12345))
             (define (stopwatch-text ms) (format \"~a ms\" (exact-round ms)))
             (printf \"~a\n\" (stopwatch-text 12345.2)))"
```

```console
(counter) #f
(stopwatch) #f
(tip) #f
(Stopwatch Tip Counter)
12.3 s
12345 ms
```

The tests drive a whole world with injected events and open no window:

```console
$ raco test tests
raco test: (file "tests/world-test.rkt")
#t
20 tests passed
```

## Interpreting the results

**Theme layers.** The call to `set-theme!` changed `'accent` in the `mac` style. The result of `theme-source` gives the layer, the style where it applies, and the value; 16752228 is `#xff9e64` in decimal. The `spine` style has no such change, so the value there came from the built-in layer. The change was still there when we went back to `mac`.

**Environments.** The name `only-here` exists in `/lab` and not in the world. The final error is the result we want.

**Live loading and late binding.** An error value of `#f` means the file loaded. The list of windows puts the newest first. The stopwatch formatted the same time two ways, because the second call found the new definition of `stopwatch-text`.

**Error containment.** One test opens a window whose draw handler evaluates `(car 5)`:

```racket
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
```

The window crashes and the desktop records one error. The test then changes `broken?` to `#f`, retries the window, and finds no error. The window recovers without a restart.

**MCP tool discovery and non-blocking I/O.** `MCP/cli.rkt list` prints the live tool list returned by `tools/list`, so new iMCP tools appear without changing client schemas. Inside the desktop apps, scheduling `mac-reminders`, `mac-events`, and `mac-mail` inside `(after 0 ...)` lets the window paint `"Loading…"` right away and stay responsive while `imcp-server` runs. If iMCP is closed, `refresh` writes the exception message into the window's `'error` property so only that window reports an error.

## How the port differs from Schevana

Schevana is the larger and more capable system. This port:

- Has no GPU code: no compute shaders, no Pipeline, no frame tape, and no profiler flags. The form `define-paint` runs a Racket procedure for each pixel on the CPU.
- Has eleven of Schevana's styles and no bitmap fonts. Its Genera, Interlisp, and OPEN LOOK styles use system fonts and are simpler than the originals.
- Has no crew, worklets, vats, host apps, Boids 3D, or games.
- Adds folder watching, so apps load with no call to `reload!`. It also adds a native menu bar, and its Tasks app keeps its tasks.

## Wrap up

Racket World keeps Schevana's main idea: the desktop is made of values that you can look up, replace, and break while it runs. We saw a part macro that binds names late, a loader that reloads modules, handlers that contain errors, namespaces that keep experiments apart, and a small stdio MCP client that brings live macOS data into immediate-mode windows. You can use each of these in other Racket programs.

I thank Pavel Uvarov and Eduardo Cavazos once more. They designed and built the system that this port follows, and they shared it under a license that lets us learn from it. Please visit [Schevana](https://github.com/paveluv/Schevana) and run the original.

## Optional practice problems

1. Change **counter.rkt** so that the up and down arrow keys add and subtract one. A key handler gets a character or a symbol such as `left`.
2. Add a "Split between" field to the tip app and show the amount for each person. Handle a value of zero.
3. Redefine `draw-wallpaper` to draw a grid of circles whose color comes from the theme. Then restore the built-in version.
4. Write an app whose draw handler fails when you press a key. Fix the cause at the REPL and use `window-retry!` to recover.
5. Write an app that uses `spawn` to call an LLM with code from an earlier chapter. Show the answer when it arrives, and add a button that calls `kill!`. Use `run-in-world` for changes to the window.
6. Write a palette file modeled on **examples/dusk.rkt** and choose it with `set-theme!`.
7. Read the source of one Schevana app that this port leaves out, and port it.
8. Add a search filter box (`ui-text-field`) to **apps/recent-email.rkt** that filters displayed messages by sender or subject as you type.
9. Extend **MCP/mac.rkt** with a `mac-weather` function that calls iMCP's `weather_current` tool, and build a small weather app that displays the temperature and conditions using theme colors.
10. Change **MCP/imcp.rkt** so a long-lived `imcp` connection can be reused across multiple `mac-json` calls in **MCP/mac.rkt**, and measure the speedup compared to spawning `imcp-server` on every call.
