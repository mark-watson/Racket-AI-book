# Racket World

![Racket World](docs/screenshot.png)

**Racket World is a simple port to Racket of
[Schevana](https://github.com/paveluv/Schevana), by Pavel Uvarov with
contributions from Eduardo Cavazos.** The design, the look and the API are
theirs; see [Credits](#credits). Schevana is written in Chez Scheme with SDL3;
this port uses Racket's native GUI libraries (`racket/gui`, `racket/draw`)
and leaves a good deal out. If you want the real thing, use Schevana.

It is a Lisp Machine-style desktop that lives inside one window. Windows,
colors, keys and apps are live Racket values: inspect them, redefine them and
break them from a REPL that runs inside the world it changes.

It needs only the full Racket distribution:

```bash
./desktop
```

`./desktop --help` lists the options. A folder given as an argument loads like
`~/racket_world.d/apps`.

## Two example apps

**One file is one app.** Save either of these in `~/racket_world.d/apps/`
while the desktop runs, and within about a second it is in the launcher (F1).
Edit the file and it reloads; delete it and it is gone. Nothing is built or
installed.

### Counter: drawing and events

`~/racket_world.d/apps/counter.rkt`. A click adds one, and the 0 key starts
over.

```racket
#lang racket_world

(define-app (counter) "Counter"
  (define n 0)
  (open-window "Counter" #:size '(240 . 100)
    #:draw (lambda (win w h)
             (text-draw-centered 0 0 w h (number->string n) 'accent 'big))
    #:mouse-down (lambda (win x y button clicks)
                   (set! n (add1 n))
                   (invalidate! win))
    #:key (lambda (win key mods)
            (when (eqv? key #\0)
              (set! n 0)
              (invalidate! win)))))
```

`define-app` names the app and lists it in the launcher. The `#:draw` handler
is the only place to draw, and `invalidate!` asks for it to run again. Colors
such as `'accent` follow the theme.

### Tip: widgets

`~/racket_world.d/apps/tip.rkt`. Type a bill, drag the slider.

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

The widgets are immediate-mode: the draw handler calls each one where it goes,
between `ui-begin!` and `ui-end!`, and the app keeps the values. `ui-handlers`
gives the window the kit's handlers for the mouse and the keys.

More are in `examples/`, and the guide is [docs/APPS.md](docs/APPS.md). A file
that fails to load, or a window that crashes, takes nothing else down. Apps
are trusted code: they run with your permissions, as any Racket program does.

## Keys

| Key | Action |
| --- | --- |
| F1 (Cmd+K on a Mac), "λ Racket World", right-click on the desktop | launcher; type to filter |
| Ctrl+Tab | cycle windows |
| Ctrl+Shift+W / M / N / T / R | close / maximize / minimize / tile / new REPL |
| F11, F12 | full screen, screenshot |
| drag title, edges, corner; double-click title | move, resize, maximize |
| right-click title or taskbar button | window menu (incl. "Bind to `$w`") |

A Mac may want Fn held with the F keys; the native World and Window menus have
the same actions.

## The REPL

Enter evaluates a complete form; Shift+Enter adds a line; Up and Down are the
history; Tab completes by prefix or by initials (`tdc` is
`text-draw-centered`); Ctrl+C stops what runs, and a second Ctrl+C kills it.
`$` is the last value, `$error` the last error. Pictures (a `pict`, a plot, a
`bitmap%`) print as pictures.

```racket
(clock)                                    ; an app is a procedure
(set-theme! 'accent #xff9e64)              ; recolor the world
(set-style! 'spine)                        ; (styles) and (palettes) list them
(move-window! (find-window 'clock) 40 60)
(define (draw-wallpaper w h)               ; redefine part of the desktop
  (fill-gradient 0 0 w h #x102030 #x301020))
```

| REPL | What a `define` does |
| --- | --- |
| `(repl)` | changes the running world |
| `(repl 'private)` | stays in an environment that only reads the world |
| `(repl 'world)` | stays in an environment with all the world's names |
| `(repl 'pure)` | plain Racket |
| `(repl 'sandbox)` | `racket/sandbox`: no files or network |
| `(repl "core/windows.rkt")` | inside a module of the world's |

With `./desktop --hacker`, that last kind can redefine any internal name live.

## What is here

| Folder | What it holds |
| --- | --- |
| `core/` | theme, drawing, windows and events, environments, the loader |
| `kits/` | widgets, text editing, pixmaps and paints |
| `looks/` | 11 styles, 18 palettes, 5 wallpapers |
| `desktop-ui/` | the native window, bars, menus, toasts, keys |
| `apps/`, `demo/` | REPL, Clock, Settings, Monitor, Tasks, Environments; Life, Boids, Sketch, Springies, Rings, Widgets |

Tests: `raco test tests`. They drive a whole world with injected events and
open no window.

## What differs from Schevana

- No GPU: no compute shaders, Pipeline, frame tape or profiler flags.
  `define-paint` runs a Racket procedure per pixel on the CPU instead.
- Eleven of its styles, not all; no bitmap fonts.
- No crew, worklets or vats (Racket has its own futures and places), no host
  apps, and no Boids 3D or games.
- Widgets are the kit's, drawn in the world. An app may also open native
  Racket windows and dialogs (`frame%`, `get-file`) beside it.
- Added: folders are watched, so apps load without a `(reload!)`; a native
  menu bar; Tasks keeps its tasks.

Code in a window's handlers runs in the world's one event thread, so an
endless loop there freezes the desktop (Ctrl+C in the terminal quits). Use
`spawn` for long work.

## Credits

Racket World is a simple port, and the credit belongs to Schevana's authors:

- **Pavel Uvarov** ([paveluv](https://github.com/paveluv)), the author of
  [Schevana](https://github.com/paveluv/Schevana): the idea, the design, the
  API, the palettes, the styles, the widget kit's model and the apps.
- **Eduardo Cavazos** ([dharmatech](https://github.com/dharmatech)), a
  contributor to Schevana, whose Boids and Springies its demos were ported
  from.

Some code here (styles, palettes, the clock, icons) is translated directly
from theirs; the rest was rewritten for Racket to follow their design. Any
bugs are this port's own. Schevana builds on others' work in turn, listed in
[its credits](https://github.com/paveluv/Schevana/blob/HEAD/CREDITS.md).

Schevana is MIT licensed, copyright (c) 2026 Pavel Uvarov, and so is this
port: see [LICENSE](LICENSE) and [CREDITS.md](CREDITS.md). The port was
written with Claude Code.
