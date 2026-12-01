# Writing apps

One file in `~/racket_world.d/apps/` is one app. Set `RACKET_WORLD_HOME` to
keep the folder elsewhere.

| Folder | What goes there |
| --- | --- |
| `apps/` | one app per file |
| `styles/`, `palettes/`, `wallpapers/` | looks, one definition per file |
| `services/` | code that keeps state; loads first |
| `init.rkt` | loads last |

## Two kinds of file

- **A module**: `#lang racket_world` (Racket, its GUI and the world's API), or
  any `#lang` that has `(require racket_world)`. Its names are its own.
- **Plain forms**, with no `#lang`: evaluated at "/", so its names are the
  world's and can be redefined at a REPL while its windows are open. Give them
  the app's prefix.

Files ending in `.rkt`, `.ss` or `.scm` load. Windows already open keep the
code they were opened with. Settings, "Your files", lists what loaded and why
something did not; Monitor, "Errors", has the traces.

## Windows

`(define-app (name) "Title" [#:icon draw] body ...)` defines a procedure that
opens the app and lists it in the launcher. `open-window` takes options as
keywords, or as quoted symbols as Schevana does (`'size '(300 . 120)`).

| Handler | Called with | When |
| --- | --- | --- |
| `#:open`, `#:close`, `#:focus`, `#:blur` | win | as named |
| `#:draw` | win w h | it is drawn; the only place to draw |
| `#:frame` | win t | before a frame asked for with `window-frame-soon!` |
| `#:key` | win key mods | a character or a symbol (`return`, `left`, ...) |
| `#:text` | win string | text is typed |
| `#:mouse-down` | win x y button clicks | |
| `#:mouse-up` | win x y button | |
| `#:mouse-move`, `#:mouse-leave` | win x y; win | |
| `#:wheel` | win dx dy | |
| `#:resize` | win w h | |

`#:size`, `#:min-size`, `#:pos` and `#:above` place it. Any other option is a
property: `(window-ref win 'key default)`, and `(window-set! win 'key v)`,
which also redraws. `(invalidate! win)` redraws.

Also: `notify`, `after`, `spawn`, `kill!`, `bind-key!`, `add-status-segment!`,
`open-menu!`, `windows`, `find-window`, `focus-window!`, `close-window!`,
`write-data-file` and `read-data-file`.

## Drawing

Coordinates are logical pixels from the content's corner. A color is a theme
key (`'accent`, `'text`, `'bg-1`), `#xRRGGBB`, `(alpha c a)`, `(mix a b t)`,
`(linear-gradient x0 y0 x1 y1 c ...)`, `(radial-gradient cx cy r c ...)` or
`(stipple ink paper "#." ".#")`.

`fill-box`, `stroke-box`, `fill-circle`, `stroke-circle`, `draw-line`,
`draw-polyline`, `fill-polygon`, `draw-arc`, `fill-glow`, `draw-shadow`,
`draw-image`, `draw-text`, `text-draw-centered`, `text-fit`, `text-wrap`,
`text-width`, `font-line-height`; `with-clip`, `with-translation`,
`with-scale`, `with-turn`, `with-opacity`. Fonts: `'ui`, `'ui-bold`,
`'ui-small`, `'mono`, `'title`, `'heading`, `'big`, or `(font family size)`.
`(current-draw-dc)` is the `dc<%>` itself, for anything `racket/draw` does.

## Widgets

The kit is immediate-mode: call each widget where it goes, inside the draw
handler, between `ui-begin!` and `ui-end!`.

```racket
(define ui (make-ui))
(apply open-window "Hello" #:size '(260 . 80) #:name ""
  #:draw (lambda (win w h)
           (ui-begin! ui)
           (ui-text-field ui 'name 20 20 140 (ui-control-height)
                          (window-ref win 'name "")
                          (lambda (s) (window-set! win 'name s)))
           (ui-button ui 'go 170 20 70 (ui-control-height) "Go"
                      (lambda () (notify (window-ref win 'name))) #:primary #t)
           (ui-end! ui w h))
  (ui-handlers ui))
```

`ui-button`, `ui-linked`, `ui-toolbar`, `ui-checkbox`, `ui-toggle`,
`ui-radio`, `ui-segmented`, `ui-tabs`, `ui-nav`, `ui-dropdown`, `ui-slider`,
`ui-stepper`, `ui-progress`, `ui-swatches`, `ui-chips`, `ui-text-field`,
`ui-text-area`, `ui-scroll`, `ui-table`, `ui-tree`, `ui-split`, `ui-form`,
`ui-rows`, `ui-banner`, `ui-status-page`, `ui-dialog`, `ui-sheet`,
`ui-open-menu!`, `ui-draw-line-chart`, `ui-bar-chart`, `ui-draw-pie`.
`demo/widgets.rkt` uses nearly all of them.
