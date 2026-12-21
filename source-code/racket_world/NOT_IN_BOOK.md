# not yet in boo

**Racket World is a simple port to Racket of
[Schevana](https://github.com/paveluv/Schevana), by Pavel Uvarov with
contributions from Eduardo Cavazos.** The design, the look and the API are
theirs; see [Credits](#credits). Schevana is written in Chez Scheme with SDL3;
this port uses Racket's native GUI libraries (`racket/gui`, `racket/draw`)
and leaves a good deal out. If you want the real thing, use Schevana.

It is a Lisp Machine-style desktop that lives inside one window. Windows,
colors, keys and apps are live Racket values: inspect them, redefine them and
break them from a REPL that runs inside the world it changes.


