# Credits

Racket World is a simple port to Racket of
[Schevana](https://github.com/paveluv/Schevana) (MIT, copyright (c) 2026
Pavel Uvarov), a desktop written in Chez Scheme.

Schevana's authors, whose work this is based on:

- **Pavel Uvarov** ([paveluv](https://github.com/paveluv))
- **Eduardo Cavazos** ([dharmatech](https://github.com/dharmatech))

What comes from where:

- The design, the API's names and meanings, and the apps are Schevana's.
- The palettes' colors (`looks/palettes.rkt`) are Schevana's.
- Styles (`looks/styles.rkt`), the clock and some icons are translated from
  Schevana's. Genera, Interlisp and OPEN LOOK are simplified, with system
  fonts in place of the originals' bitmap fonts.
- Boids and Springies follow Schevana's demos, which were ported from Eduardo
  Cavazos's [Boids in Niva](https://github.com/dharmatech/boids-niva) (MIT)
  and Springies in [Agave](https://github.com/dharmatech/agave) (Apache 2.0).
  Behind those are Craig Reynolds' flocking model (1987) and Douglas
  DeCarlo's XSpringies. The code here is simplified.
