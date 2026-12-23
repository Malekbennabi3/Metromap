# metromap 0.1.0

* Initial CRAN release.
* Added `plot_metromap()` (and alias `metromap()`) to render RATP / London Underground-style metro map diagrams with `ggplot2` from named lists or data frames.
* Added `compute_metromap_layout()` supporting `"horizontal"` (alias `"linear"`), `"vertical"`, `"diagonal"`, `"circular"`, `"chord"`, and `"hybrid"` topologies, automatic parallel track offsets, hub/terminus detection, orthogonal or octilinear bends, radial/angled station labels, and pill badges.
* Added `metromap_pal()`, `scale_color_metromap()`, `scale_colour_metromap()`, and `scale_fill_metromap()` using the 6-color nf-core-inspired palette (CC-BY 4.0) with automatic interpolation.
* Added introductory vignette (`vignettes/metromap-intro.Rmd`) and `testthat` unit test suite.
