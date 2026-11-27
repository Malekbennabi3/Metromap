
<!-- badges: start -->

[![R-CMD-check](https://github.com/Malekbennabi3/metromap/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Malekbennabi3/metromap/actions/workflows/R-CMD-check.yaml)
[![R-CMD-check](https://github.com/Malekbennabi3/metromap/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/Malekbennabi3/metromap/actions/workflows/check-standard.yaml)
[![Status:
development](https://img.shields.io/badge/Status-development-orange.svg)](https://github.com/Malekbennabi3/metromap)
[![License:
MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

# metromap

`metromap` creates publication-ready, RATP / London Underground-style
metro maps with `ggplot2` from simple named lists or `data.frame`s. It
is ideal for visualizing metabolic pathways, bioinformatics pipelines,
business workflows, and transit networks.

## Key Features

- **Flexible input**: accepts a named `list` of character vectors, or a
  `data.frame` / `tibble` with `line`, `station`, and optional `order`,
  `type`, `color`, `badge` columns.
- **Combinable orientations**: `"horizontal"`, `"vertical"`,
  `"diagonal"` (with a customizable `angle`), `"circular"`, or
  `"hybrid"` — including per-line topologies via a named vector.
- **Automatic shared corridors**: consecutive stations shared by several
  lines are drawn as parallel offset tracks with a single centered
  marker, so every line stays visible.
- **Visual hierarchy**: standard intermediate stations use white circles
  with a thin black border (`stroke`), while correspondences and termini
  use larger circles with a bold black border (`stroke * 2.8`).
- **nf-core-inspired palette**: the default 6-color palette (CC-BY 4.0)
  is exposed via `metromap_pal()` and the `scale_color_metromap()` /
  `scale_fill_metromap()` scales, with automatic interpolation beyond 6
  lines.
- **Fully `ggplot2`-native**: returns a standard `ggplot` object that
  composes with `+ scale_color_manual()`, `+ theme()`, `+ labs()`, and
  any other `ggplot2` extension.

## Installation

You can install the development version of `metromap` from GitHub:

``` r
# Using remotes
remotes::install_github("Malekbennabi3/metromap")

# Using pak
pak::pak("Malekbennabi3/metromap")
```

## Examples

All examples below are reproducible and were executed to generate the
figures.

### 1. Simple network from a list (two lines with a correspondence)

Two lines share the stations `Hub` and `Junction`; the shared corridor
is drawn as parallel tracks with a single centered marker at each shared
station, while the termini get bold correspondence circles.

``` r
library(metromap)

simple <- list(
  Line_A = c("West", "Hub", "Junction", "East"),
  Line_B = c("North", "Hub", "Junction", "South")
)

plot_metromap(
  simple,
  layout = "horizontal",
  title = "Two lines with a shared corridor"
)
```

![](man/figures/README-example1-1.png)<!-- -->

### 2. Hybrid network: horizontal, vertical, diagonal and circular lines

A single network combining four orientations: a horizontal trunk, a
vertical feeder, a diagonal branch at a custom `angle = 30`, and a
closed circular loop (e.g., a metabolic cycle).

``` r
hybrid <- list(
  Trunk    = c("Origin", "Crossroad", "Destination"),
  Feeder   = c("Top", "Crossroad", "Bottom"),
  Branch   = c("Crossroad", "Step_1", "Step_2", "Exit_East"),
  Cycle    = c("Crossroad", "C1", "C2", "C3", "C4")
)

plot_metromap(
  hybrid,
  layout = c(
    Trunk    = "horizontal",
    Feeder   = "vertical",
    Branch   = "diagonal",
    Cycle    = "circular"
  ),
  angle = 30,
  title = "Hybrid network: horizontal, vertical, diagonal and circular"
)
```

![](man/figures/README-example2-1.png)<!-- -->

### 3. Customization: colors, linewidths, sizes and `ggplot2` extensions

Colors, track thickness (`linewidth`), station size (`size`) and label
size (`text_size`) are first-class arguments; the returned object also
composes with standard `ggplot2` layers such as `theme()` and `labs()`.

``` r
library(ggplot2)

custom <- list(
  Alpha = c("Start", "Middle", "End_A"),
  Beta  = c("Start", "Middle", "End_B")
)

plot_metromap(
  custom,
  layout = "horizontal",
  colour = c(Alpha = "#3d95fd", Beta = "#FA6863"),
  linewidth = 5,
  size = 4.5,
  text_size = 4.2,
  title = "Customized metro map"
) +
  theme(
    plot.background = element_rect(fill = "#F8F9FA", color = NA),
    legend.position = "bottom"
  ) +
  labs(caption = "Generated with the R package metromap")
```

![](man/figures/README-example3-1.png)<!-- -->

## Argument reference: `plot_metromap()`

| Argument | Type | Default | Description |
|:---|:---|:---|:---|
| `data` | `data.frame` / named `list` | — | A `data.frame`/`tibble` (columns `line`, `station`, optional `order`, `type`, `color`, `badge`) or a named list of character vectors defining each line’s ordered stations. |
| `layout` | `character` | `"horizontal"` | Orientation/topology: `"horizontal"`, `"vertical"`, `"diagonal"`, `"circular"`, `"hybrid"`, or a named vector mapping line names to topologies. |
| `angle` | `numeric` | `45` | Angle in degrees used when `layout = "diagonal"`. |
| `label_angle` | `numeric` | `NULL` | Label angle in degrees; when `NULL`, selected automatically per orientation (radial around circles). |
| `colour` / `color` | `character` | `metromap_pal()` | Line colors, named by line name or unnamed of sufficient length. |
| `linewidth` | `numeric` | `4` | Track thickness passed to `geom_path()`. |
| `size` | `numeric` | `3.5` | Point size of standard intermediate stations (hubs scale automatically). |
| `stroke` | `numeric` | `0.8` | Black border thickness of standard stations (hubs scale automatically). |
| `text_size` | `numeric` | `3.8` | Font size of station labels. |
| `family` | `character` | `""` | Font family for station labels. |
| `nudge_label` | `numeric` | `0.25` | Offset between a station center and the start of its label. |
| `expand` | `numeric` | `0.25` | Multiplicative expansion factor on both continuous scales. |
| `title`, `subtitle`, `caption` | `character` | `NULL` | Plot labels passed to `ggplot2::labs()`. |
| `parallel_offset` | `numeric` | `0.14` | Perpendicular separation between parallel shared lines. |
| `station_style` | `character` | `"bordered"` | Style of non-hub stations: `"bordered"`, `"solid"`, or `"auto"`. |
| `cycle_start` | `character` / `TRUE` | `NULL` | Stations highlighted with a double concentric circle (`TRUE` = first station of each circular line). |
| `badges` | named `character` | `NULL` | Rounded pill annotations mapped to station names. |
| `badge_size` | `numeric` | `2.8` | Text size of badges. |
| `circle_radius` | `numeric` | `NULL` | Radius for circular lines; computed automatically when `NULL`. |
| `bend_style` | `character` | `"orthogonal"` | Corner geometry: `"orthogonal"` (90°) or `"octilinear"` (45° chamfered). |
| `show_legend` | `logical` | `NULL` | Show the line legend (`NULL` = automatic: shown for multiple lines). |

## Credits

The default color palette and metro map styling conventions are inspired
by the [nf-core](https://nf-co.re/) metro map components (CC-BY 4.0).
Colors by James A. Fellows Yates, Maxime Garcia, and Louis Le Nézet.

## License

`metromap` is licensed under the MIT License — see the
[LICENSE](LICENSE) file for details.
