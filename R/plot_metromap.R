#' Plot a Metro-Style Diagram of Pathways, Pipelines, or Processes
#'
#' Renders a sequence of interconnected steps (such as metabolic pathways,
#' bioinformatics pipelines, business workflows, or transit lines) as a clean
#' RATP / London Underground-style metro map built with \code{ggplot2}, using
#' parameter conventions familiar to \code{ggplot2} users.
#'
#' @param data A \code{data.frame} or \code{tibble} (with columns \code{line},
#'   \code{station}, and optionally \code{order}, \code{type}, \code{color},
#'   \code{badge}) or a named \code{list} of character vectors defining each
#'   line's ordered stations.
#' @param layout Default orientation or topology: \code{"horizontal"}
#'   (default), \code{"vertical"}, \code{"diagonal"}, \code{"circular"},
#'   \code{"hybrid"} (auto-detects cycles, chords, and horizontal trunks), or a
#'   named character vector mapping individual line names to topologies.
#' @param angle Numeric angle in degrees used when \code{layout = "diagonal"}
#'   (default \code{45}).
#' @param label_angle Optional numeric angle in degrees for station labels.
#'   When \code{NULL} (default), selected automatically based on line
#'   orientation (\code{45} on horizontal lines, \code{0} on vertical or
#'   diagonal lines, radial around circles).
#' @param colour Optional character vector of line colors (named by line name,
#'   or unnamed of length at least equal to the number of lines). Defaults to
#'   \code{\link{metromap_pal}()}.
#' @param color Alias for \code{colour}. Ignored if \code{colour} is provided.
#' @param linewidth Numeric line thickness passed to
#'   \code{\link[ggplot2]{geom_path}} (default \code{4}).
#' @param size Numeric point size for standard intermediate stations
#'   (default \code{3.5}). Correspondences and termini scale automatically
#'   (\code{size * 1.6}).
#' @param stroke Numeric black border thickness for standard intermediate
#'   stations (default \code{0.8}). Correspondences and termini scale
#'   automatically (\code{stroke * 2.8}).
#' @param text_size Numeric font size for station text labels (default
#'   \code{3.8}), mapped to the \code{size} aesthetic of
#'   \code{\link[ggplot2]{geom_text}}.
#' @param family Font family for station labels (default \code{""}, e.g.,
#'   \code{"sans"} or \code{"Maven Pro"}).
#' @param nudge_label Numeric offset distance between the center of a station
#'   and the start of its text label (default \code{0.25}).
#' @param expand Numeric multiplicative expansion factor passed to
#'   \code{\link[ggplot2]{expansion}} on both X and Y continuous scales
#'   (default \code{0.25}).
#' @param title,subtitle,caption Optional character strings passed to
#'   \code{\link[ggplot2]{labs}}.
#' @param parallel_offset Numeric perpendicular separation between parallel
#'   lines sharing consecutive stations (default \code{0.14}).
#' @param station_style Visual style for non-hub intermediate stations:
#'   \code{"bordered"} (default: white circle with thin black border centered on
#'   each single or parallel-track station), \code{"solid"} (white dot), or
#'   \code{"auto"}.
#' @param cycle_start Optional character vector of station names to highlight
#'   with a double concentric black circle, or \code{TRUE} to highlight the
#'   first station of each circular line. Default \code{NULL}.
#' @param badges Optional named character vector mapping station names to
#'   rounded pill annotations (e.g., \code{c(Raw = "fastq", Align = "bam")}).
#' @param badge_size Numeric text size for file/step badges (default \code{2.8}).
#' @param circle_radius Optional numeric radius for circular lines. When
#'   \code{NULL} (default), computed automatically.
#' @param bend_style Corner geometry for lane switches:
#'   \code{"orthogonal"} (90-degree turns, default) or \code{"octilinear"}
#'   (45-degree chamfered turns).
#' @param show_legend Logical; whether to display the line color legend
#'   (default \code{TRUE} when there are multiple lines, \code{FALSE} for a
#'   single line).
#'
#' @return A \code{\link[ggplot2]{ggplot}} object that can be further
#'   customized with standard \code{ggplot2} layers.
#'
#' @details
#' Visual rules implemented by \code{plot_metromap()}:
#' \itemize{
#'   \item Shared consecutive edges are automatically separated perpendicularly
#'     using unit normal vectors so every line remains visible side-by-side,
#'     while each shared station renders a single centered marker straddling
#'     the parallel lines.
#'   \item Standard intermediate stations use white circles with a thin black
#'     border (\code{stroke}), whereas correspondences (junctions or
#'     bifurcations between lines) and termini use large white circles with a
#'     bold black border (\code{stroke * 2.8}).
#'   \item Circular cycles are interpolated at >= 720 points with explicit loop
#'     closure and \code{coord_fixed(ratio = 1, clip = "off")}. For crisp
#'     anti-aliased or vector export, render with \code{ragg::agg_png()},
#'     \code{svglite::svglite()}, or \code{ggplot2::ggsave(..., type = "cairo")}.
#'   \item Default line colors use \code{\link{metromap_pal}()}, inspired by
#'     nf-core metro map components (CC-BY 4.0).
#' }
#'
#' @export
#' @examples
#' # 1. Hybrid metabolic network: Glycolysis + Krebs Cycle + Glyoxylate Shunt
#' pathways <- list(
#'   `Anaerobic Glycolysis` = c(
#'     "Glucose", "Glucose-6-P", "Fructose-6-P", "Fructose-1,6-bisP",
#'     "Glyceraldehyde-3-P", "1,3-Bisphosphoglycerate", "3-Phosphoglycerate",
#'     "2-Phosphoglycerate", "Phosphoenolpyruvate", "Pyruvate", "Lactate"
#'   ),
#'   `Aerobic Glycolysis` = c(
#'     "Glucose", "Glucose-6-P", "Fructose-6-P", "Fructose-1,6-bisP",
#'     "Glyceraldehyde-3-P", "1,3-Bisphosphoglycerate", "3-Phosphoglycerate",
#'     "2-Phosphoglycerate", "Phosphoenolpyruvate", "Pyruvate",
#'     "Acetyl-CoA", "Citrate"
#'   ),
#'   `Krebs Cycle` = c(
#'     "Oxaloacetate", "Citrate", "Isocitrate", "alpha-Ketoglutarate",
#'     "Succinyl-CoA", "Succinate", "Fumarate", "Malate"
#'   ),
#'   `Glyoxylate Shunt` = c("Isocitrate", "Glyoxylate", "Malate")
#' )
#'
#' p <- plot_metromap(
#'   pathways,
#'   layout = "hybrid",
#'   colour = c(
#'     `Anaerobic Glycolysis` = "#9D26F0",
#'     `Aerobic Glycolysis` = "#006400",
#'     `Krebs Cycle` = "#EE0000",
#'     `Glyoxylate Shunt` = "#FFA500"
#'   ),
#'   title = "Central Carbon Metabolism"
#' )
#' p
#'
#' # 2. Diagonal 30-degree metro line
#' transit <- list(
#'   Express = c("Northgate", "Central", "Midtown", "Harbor")
#' )
#' plot_metromap(transit, layout = "diagonal", angle = 30)
#'
#' # Recommended anti-aliased export (run interactively):
#' \dontrun{
#' ggplot2::ggsave("metromap.png", p, width = 11, height = 7, dpi = 300,
#'                 device = ragg::agg_png)
#' ggplot2::ggsave("metromap.svg", p, width = 11, height = 7)
#' }
plot_metromap <- function(
    data,
    layout = "horizontal",
    angle = 45,
    label_angle = NULL,
    colour = NULL,
    color = NULL,
    linewidth = 4,
    size = 3.5,
    stroke = 0.8,
    text_size = 3.8,
    family = "",
    nudge_label = 0.25,
    expand = 0.25,
    title = NULL,
    subtitle = NULL,
    caption = NULL,
    parallel_offset = 0.14,
    station_style = c("bordered", "solid", "auto"),
    cycle_start = NULL,
    badges = NULL,
    badge_size = 2.8,
    circle_radius = NULL,
    bend_style = c("orthogonal", "octilinear"),
    show_legend = NULL) {
  station_style <- match.arg(station_style)
  bend_style <- match.arg(bend_style)

  if (!is.numeric(linewidth) || length(linewidth) != 1L || is.na(linewidth) || linewidth <= 0) {
    rlang::abort("`linewidth` must be a single positive numeric value.")
  }
  if (!is.numeric(size) || length(size) != 1L || is.na(size) || size <= 0) {
    rlang::abort("`size` must be a single positive numeric value.")
  }
  if (!is.numeric(stroke) || length(stroke) != 1L || is.na(stroke) || stroke < 0) {
    rlang::abort("`stroke` must be a non-negative numeric value.")
  }
  if (!is.numeric(expand) || length(expand) != 1L || is.na(expand) || expand < 0) {
    rlang::abort("`expand` must be a non-negative numeric value.")
  }

  resolved_colour <- if (!is.null(colour)) colour else color
  hub_size <- size * 1.6
  hub_stroke <- stroke * 2.8

  lay <- compute_metromap_layout(
    data = data,
    layout = layout,
    angle = angle,
    label_angle = label_angle,
    nudge_label = nudge_label,
    parallel_offset = parallel_offset,
    size = size,
    linewidth = linewidth,
    circle_radius = circle_radius,
    bend_style = bend_style,
    cycle_start = cycle_start,
    badges = badges
  )

  lines <- lay$lines
  line_colors <- resolve_line_colors(lines, lay$data, colors = resolved_colour)
  if (is.null(show_legend)) {
    show_legend <- length(lines) > 1L
  }

  segs <- lay$segments
  segs$line <- factor(segs$line, levels = lines)
  segs_closed <- segs[segs$is_closed_circle, , drop = FALSE]
  segs_open <- segs[!segs$is_closed_circle, , drop = FALSE]

  # Defensive station deduplication: 1 centered marker per unique station
  st_df <- lay$stations |>
    dplyr::group_by(.data$station, .data$role, .data$icon_type, .data$is_isolated) |>
    dplyr::summarise(
      x = mean(.data$x),
      y = mean(.data$y),
      line = .data$line[1L],
      n_lines = .data$n_lines[1L],
      .groups = "drop"
    )

  std_df <- st_df[st_df$role == "standard", , drop = FALSE]
  hub_df <- st_df[st_df$role == "hub", , drop = FALSE]

  hub_plain <- hub_df[hub_df$icon_type == "hub", , drop = FALSE]
  hub_double <- hub_df[hub_df$icon_type %in% c("cycle_start", "double"), , drop = FALSE]
  hub_triple <- hub_df[hub_df$icon_type == "triple", , drop = FALSE]

  p <- ggplot2::ggplot()

  # Smooth closed circular loops (polygon with fill = NA prevents closure seam)
  if (nrow(segs_closed) > 0L) {
    poly_df <- segs_closed |>
      dplyr::group_by(.data$line, .data$seg_group) |>
      dplyr::filter(dplyr::row_number() < dplyr::n()) |>
      dplyr::ungroup()
    p <- p + ggplot2::geom_polygon(
      data = poly_df,
      mapping = ggplot2::aes(
        x = .data$x,
        y = .data$y,
        group = interaction(.data$line, .data$seg_group),
        color = .data$line
      ),
      fill = NA,
      linewidth = linewidth,
      linejoin = "round",
      key_glyph = ggplot2::draw_key_path,
      show.legend = show_legend
    )
  }

  # Open linear / vertical / diagonal / chord segments
  if (nrow(segs_open) > 0L) {
    p <- p + ggplot2::geom_path(
      data = segs_open,
      mapping = ggplot2::aes(
        x = .data$x,
        y = .data$y,
        group = interaction(.data$line, .data$seg_group),
        color = .data$line
      ),
      linewidth = linewidth,
      lineend = "round",
      linejoin = "round",
      show.legend = show_legend
    )
  }

  # Standard intermediate stations (white circle with thin black border)
  if (nrow(std_df) > 0L) {
    use_bordered <- (station_style == "bordered") ||
      (station_style == "auto" && all(std_df$is_isolated))
    if (use_bordered) {
      p <- p + ggplot2::geom_point(
        data = std_df,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 21,
        size = size,
        stroke = stroke,
        fill = "white",
        color = "black",
        show.legend = FALSE
      )
    } else {
      p <- p + ggplot2::geom_point(
        data = std_df,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 16,
        size = size * 0.72,
        color = "white",
        show.legend = FALSE
      )
    }
  }

  # Correspondences & termini (large white circle, bold black border)
  if (nrow(hub_plain) > 0L) {
    p <- p + ggplot2::geom_point(
      data = hub_plain,
      mapping = ggplot2::aes(x = .data$x, y = .data$y),
      shape = 21,
      size = hub_size,
      stroke = hub_stroke,
      fill = "white",
      color = "black",
      show.legend = FALSE
    )
  }

  # Double concentric circle (cycle_start or explicit double icon)
  if (nrow(hub_double) > 0L) {
    p <- p +
      ggplot2::geom_point(
        data = hub_double,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 21,
        size = hub_size + 2.0,
        stroke = hub_stroke * 0.8,
        fill = "white",
        color = "black",
        show.legend = FALSE
      ) +
      ggplot2::geom_point(
        data = hub_double,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 21,
        size = hub_size * 0.65,
        stroke = hub_stroke * 0.8,
        fill = "white",
        color = "black",
        show.legend = FALSE
      )
  }

  # Triple concentric circle (explicit triple icon)
  if (nrow(hub_triple) > 0L) {
    p <- p +
      ggplot2::geom_point(
        data = hub_triple,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 21,
        size = hub_size + 3.4,
        stroke = hub_stroke * 0.72,
        fill = "white",
        color = "black",
        show.legend = FALSE
      ) +
      ggplot2::geom_point(
        data = hub_triple,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 21,
        size = hub_size + 0.8,
        stroke = hub_stroke * 0.72,
        fill = "white",
        color = "black",
        show.legend = FALSE
      ) +
      ggplot2::geom_point(
        data = hub_triple,
        mapping = ggplot2::aes(x = .data$x, y = .data$y),
        shape = 21,
        size = max(1.8, hub_size * 0.46),
        stroke = hub_stroke * 0.72,
        fill = "white",
        color = "black",
        show.legend = FALSE
      )
  }

  # Station labels
  lbl_df <- lay$labels
  p <- p + ggplot2::geom_text(
    data = lbl_df,
    mapping = ggplot2::aes(
      x = .data$x,
      y = .data$y,
      label = .data$station,
      angle = .data$angle,
      hjust = .data$hjust,
      vjust = .data$vjust
    ),
    size = text_size,
    family = family,
    fontface = "bold",
    color = "#111111",
    show.legend = FALSE
  )

  # Optional file/step rounded pill badges
  if (nrow(lay$badges) > 0L) {
    p <- p + ggplot2::geom_label(
      data = lay$badges,
      mapping = ggplot2::aes(
        x = .data$x,
        y = .data$y,
        label = .data$badge
      ),
      size = badge_size,
      family = family,
      fontface = "bold",
      fill = "white",
      color = "#222222",
      border.colour = "#333333",
      linewidth = 0.35,
      label.r = grid::unit(0.45, "lines"),
      label.padding = grid::unit(0.22, "lines"),
      show.legend = FALSE
    )
  }

  # Invisible bounds helper ensuring rotated/radial text tips are included before expansion
  text_bounds <- estimate_label_bounds(lbl_df, text_size = text_size)
  if (nrow(text_bounds) > 0L) {
    bounds_df <- data.frame(
      x = c(min(text_bounds$x_text_min), max(text_bounds$x_text_max)),
      y = c(min(text_bounds$y_text_min), max(text_bounds$y_text_max))
    )
    p <- p + ggplot2::geom_blank(
      data = bounds_df,
      mapping = ggplot2::aes(x = .data$x, y = .data$y),
      inherit.aes = FALSE,
      show.legend = FALSE
    )
  }

  p +
    ggplot2::scale_color_manual(values = line_colors, drop = FALSE) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = expand)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = expand)) +
    ggplot2::coord_fixed(ratio = 1, clip = "off") +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      color = "Line"
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(
        face = "bold",
        hjust = 0.5,
        margin = ggplot2::margin(t = 8, b = 14)
      ),
      plot.subtitle = ggplot2::element_text(
        hjust = 0.5,
        margin = ggplot2::margin(b = 10)
      ),
      plot.caption = ggplot2::element_text(
        hjust = 1,
        margin = ggplot2::margin(t = 10)
      ),
      legend.position = if (show_legend) "bottom" else "none",
      legend.title = ggplot2::element_text(face = "bold", size = 10),
      legend.text = ggplot2::element_text(size = 9),
      plot.margin = ggplot2::margin(t = 35, r = 65, b = 35, l = 65, unit = "pt")
    )
}

#' Estimate projected bounding boxes of rotated and radial text labels
#' @noRd
estimate_label_bounds <- function(lbl_df, text_size = 3.8) {
  if (nrow(lbl_df) == 0L) {
    return(data.frame(
      x_text_min = numeric(0),
      x_text_max = numeric(0),
      y_text_min = numeric(0),
      y_text_max = numeric(0)
    ))
  }
  scale_f <- text_size / 3.8
  char_w <- 0.22 * scale_f
  char_h <- 0.50 * scale_f
  n_lbl <- nrow(lbl_df)
  x_min <- numeric(n_lbl)
  x_max <- numeric(n_lbl)
  y_min <- numeric(n_lbl)
  y_max <- numeric(n_lbl)

  for (i in seq_len(n_lbl)) {
    txt <- as.character(lbl_df$station[i])
    n_ch <- if (is.na(txt)) 0L else nchar(txt, type = "width")
    w <- n_ch * char_w
    rad <- lbl_df$angle[i] * pi / 180
    hj <- lbl_df$hjust[i]
    vj <- lbl_df$vjust[i]

    dx0 <- -hj * w
    dx1 <- (1 - hj) * w
    dy0 <- -vj * char_h
    dy1 <- (1 - vj) * char_h

    corners_x <- c(dx0, dx1, dx1, dx0)
    corners_y <- c(dy0, dy0, dy1, dy1)
    rot_x <- lbl_df$x[i] + corners_x * cos(rad) - corners_y * sin(rad)
    rot_y <- lbl_df$y[i] + corners_x * sin(rad) + corners_y * cos(rad)

    x_min[i] <- min(rot_x)
    x_max[i] <- max(rot_x)
    y_min[i] <- min(rot_y)
    y_max[i] <- max(rot_y)
  }

  data.frame(
    x_text_min = x_min,
    x_text_max = x_max,
    y_text_min = y_min,
    y_text_max = y_max
  )
}

#' @rdname plot_metromap
#' @export
metromap <- plot_metromap
