#' Compute Metro Map Geometric Layout
#'
#' Computes 2D coordinates, parallel-line normal offsets, hub/terminus roles,
#' and smart label positions for a metro map dataset.
#'
#' @param data A \code{data.frame} or \code{tibble} (columns \code{line},
#'   \code{station}, optional \code{order}, \code{type}, \code{color},
#'   \code{badge}) or a named \code{list} of character vectors.
#' @param layout Default topology/orientation (\code{"horizontal"};
#'   \code{"linear"} is accepted as an alias, \code{"vertical"},
#'   \code{"diagonal"}, \code{"circular"}, \code{"hybrid"}),
#'   or a named character vector mapping line names to topologies.
#' @param angle Numeric angle in degrees used when \code{layout = "diagonal"}
#'   (default \code{45}).
#' @param label_angle Optional numeric angle in degrees for station labels.
#'   When \code{NULL} (default), selected automatically by line orientation
#'   (\code{45} on horizontal lines, \code{0} on vertical or diagonal lines,
#'   radial around circles).
#' @param nudge_label Numeric offset distance between the station center and
#'   the start of its text label (default \code{0.25}).
#' @param parallel_offset Numeric perpendicular separation between parallel
#'   lines sharing consecutive stations (default \code{0.14}).
#' @param size Numeric point size for standard stations, used to guarantee
#'   adequate label clearance around markers (default \code{3.5}).
#' @param linewidth Numeric line thickness, used to guarantee label clearance
#'   around thick tracks (default \code{4}).
#' @param circle_radius Optional numeric radius for circular loops. If
#'   \code{NULL} (default), computed automatically from the number of stations
#'   on the cycle.
#' @param bend_style Corner geometry for lane switches:
#'   \code{"orthogonal"} (90-degree metro turns, default) or
#'   \code{"octilinear"} (45-degree chamfered turns).
#' @param cycle_start Optional character vector of station names to mark as
#'   cycle start points (double concentric circle), or \code{TRUE} to mark the
#'   first station of every circular line automatically. Default \code{NULL}.
#' @param badges Optional named character vector mapping station names to
#'   badge labels (e.g., \code{c(Input = "fastq", Align = "bam")}).
#'
#' @return A list of class \code{"metromap_layout"} with elements:
#' \describe{
#'   \item{segments}{Data frame of path vertices (\code{line}, \code{seg_group},
#'     \code{x}, \code{y}, \code{is_closed_circle}).}
#'   \item{stations}{Data frame of deduplicated station markers (\code{station},
#'     \code{line}, \code{x}, \code{y}, \code{role}, \code{icon_type},
#'     \code{n_lines}, \code{is_isolated}).}
#'   \item{labels}{Data frame of smart-placed station labels (\code{station},
#'     \code{x}, \code{y}, \code{angle}, \code{hjust}, \code{vjust}).}
#'   \item{badges}{Data frame of file/step badges (\code{station}, \code{badge},
#'     \code{x}, \code{y}).}
#'   \item{lines}{Character vector of line names in display order.}
#'   \item{line_layouts}{Named character vector of resolved line topologies.}
#'   \item{data}{Normalized input \code{data.frame} used to compute the layout.}
#' }
#'
#' @export
#' @examples
#' pathways <- list(
#'   Glycolyse = c("Glucose", "G6P", "Pyruvate", "Lactate"),
#'   Krebs = c("Citrate", "Isocitrate", "Succinate", "Malate", "Oxaloacetate")
#' )
#' lay <- compute_metromap_layout(
#'   pathways,
#'   layout = c(Glycolyse = "horizontal", Krebs = "circular")
#' )
#' names(lay)
compute_metromap_layout <- function(
    data,
    layout = "horizontal",
    angle = 45,
    label_angle = NULL,
    nudge_label = 0.25,
    parallel_offset = 0.14,
    size = 3.5,
    linewidth = 4,
    circle_radius = NULL,
    bend_style = c("orthogonal", "octilinear"),
    cycle_start = NULL,
    badges = NULL) {
  bend_style <- match.arg(bend_style)
  if (!is.numeric(angle) || length(angle) != 1L || is.na(angle)) {
    rlang::abort("`angle` must be a single numeric value (degrees).")
  }
  if (!is.null(label_angle) && (!is.numeric(label_angle) ||
      length(label_angle) != 1L || is.na(label_angle))) {
    rlang::abort("`label_angle` must be NULL or a single numeric value.")
  }
  if (!is.numeric(nudge_label) || length(nudge_label) != 1L ||
      is.na(nudge_label) || nudge_label < 0) {
    rlang::abort("`nudge_label` must be a non-negative numeric value.")
  }
  if (!is.numeric(parallel_offset) || length(parallel_offset) != 1L ||
      is.na(parallel_offset) || parallel_offset < 0) {
    rlang::abort("`parallel_offset` must be a non-negative numeric value.")
  }
  if (!is.null(circle_radius) && (!is.numeric(circle_radius) ||
      length(circle_radius) != 1L || is.na(circle_radius) || circle_radius <= 0)) {
    rlang::abort("`circle_radius` must be a positive numeric value or NULL.")
  }

  raw_df <- normalize_metromap_data(data)
  lines <- unique(raw_df$line)
  topo <- resolve_line_layouts(lines, raw_df, layout = layout)
  df <- topo$clean_df
  line_layouts <- topo$line_layouts

  # Any non-circular line whose BOTH endpoints lie on the same cycle is a chord
  circ_lines <- names(line_layouts)[line_layouts == "circular"]
  if (length(circ_lines) > 0L) {
    for (ln in setdiff(lines, circ_lines)) {
      st <- df$station[df$line == ln]
      for (cl in circ_lines) {
        cl_st <- df$station[df$line == cl]
        if (length(st) >= 2L && st[1L] %in% cl_st && st[length(st)] %in% cl_st &&
            !identical(st[1L], st[length(st)])) {
          line_layouts[ln] <- "chord"
          break
        }
      }
    }
  }

  if (!is.null(badges)) {
    if (!is.character(badges) || is.null(names(badges))) {
      rlang::abort("`badges` must be a named character vector keyed by station name.")
    }
    idx <- match(df$station, names(badges))
    has_ext <- !is.na(idx)
    df$badge[has_ext] <- ifelse(
      is.na(df$badge[has_ext]) | !nzchar(trimws(df$badge[has_ext])),
      badges[idx[has_ext]],
      df$badge[has_ext]
    )
  }

  station_meta <- compute_station_metadata(df, lines, line_layouts, cycle_start)

  geom <- route_network_geometry(
    df = df,
    lines = lines,
    line_layouts = line_layouts,
    angle = angle,
    circle_radius = circle_radius,
    bend_style = bend_style
  )

  offset_res <- apply_parallel_offsets(
    raw_paths = geom$raw_paths,
    station_coords = geom$station_coords,
    station_meta = station_meta,
    lines = lines,
    parallel_offset = parallel_offset
  )

  stations_df <- build_station_layer(
    df = df,
    station_coords = geom$station_coords,
    station_meta = station_meta,
    line_station_offsets = offset_res$line_station_offsets,
    lines = lines
  )

  label_res <- compute_label_positions(
    station_coords = geom$station_coords,
    station_meta = station_meta,
    raw_paths = geom$raw_paths,
    circle_info = geom$circle_info,
    df = df,
    lines = lines,
    line_layouts = line_layouts,
    angle = angle,
    label_angle = label_angle,
    nudge_label = nudge_label,
    parallel_offset = parallel_offset,
    size = size,
    linewidth = linewidth
  )

  structure(
    list(
      segments = offset_res$segments,
      stations = stations_df,
      labels = label_res$labels,
      badges = label_res$badges,
      lines = lines,
      line_layouts = line_layouts,
      data = df
    ),
    class = "metromap_layout"
  )
}

#' Summarize station degree, termini, and icon roles
#' @noRd
compute_station_metadata <- function(df, lines, line_layouts, cycle_start) {
  all_stations <- unique(df$station)
  n_lines_map <- df |>
    dplyr::group_by(.data$station) |>
    dplyr::summarise(n_lines = dplyr::n_distinct(.data$line), .groups = "drop")

  termini_vec <- character(0)
  for (ln in lines) {
    if (line_layouts[ln] != "circular") {
      st <- df$station[df$line == ln]
      termini_vec <- c(termini_vec, st[1L], st[length(st)])
    }
  }
  termini_vec <- unique(termini_vec)

  cycle_starts <- character(0)
  if (isTRUE(cycle_start)) {
    for (ln in lines[line_layouts == "circular"]) {
      st <- df$station[df$line == ln]
      cycle_starts <- c(cycle_starts, st[1L])
    }
  } else if (is.character(cycle_start)) {
    cycle_starts <- cycle_start
  }
  explicit_cs <- df$station[!is.na(df$type) & tolower(df$type) == "cycle_start"]
  cycle_starts <- unique(c(cycle_starts, explicit_cs))

  explicit_type <- stats::setNames(rep(NA_character_, length(all_stations)), all_stations)
  type_rows <- df[!is.na(df$type) & nzchar(trimws(df$type)), , drop = FALSE]
  if (nrow(type_rows) > 0L) {
    for (i in seq_len(nrow(type_rows))) {
      explicit_type[type_rows$station[i]] <- tolower(trimws(type_rows$type[i]))
    }
  }

  neighbor_sigs <- lapply(all_stations, function(st) character(0))
  names(neighbor_sigs) <- all_stations

  for (ln in lines) {
    st_vec <- df$station[df$line == ln]
    m <- length(st_vec)
    is_circ <- identical(unname(line_layouts[ln]), "circular")
    for (k in seq_len(m)) {
      cur <- st_vec[k]
      prev_st <- if (k > 1L) st_vec[k - 1L] else if (is_circ) st_vec[m] else NA_character_
      next_st <- if (k < m) st_vec[k + 1L] else if (is_circ) st_vec[1L] else NA_character_
      nbrs <- sort(stats::na.omit(c(prev_st, next_st)))
      sig <- paste(nbrs, collapse = "||")
      neighbor_sigs[[cur]] <- c(neighbor_sigs[[cur]], sig)
    }
  }

  is_junction_vec <- vapply(all_stations, function(st) {
    sigs <- neighbor_sigs[[st]]
    length(unique(sigs)) >= 2L
  }, logical(1))
  names(is_junction_vec) <- all_stations

  meta <- n_lines_map
  meta$is_terminus <- meta$station %in% termini_vec
  meta$is_cycle_start <- meta$station %in% cycle_starts
  meta$is_junction <- unname(is_junction_vec[meta$station])
  meta$is_hub <- meta$is_junction | meta$is_terminus
  meta$explicit_type <- explicit_type[meta$station]

  meta$icon_type <- vapply(seq_len(nrow(meta)), function(i) {
    et <- meta$explicit_type[i]
    if (!is.na(et) && et %in% c("double", "triple", "cycle_start", "hub", "terminus", "standard")) {
      if (et == "terminus") return("hub")
      return(et)
    }
    if (meta$is_cycle_start[i]) return("cycle_start")
    if (meta$is_hub[i]) return("hub")
    "standard"
  }, character(1))

  meta$is_hub <- meta$is_hub | meta$icon_type %in% c("hub", "cycle_start", "double", "triple")
  meta
}

#' Direction and normal basis vectors for an orientation primitive
#' @noRd
orientation_basis <- function(orientation, angle = 45) {
  if (orientation == "vertical") {
    list(d = c(0, -1), n = c(-1, 0))
  } else if (orientation == "diagonal") {
    rad <- angle * pi / 180
    list(d = c(cos(rad), sin(rad)), n = c(-sin(rad), cos(rad)))
  } else {
    # horizontal
    list(d = c(1, 0), n = c(0, 1))
  }
}

#' Route linear, vertical, diagonal, circular, and chord geometry into 2D
#' @noRd
route_network_geometry <- function(df, lines, line_layouts, angle, circle_radius, bend_style) {
  lin_modes <- c("horizontal", "vertical", "diagonal")
  lin_lines <- lines[line_layouts %in% lin_modes]
  circ_lines <- lines[line_layouts == "circular"]
  chord_lines <- lines[line_layouts == "chord"]

  circ_stations <- unique(df$station[df$line %in% circ_lines])
  station_coords <- list()
  circle_info <- list()
  raw_paths <- list()

  feeder_info <- list()
  for (ln in lin_lines) {
    st <- df$station[df$line == ln]
    hits <- which(st %in% circ_stations)
    if (length(hits) > 0L) {
      attach_idx <- hits[1L]
      feeder_info[[ln]] <- list(
        attach_station = st[attach_idx],
        attach_idx = attach_idx
      )
    }
  }

  tail_stations <- character(0)
  feeder_tails <- list()
  if (length(lin_lines) > 0L) {
    lin_non_tail_df <- df[df$line %in% lin_lines, , drop = FALSE]
    if (length(feeder_info) > 0L) {
      lin_counts <- table(lin_non_tail_df$station)
      for (ln in names(feeder_info)) {
        st <- df$station[df$line == ln]
        a_idx <- feeder_info[[ln]]$attach_idx
        hub_idx <- 1L
        if (a_idx > 1L) {
          for (k in seq(a_idx - 1L, 1L, by = -1L)) {
            if (lin_counts[st[k]] >= 2L || k == 1L) {
              hub_idx <- k
              break
            }
          }
          if (a_idx > hub_idx) {
            tail_vec <- st[(hub_idx + 1L):a_idx]
            tail_stations <- unique(c(tail_stations, tail_vec))
            feeder_tails[[ln]] <- list(
              hub_station = st[hub_idx],
              tail_stations = tail_vec,
              attach_station = st[a_idx]
            )
          }
        }
      }
    }

    active_lin_df <- lin_non_tail_df[!lin_non_tail_df$station %in% tail_stations, , drop = FALSE]
    if (nrow(active_lin_df) > 0L) {
      active_modes <- unique(unname(line_layouts[lin_lines]))
      if (length(active_modes) == 1L) {
        lin_coords <- layout_oriented_dag(
          active_lin_df,
          lin_lines,
          orientation = active_modes[1L],
          angle = angle
        )
        for (nm in names(lin_coords$station_coords)) {
          station_coords[[nm]] <- lin_coords$station_coords[[nm]]
        }
      } else {
        # Mixed orientations (e.g., horizontal + vertical + diagonal):
        # route primary-orientation lines as a DAG, then extend secondary-orientation lines
        primary_mode <- unname(line_layouts[lin_lines[1L]])
        primary_lines <- lin_lines[unname(line_layouts[lin_lines]) == primary_mode]
        prim_df <- active_lin_df[active_lin_df$line %in% primary_lines, , drop = FALSE]
        if (nrow(prim_df) > 0L) {
          lin_coords <- layout_oriented_dag(
            prim_df,
            primary_lines,
            orientation = primary_mode,
            angle = angle
          )
          for (nm in names(lin_coords$station_coords)) {
            station_coords[[nm]] <- lin_coords$station_coords[[nm]]
          }
        }
        sec_lines <- setdiff(lin_lines, primary_lines)
        for (ln in sec_lines) {
          st <- active_lin_df$station[active_lin_df$line == ln]
          if (length(st) == 0L) next
          basis <- orientation_basis(unname(line_layouts[ln]), angle = angle)
          placed_idx <- which(st %in% names(station_coords))
          if (length(placed_idx) > 0L) {
            anchor_idx <- placed_idx[length(placed_idx)]
            anchor_pt <- station_coords[[st[anchor_idx]]]
            for (k in seq_along(st)) {
              if (!st[k] %in% names(station_coords)) {
                station_coords[[st[k]]] <- anchor_pt + (k - anchor_idx) * basis$d
              }
            }
          } else {
            all_y <- if (length(station_coords) > 0L) vapply(station_coords, function(p) p[2L], numeric(1)) else 0
            origin <- c(0, min(all_y) - 2.0)
            for (k in seq_along(st)) {
              station_coords[[st[k]]] <- origin + (k - 1L) * basis$d
            }
          }
        }
      }
    }
  }

  if (length(circ_lines) > 0L) {
    circ_y_cursor <- 0
    for (ci in seq_along(circ_lines)) {
      cl <- circ_lines[ci]
      cl_st <- df$station[df$line == cl]
      m_st <- length(cl_st)
      r_val <- if (is.null(circle_radius)) max(2.2, (m_st / (2 * pi)) * 1.6) else circle_radius

      base_angles <- (pi / 2) - (2 * pi * (seq_len(m_st) - 1L) / m_st)

      delta_theta <- 0
      matched_chord <- NULL
      for (ch in chord_lines) {
        ch_st <- df$station[df$line == ch]
        if (ch_st[1L] %in% cl_st && ch_st[length(ch_st)] %in% cl_st) {
          matched_chord <- c(ch_st[1L], ch_st[length(ch_st)])
          break
        }
      }

      if (!is.null(matched_chord)) {
        i1 <- match(matched_chord[1L], cl_st)
        i2 <- match(matched_chord[2L], cl_st)
        fwd_dist <- (i2 - i1) %% m_st
        bwd_dist <- (i1 - i2) %% m_st
        if (fwd_dist <= bwd_dist) {
          mid_offset <- fwd_dist / 2
          mid_theta <- base_angles[i1] - (2 * pi * mid_offset / m_st)
        } else {
          mid_offset <- bwd_dist / 2
          mid_theta <- base_angles[i2] - (2 * pi * mid_offset / m_st)
        }
        delta_theta <- (pi / 2) - mid_theta
      } else {
        for (ft in feeder_tails) {
          if (ft$attach_station %in% cl_st) {
            ia <- match(ft$attach_station, cl_st)
            delta_theta <- (pi / 2) - base_angles[ia]
            break
          }
        }
      }

      angles_circ <- base_angles + delta_theta
      names(angles_circ) <- cl_st

      attached_ft <- NULL
      for (ft in feeder_tails) {
        if (ft$attach_station %in% cl_st && ft$hub_station %in% names(station_coords)) {
          attached_ft <- ft
          break
        }
      }

      if (!is.null(attached_ft)) {
        hub_pt <- station_coords[[attached_ft$hub_station]]
        theta_att <- angles_circ[attached_ft$attach_station]
        n_steps <- length(attached_ft$tail_stations)
        drop_dist <- max(1.5, n_steps * 1.25)
        cx <- hub_pt[1L] - r_val * cos(theta_att)
        cy <- (hub_pt[2L] - drop_dist) - r_val * sin(theta_att)
      } else if (length(station_coords) > 0L) {
        all_y <- vapply(station_coords, function(p) p[2L], numeric(1))
        all_x <- vapply(station_coords, function(p) p[1L], numeric(1))
        cx <- mean(range(all_x))
        cy <- min(all_y) - r_val - 2.0 - circ_y_cursor
        circ_y_cursor <- circ_y_cursor + 2 * r_val + 2.5
      } else {
        cx <- 0
        cy <- -circ_y_cursor
        circ_y_cursor <- circ_y_cursor + 2 * r_val + 2.5
      }

      circle_info[[cl]] <- list(cx = cx, cy = cy, r = r_val, angles = angles_circ)
      for (k in seq_len(m_st)) {
        st_name <- cl_st[k]
        station_coords[[st_name]] <- c(
          cx + r_val * cos(angles_circ[k]),
          cy + r_val * sin(angles_circ[k])
        )
      }

      raw_paths[[cl]] <- build_circular_path(cl, cl_st, cx, cy, r_val, angles_circ)
    }
  }

  for (ln in names(feeder_tails)) {
    ft <- feeder_tails[[ln]]
    if (ft$hub_station %in% names(station_coords) &&
        ft$attach_station %in% names(station_coords)) {
      p_start <- station_coords[[ft$hub_station]]
      p_end <- station_coords[[ft$attach_station]]
      tail_vec <- ft$tail_stations
      m_tail <- length(tail_vec)
      if (m_tail > 1L) {
        for (j in seq_len(m_tail - 1L)) {
          frac <- j / m_tail
          station_coords[[tail_vec[j]]] <- p_start + frac * (p_end - p_start)
        }
      }
    }
  }

  for (ch in chord_lines) {
    ch_st <- df$station[df$line == ch]
    p_start <- station_coords[[ch_st[1L]]]
    p_end <- station_coords[[ch_st[length(ch_st)]]]
    m_ch <- length(ch_st)
    if (m_ch > 2L && !is.null(p_start) && !is.null(p_end)) {
      for (j in 2:(m_ch - 1L)) {
        frac <- (j - 1L) / (m_ch - 1L)
        station_coords[[ch_st[j]]] <- p_start + frac * (p_end - p_start)
      }
    }
    raw_paths[[ch]] <- build_linear_path(
      ch, ch_st, station_coords,
      bend_style = "orthogonal",
      orientation = "horizontal",
      angle = angle
    )
  }

  for (ln in lin_lines) {
    ln_st <- df$station[df$line == ln]
    raw_paths[[ln]] <- build_linear_path(
      ln, ln_st, station_coords,
      bend_style = bend_style,
      orientation = unname(line_layouts[ln]),
      angle = angle
    )
  }

  list(
    station_coords = station_coords,
    raw_paths = raw_paths,
    circle_info = circle_info
  )
}

#' Compute topological ranks and parallel lanes along a chosen orientation basis
#' @noRd
layout_oriented_dag <- function(lin_df, lin_lines, orientation = "horizontal", angle = 45) {
  edges <- list()
  for (ln in lin_lines) {
    st <- lin_df$station[lin_df$line == ln]
    if (length(st) >= 2L) {
      for (i in seq_len(length(st) - 1L)) {
        edges[[length(edges) + 1L]] <- c(st[i], st[i + 1L])
      }
    }
  }

  all_st <- unique(lin_df$station)
  rank_pos <- stats::setNames(rep(0, length(all_st)), all_st)

  if (length(edges) > 0L) {
    for (iter in seq_len(length(all_st))) {
      changed <- FALSE
      for (e in edges) {
        u <- e[1L]
        v <- e[2L]
        if (rank_pos[v] < rank_pos[u] + 1) {
          rank_pos[v] <- rank_pos[u] + 1
          changed <- TRUE
        }
      }
      if (!changed) break
    }
  }

  line_lens <- vapply(lin_lines, function(ln) sum(lin_df$line == ln), integer(1))
  ordered_lines <- lin_lines[order(-line_lens)]

  lane_idx <- stats::setNames(rep(NA_real_, length(all_st)), all_st)
  occupied <- list()

  is_lane_free <- function(l_val, r_vals) {
    key <- as.character(l_val)
    if (!key %in% names(occupied)) return(TRUE)
    !any(r_vals %in% occupied[[key]])
  }

  reserve_lane <- function(l_val, r_vals) {
    key <- as.character(l_val)
    occupied[[key]] <<- unique(c(occupied[[key]], r_vals))
  }

  candidate_lanes <- function() {
    c(0, unlist(lapply(1:20, function(k) c(-k, k))))
  }

  primary <- ordered_lines[1L]
  p_st <- lin_df$station[lin_df$line == primary]
  lane_idx[p_st] <- 0
  reserve_lane(0, rank_pos[p_st])

  if (length(ordered_lines) > 1L) {
    for (ln in ordered_lines[-1L]) {
      st <- lin_df$station[lin_df$line == ln]
      unplaced <- st[is.na(lane_idx[st])]
      if (length(unplaced) > 0L) {
        ur <- rank_pos[unplaced]
        chosen_l <- 1
        for (cl in candidate_lanes()) {
          if (cl == 0) next
          if (is_lane_free(cl, ur)) {
            chosen_l <- cl
            break
          }
        }
        lane_idx[unplaced] <- chosen_l
        reserve_lane(chosen_l, ur)
      }
    }
  }

  basis <- orientation_basis(orientation, angle = angle)
  station_coords <- lapply(all_st, function(s) {
    unname(rank_pos[s]) * basis$d + unname(lane_idx[s]) * basis$n
  })
  names(station_coords) <- all_st
  list(station_coords = station_coords)
}

#' Build smooth circular arc vertices between consecutive stations
#' @noRd
build_circular_path <- function(line_name, cl_st, cx, cy, r_val, angles, n_arc = NULL) {
  m_st <- length(cl_st)
  if (is.null(n_arc)) {
    n_arc <- max(72L, as.integer(ceiling(720L / m_st)))
  }
  rows <- vector("list", m_st)
  for (i in seq_len(m_st)) {
    j <- if (i < m_st) i + 1L else 1L
    u <- cl_st[i]
    v <- cl_st[j]
    a1 <- angles[i]
    a2 <- angles[j]
    while (a2 >= a1) a2 <- a2 - 2 * pi
    while (a1 - a2 > 2 * pi) a2 <- a2 + 2 * pi
    thetas <- seq(a1, a2, length.out = n_arc + 1L)
    rows[[i]] <- data.frame(
      line = line_name,
      u = u,
      v = v,
      edge_key = paste(sort(c(u, v)), collapse = "||"),
      sub_idx = seq_along(thetas),
      x = cx + r_val * cos(thetas),
      y = cy + r_val * sin(thetas),
      nx = cos(thetas),
      ny = sin(thetas),
      is_arc = TRUE,
      stringsAsFactors = FALSE
    )
  }
  dplyr::bind_rows(rows)
}

#' Build straight, orthogonal, or octilinear segments between stations
#' @noRd
build_linear_path <- function(
    line_name,
    st,
    station_coords,
    bend_style = "orthogonal",
    orientation = "horizontal",
    angle = 45) {
  m_st <- length(st)
  rows <- vector("list", m_st - 1L)
  basis <- orientation_basis(orientation, angle = angle)

  for (i in seq_len(m_st - 1L)) {
    u <- st[i]
    v <- st[i + 1L]
    p1 <- station_coords[[u]]
    p2 <- station_coords[[v]]
    dx <- p2[1L] - p1[1L]
    dy <- p2[2L] - p1[2L]

    # Projection onto line's normal axis tells us if there is a lane shift
    lat_shift <- abs(dx * basis$n[1L] + dy * basis$n[2L])

    if (lat_shift < 1e-6 || abs(dx) < 1e-8 || abs(dy) < 1e-8) {
      # Direct straight segment along horizontal, vertical, or diagonal axis
      pts_x <- c(p1[1L], p2[1L])
      pts_y <- c(p1[2L], p2[2L])
    } else if (orientation == "diagonal") {
      # Diagonal lane transition: move diagonally along d, or straight connector
      proj_d <- dx * basis$d[1L] + dy * basis$d[2L]
      proj_n <- dx * basis$n[1L] + dy * basis$n[2L]
      if (abs(proj_d) < 1e-6) {
        pts_x <- c(p1[1L], p2[1L])
        pts_y <- c(p1[2L], p2[2L])
      } else {
        # Chamfered shift in the diagonal frame
        step_d <- min(abs(proj_n), 0.5 * abs(proj_d)) * sign(proj_d)
        mid_pt <- p1 + step_d * basis$d + proj_n * basis$n
        pts_x <- c(p1[1L], mid_pt[1L], p2[1L])
        pts_y <- c(p1[2L], mid_pt[2L], p2[2L])
      }
    } else if (orientation == "vertical") {
      if (bend_style == "octilinear") {
        chamfer <- min(abs(dx), 0.5 * abs(dy))
        sy_dir <- sign(dy)
        if (abs(p1[1L]) < abs(p2[1L])) {
          pts_x <- c(p1[1L], p2[1L], p2[1L])
          pts_y <- c(p1[2L], p1[2L] + sy_dir * chamfer, p2[2L])
        } else {
          pts_x <- c(p1[1L], p1[1L], p2[1L])
          pts_y <- c(p1[2L], p2[2L] - sy_dir * chamfer, p2[2L])
        }
      } else {
        if (abs(p1[1L]) <= abs(p2[1L])) {
          pts_x <- c(p1[1L], p2[1L], p2[1L])
          pts_y <- c(p1[2L], p1[2L], p2[2L])
        } else {
          pts_x <- c(p1[1L], p1[1L], p2[1L])
          pts_y <- c(p1[2L], p2[2L], p2[2L])
        }
      }
    } else if (bend_style == "octilinear") {
      chamfer <- min(abs(dy), 0.5 * abs(dx))
      sx <- sign(dx)
      if (abs(p1[2L]) < abs(p2[2L])) {
        pts_x <- c(p1[1L], p1[1L] + sx * chamfer, p2[1L])
        pts_y <- c(p1[2L], p2[2L], p2[2L])
      } else {
        pts_x <- c(p1[1L], p2[1L] - sx * chamfer, p2[1L])
        pts_y <- c(p1[2L], p1[2L], p2[2L])
      }
    } else {
      if (abs(p1[2L]) <= abs(p2[2L])) {
        pts_x <- c(p1[1L], p1[1L], p2[1L])
        pts_y <- c(p1[2L], p2[2L], p2[2L])
      } else {
        pts_x <- c(p1[1L], p2[1L], p2[1L])
        pts_y <- c(p1[2L], p1[2L], p2[2L])
      }
    }

    sub_rows <- vector("list", length(pts_x) - 1L)
    ek <- paste(sort(c(u, v)), collapse = "||")
    for (k in seq_len(length(pts_x) - 1L)) {
      sx1 <- pts_x[k]
      sy1 <- pts_y[k]
      sx2 <- pts_x[k + 1L]
      sy2 <- pts_y[k + 1L]
      vx <- sx2 - sx1
      vy <- sy2 - sy1
      len <- sqrt(vx^2 + vy^2)
      if (len < 1e-9) {
        nx <- 0
        ny <- 1
      } else {
        if (vx < -1e-8 || (abs(vx) <= 1e-8 && vy < 0)) {
          tx <- -vx / len
          ty <- -vy / len
        } else {
          tx <- vx / len
          ty <- vy / len
        }
        nx <- -ty
        ny <- tx
      }
      sub_rows[[k]] <- data.frame(
        line = line_name,
        u = u,
        v = v,
        edge_key = ek,
        sub_idx = c(1L, 2L),
        x = c(sx1, sx2),
        y = c(sy1, sy2),
        nx = c(nx, nx),
        ny = c(ny, ny),
        is_arc = FALSE,
        seg_sub = k,
        stringsAsFactors = FALSE
      )
    }
    rows[[i]] <- dplyr::bind_rows(sub_rows)
  }
  out <- dplyr::bind_rows(rows)
  out$seg_order <- seq_len(nrow(out))
  out
}

#' Offset shared consecutive segments perpendicularly by normal vectors
#' @noRd
apply_parallel_offsets <- function(raw_paths, station_coords, station_meta, lines, parallel_offset) {
  all_edges <- dplyr::bind_rows(raw_paths)

  edge_line_map <- all_edges |>
    dplyr::distinct(.data$edge_key, .data$line) |>
    dplyr::mutate(line_ord = match(.data$line, lines)) |>
    dplyr::arrange(.data$edge_key, .data$line_ord) |>
    dplyr::group_by(.data$edge_key) |>
    dplyr::mutate(
      m_shared = dplyr::n(),
      rank_k = dplyr::row_number(),
      offset_dist = (.data$rank_k - (.data$m_shared + 1) / 2) * parallel_offset
    ) |>
    dplyr::ungroup() |>
    dplyr::select("edge_key", "line", "m_shared", "offset_dist")

  seg_df <- all_edges |>
    dplyr::left_join(edge_line_map, by = c("edge_key", "line")) |>
    dplyr::mutate(
      x_off = .data$x + .data$offset_dist * .data$nx,
      y_off = .data$y + .data$offset_dist * .data$ny
    )

  seg_groups <- list()
  grp_counter <- 0L

  for (ln in lines) {
    sub <- seg_df[seg_df$line == ln, , drop = FALSE]
    if (all(sub$is_arc)) {
      grp_counter <- grp_counter + 1L
      sub$seg_group <- grp_counter
      if (nrow(sub) > 2L) {
        keep <- c(TRUE, (diff(sub$x)^2 + diff(sub$y)^2) > 1e-12)
        sub <- sub[keep, , drop = FALSE]
        if ((sub$x[1L] - sub$x[nrow(sub)])^2 + (sub$y[1L] - sub$y[nrow(sub)])^2 > 1e-12) {
          sub <- rbind(sub, sub[1L, , drop = FALSE])
        } else {
          sub$x[nrow(sub)] <- sub$x[1L]
          sub$y[nrow(sub)] <- sub$y[1L]
        }
      }
      sub$is_closed_circle <- length(unique(sub$m_shared)) == 1L
      seg_groups[[length(seg_groups) + 1L]] <- sub
    } else {
      keys <- paste(sub$u, sub$v, sub$seg_sub, sep = "::")
      rle_keys <- rle(keys)
      grp_ids <- rep(seq_along(rle_keys$values) + grp_counter, times = rle_keys$lengths)
      grp_counter <- max(grp_ids)
      sub$seg_group <- grp_ids
      sub$is_closed_circle <- FALSE
      seg_groups[[length(seg_groups) + 1L]] <- sub
    }
  }

  final_segs <- dplyr::bind_rows(seg_groups) |>
    dplyr::transmute(
      line = .data$line,
      seg_group = .data$seg_group,
      x = .data$x_off,
      y = .data$y_off,
      edge_key = .data$edge_key,
      m_shared = .data$m_shared,
      offset_dist = .data$offset_dist,
      is_closed_circle = .data$is_closed_circle
    )

  line_station_offsets <- list()
  for (ln in lines) {
    sub <- seg_df[seg_df$line == ln, , drop = FALSE]
    st_list <- unique(c(sub$u, sub$v))
    for (st_name in st_list) {
      hit_u <- sub[sub$u == st_name, , drop = FALSE]
      if (nrow(hit_u) > 0L) {
        pt <- c(hit_u$x_off[1L], hit_u$y_off[1L])
      } else {
        hit_v <- sub[sub$v == st_name, , drop = FALSE]
        pt <- c(hit_v$x_off[nrow(hit_v)], hit_v$y_off[nrow(hit_v)])
      }
      line_station_offsets[[paste(ln, st_name, sep = "::")]] <- pt
    }
  }

  list(
    segments = final_segs,
    line_station_offsets = line_station_offsets
  )
}

#' Assemble deduplicated station markers table (1 centered marker per station)
#' @noRd
build_station_layer <- function(df, station_coords, station_meta, line_station_offsets, lines) {
  is_isolated_network <- length(lines) == 1L

  hub_names <- station_meta$station[station_meta$is_hub]
  std_names <- station_meta$station[!station_meta$is_hub]

  rows <- list()

  for (st in hub_names) {
    pt <- station_coords[[st]]
    meta_row <- station_meta[station_meta$station == st, , drop = FALSE]
    rows[[length(rows) + 1L]] <- data.frame(
      station = st,
      line = df$line[match(st, df$station)],
      x = pt[1L],
      y = pt[2L],
      role = "hub",
      icon_type = meta_row$icon_type[1L],
      n_lines = meta_row$n_lines[1L],
      is_isolated = is_isolated_network,
      stringsAsFactors = FALSE
    )
  }

  for (st in std_names) {
    passing_lines <- unique(df$line[df$station == st])
    pts <- lapply(passing_lines, function(ln) {
      key <- paste(ln, st, sep = "::")
      p <- line_station_offsets[[key]]
      if (is.null(p)) station_coords[[st]] else p
    })
    x_mean <- mean(vapply(pts, function(p) p[1L], numeric(1)))
    y_mean <- mean(vapply(pts, function(p) p[2L], numeric(1)))
    meta_row <- station_meta[station_meta$station == st, , drop = FALSE]
    rows[[length(rows) + 1L]] <- data.frame(
      station = st,
      line = passing_lines[1L],
      x = x_mean,
      y = y_mean,
      role = "standard",
      icon_type = "standard",
      n_lines = meta_row$n_lines[1L],
      is_isolated = is_isolated_network,
      stringsAsFactors = FALSE
    )
  }

  dplyr::bind_rows(rows)
}

#' Compute smart station label and badge coordinates with guaranteed clearance
#' @noRd
compute_label_positions <- function(
    station_coords,
    station_meta,
    raw_paths,
    circle_info,
    df,
    lines,
    line_layouts,
    angle,
    label_angle,
    nudge_label,
    parallel_offset,
    size,
    linewidth) {
  all_edges <- dplyr::bind_rows(raw_paths)
  circ_lines <- names(circle_info)
  circ_stations <- unique(df$station[df$line %in% circ_lines])
  chord_lines <- lines[line_layouts == "chord"]

  edge_counts <- all_edges |>
    dplyr::distinct(.data$edge_key, .data$line) |>
    dplyr::group_by(.data$edge_key) |>
    dplyr::summarise(m = dplyr::n(), .groups = "drop")

  all_edges_m <- all_edges |>
    dplyr::left_join(edge_counts, by = "edge_key")

  # Guaranteed geometric clearance > marker radius + half line thickness
  std_clear <- max(0.14, (size * 0.032) + (linewidth * 0.025))
  hub_clear <- max(0.20, (size * 1.6 * 0.032) + (linewidth * 0.025))

  lbl_rows <- vector("list", nrow(station_meta))
  badge_rows <- list()

  for (i in seq_len(nrow(station_meta))) {
    st <- station_meta$station[i]
    pt <- station_coords[[st]]
    sx <- pt[1L]
    sy <- pt[2L]
    is_hub_st <- isTRUE(station_meta$is_hub[i])
    marker_clear <- if (is_hub_st) hub_clear else std_clear

    inc <- all_edges_m[all_edges_m$u == st | all_edges_m$v == st, , drop = FALSE]
    max_m <- if (nrow(inc) > 0L) max(inc$m, na.rm = TRUE) else 1L
    track_pad <- ((max_m - 1) / 2) * parallel_offset
    total_offset <- track_pad + marker_clear + nudge_label

    if (st %in% circ_stations) {
      owner <- circ_lines[vapply(circ_lines, function(cl) st %in% names(circle_info[[cl]]$angles), logical(1))][1L]
      cinfo <- circle_info[[owner]]
      theta <- unname(cinfo$angles[st])
      ux <- cos(theta)
      uy <- sin(theta)

      non_circ_inc <- inc[!inc$is_arc, , drop = FALSE]
      if (nrow(non_circ_inc) > 0L) {
        for (r in seq_len(nrow(non_circ_inc))) {
          other_st <- if (non_circ_inc$u[r] == st) non_circ_inc$v[r] else non_circ_inc$u[r]
          opt <- station_coords[[other_st]]
          if (!is.null(opt)) {
            dvx <- opt[1L] - sx
            dvy <- opt[2L] - sy
            dlen <- sqrt(dvx^2 + dvy^2)
            if (dlen > 1e-8) {
              dot <- (dvx / dlen) * ux + (dvy / dlen) * uy
              if (dot > 0.75) {
                theta <- theta - sign(cos(theta) + 1e-6) * (pi / 12)
                ux <- cos(theta)
                uy <- sin(theta)
              }
            }
          }
        }
      }

      lx <- sx + total_offset * ux
      ly <- sy + total_offset * uy
      ang <- 0
      if (ux > 0.2) {
        hj <- 0
        vj <- 0.5 - 0.35 * uy
      } else if (ux < -0.2) {
        hj <- 1
        vj <- 0.5 - 0.35 * uy
      } else {
        hj <- 0.5
        vj <- if (uy >= 0) 0 else 1
      }
      bx <- sx - total_offset * ux
      by <- sy - total_offset * uy
    } else {
      st_lines <- unique(df$line[df$station == st])
      is_chord_only <- length(st_lines) > 0L && all(st_lines %in% chord_lines)
      st_modes <- unique(unname(line_layouts[st_lines]))

      if (is_chord_only) {
        lx <- sx
        ly <- sy - total_offset
        ang <- if (is.null(label_angle)) 0 else label_angle
        hj <- 0.5
        vj <- 1
        bx <- sx
        by <- sy + total_offset
      } else {
        # Compute incident edge tangent vector(s) to distinguish horizontal, vertical, diagonal
        dx_sum <- 0
        dy_sum <- 0
        dom_vx <- 0
        dom_vy <- 0
        has_diag_edge <- FALSE
        inc_non_arc <- inc[!inc$is_arc, , drop = FALSE]
        if (nrow(inc_non_arc) > 0L) {
          for (r in seq_len(nrow(inc_non_arc))) {
            other_st <- if (inc_non_arc$u[r] == st) inc_non_arc$v[r] else inc_non_arc$u[r]
            opt <- station_coords[[other_st]]
            if (!is.null(opt)) {
              if (inc_non_arc$u[r] == st) {
                evx <- opt[1L] - sx
                evy <- opt[2L] - sy
              } else {
                evx <- sx - opt[1L]
                evy <- sy - opt[2L]
              }
              if (abs(evx) > 1e-6 && abs(evy) > 1e-6) {
                has_diag_edge <- TRUE
              }
              dx_sum <- dx_sum + abs(evx)
              dy_sum <- dy_sum + abs(evy)
              if (evx < -1e-8 || (abs(evx) <= 1e-8 && evy < 0)) {
                evx <- -evx
                evy <- -evy
              }
              dom_vx <- dom_vx + evx
              dom_vy <- dom_vy + evy
            }
          }
        }

        if (dy_sum > 1e-6 && dx_sum <= 1e-6) {
          # Purely vertical segment: horizontal text to the right
          lx <- sx + total_offset
          ly <- sy
          ang <- if (is.null(label_angle)) 0 else label_angle
          hj <- 0
          vj <- 0.5
          bx <- sx - total_offset
          by <- sy
        } else if (has_diag_edge || "diagonal" %in% st_modes) {
          # Diagonal segment: perpendicular normal (-sin(alpha), cos(alpha))
          dlen <- sqrt(dom_vx^2 + dom_vy^2)
          if (dlen < 1e-8) {
            rad <- angle * pi / 180
            n_vec <- c(-sin(rad), cos(rad))
          } else {
            tx <- dom_vx / dlen
            ty <- dom_vy / dlen
            n_vec <- c(-ty, tx)
          }
          lx <- sx + total_offset * n_vec[1L]
          ly <- sy + total_offset * n_vec[2L]
          ang <- if (is.null(label_angle)) 0 else label_angle
          hj <- if (n_vec[1L] < -0.15) 1 else if (n_vec[1L] > 0.15) 0 else 0.5
          vj <- 0.5
          bx <- sx - total_offset * n_vec[1L]
          by <- sy - total_offset * n_vec[2L]
        } else {
          # Horizontal segment: 45 deg default above top track, uniform baseline
          lx <- sx
          ly <- sy + total_offset
          ang <- if (is.null(label_angle)) 45 else label_angle
          hj <- 0
          vj <- 0.5
          bx <- sx
          by <- sy - total_offset
        }
      }
    }

    lbl_rows[[i]] <- data.frame(
      station = st,
      x = lx,
      y = ly,
      angle = ang,
      hjust = hj,
      vjust = vj,
      stringsAsFactors = FALSE
    )

    b_vals <- df$badge[df$station == st]
    b_vals <- b_vals[!is.na(b_vals) & nzchar(trimws(b_vals))]
    if (length(b_vals) > 0L) {
      badge_rows[[length(badge_rows) + 1L]] <- data.frame(
        station = st,
        badge = b_vals[1L],
        x = bx,
        y = by,
        stringsAsFactors = FALSE
      )
    }
  }

  badges_df <- if (length(badge_rows) > 0L) {
    dplyr::bind_rows(badge_rows)
  } else {
    data.frame(
      station = character(0),
      badge = character(0),
      x = numeric(0),
      y = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  list(
    labels = dplyr::bind_rows(lbl_rows),
    badges = badges_df
  )
}
