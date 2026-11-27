#' Validate and normalize user input into a canonical metro map data frame
#'
#' @param data A data.frame/tibble (columns \code{line}, \code{station},
#'   optional \code{order}, \code{type}, \code{color}, \code{badge}) or a named
#'   list of character vectors.
#' @return A clean \code{data.frame} with columns \code{line}, \code{station},
#'   \code{order}, \code{type}, \code{color}, and \code{badge}.
#' @noRd
normalize_metromap_data <- function(data) {
  if (is.null(data)) {
    rlang::abort("`data` cannot be NULL.")
  }

  if (is.list(data) && !is.data.frame(data)) {
    if (length(data) == 0L) {
      rlang::abort("`data` list cannot be empty.")
    }
    line_names <- names(data)
    if (is.null(line_names) || any(!nzchar(trimws(line_names)))) {
      rlang::abort("When `data` is a list, every element must have a non-empty name.")
    }
    if (anyDuplicated(line_names)) {
      rlang::abort("Line names in `data` list must be unique.")
    }
    rows <- lapply(seq_along(data), function(i) {
      stations <- data[[i]]
      if (!is.character(stations) || length(stations) < 2L) {
        rlang::abort(
          sprintf("Line '%s' must be a character vector with at least 2 stations.", line_names[i])
        )
      }
      if (anyNA(stations) || any(!nzchar(trimws(stations)))) {
        rlang::abort(
          sprintf("Line '%s' contains missing or empty station names.", line_names[i])
        )
      }
      data.frame(
        line = rep(line_names[i], length(stations)),
        station = as.character(stations),
        order = seq_along(stations),
        type = NA_character_,
        color = NA_character_,
        badge = NA_character_,
        stringsAsFactors = FALSE
      )
    })
    df <- dplyr::bind_rows(rows)
  } else if (is.data.frame(data)) {
    df <- as.data.frame(data, stringsAsFactors = FALSE)
    req_cols <- c("line", "station")
    missing_cols <- setdiff(req_cols, names(df))
    if (length(missing_cols) > 0L) {
      rlang::abort(
        sprintf(
          "`data` data.frame is missing required column(s): %s.",
          paste(missing_cols, collapse = ", ")
        )
      )
    }
    if (nrow(df) == 0L) {
      rlang::abort("`data` data.frame cannot have 0 rows.")
    }
    df$line <- as.character(df$line)
    df$station <- as.character(df$station)
    if (anyNA(df$line) || any(!nzchar(trimws(df$line)))) {
      rlang::abort("Column `line` cannot contain NA or empty strings.")
    }
    if (anyNA(df$station) || any(!nzchar(trimws(df$station)))) {
      rlang::abort("Column `station` cannot contain NA or empty strings.")
    }
    if (!"order" %in% names(df)) {
      df <- df |>
        dplyr::group_by(.data$line) |>
        dplyr::mutate(order = dplyr::row_number()) |>
        dplyr::ungroup()
    } else {
      if (!is.numeric(df$order) || anyNA(df$order) || any(!is.finite(df$order))) {
        rlang::abort("Column `order` must contain finite numeric values without NAs.")
      }
    }
    for (opt_col in c("type", "color", "badge")) {
      if (!opt_col %in% names(df)) {
        df[[opt_col]] <- NA_character_
      } else {
        df[[opt_col]] <- as.character(df[[opt_col]])
      }
    }
    df <- df |>
      dplyr::select(
        "line", "station", "order", "type", "color", "badge"
      )
  } else {
    rlang::abort("`data` must be a data.frame/tibble or a named list of character vectors.")
  }

  # Preserve line encounter order as factor order reference
  line_levels <- unique(df$line)
  df <- df |>
    dplyr::mutate(line = factor(.data$line, levels = line_levels)) |>
    dplyr::arrange(.data$line, .data$order) |>
    dplyr::mutate(line = as.character(.data$line))

  # Validate each line has >= 2 stations
  counts <- df |>
    dplyr::group_by(.data$line) |>
    dplyr::summarise(n_pts = dplyr::n(), .groups = "drop")
  too_short <- counts$line[counts$n_pts < 2L]
  if (length(too_short) > 0L) {
    rlang::abort(
      sprintf(
        "Each line must contain at least 2 stations (short line(s): %s).",
        paste(too_short, collapse = ", ")
      )
    )
  }

  as.data.frame(df, stringsAsFactors = FALSE)
}

#' Resolve color mapping for all metro lines
#'
#' @param lines Character vector of unique line names in display order.
#' @param data_df Normalized metro data frame.
#' @param colors Optional user-supplied color vector (named or unnamed).
#' @return Named character vector of hex colors indexed by \code{lines}.
#' @noRd
resolve_line_colors <- function(lines, data_df, colors = NULL) {
  default_pal <- metromap_pal(length(lines))
  names(default_pal) <- lines

  # Check color column in data_df
  if ("color" %in% names(data_df)) {
    col_map <- data_df |>
      dplyr::filter(!is.na(.data$color) & nzchar(trimws(.data$color))) |>
      dplyr::distinct(.data$line, .data$color)
    if (nrow(col_map) > 0L) {
      for (i in seq_len(nrow(col_map))) {
        default_pal[col_map$line[i]] <- col_map$color[i]
      }
    }
  }

  if (is.null(colors)) {
    return(default_pal)
  }
  if (!is.character(colors) || length(colors) == 0L) {
    rlang::abort("`colors` must be a non-empty character vector of valid colors.")
  }
  if (is.null(names(colors))) {
    if (length(colors) < length(lines)) {
      rlang::abort(
        sprintf(
          "Unnamed `colors` vector has length %d, but %d lines require colors.",
          length(colors), length(lines)
        )
      )
    }
    res <- colors[seq_along(lines)]
    names(res) <- lines
    return(res)
  }
  matched <- intersect(names(colors), lines)
  default_pal[matched] <- colors[matched]
  default_pal
}

#' Resolve layout topology per line
#'
#' @param lines Character vector of unique line names.
#' @param data_df Normalized metro data frame.
#' @param layout Single string (\code{"horizontal"}, \code{"vertical"},
#'   \code{"diagonal"}, \code{"circular"}, \code{"hybrid"}, \code{"linear"},
#'   \code{"chord"}) or named vector mapping line names to topologies.
#' @return A list with `line_layouts` (named character vector) and `clean_df`
#'   (data.frame with duplicated closing stations on cycles removed and
#'   `is_closed` metadata).
#' @noRd
resolve_line_layouts <- function(lines, data_df, layout = "horizontal") {
  valid_modes <- c(
    "horizontal", "vertical", "diagonal", "circular",
    "hybrid", "linear", "chord"
  )
  if (!is.character(layout) || length(layout) == 0L || anyNA(layout)) {
    rlang::abort("`layout` must be a character string or named character vector.")
  }
  if (!all(layout %in% valid_modes)) {
    bad <- setdiff(unique(layout), valid_modes)
    rlang::abort(
      sprintf(
        "Invalid `layout` value(s): %s. Choose from 'horizontal', 'vertical', 'diagonal', 'circular', 'hybrid', 'linear', 'chord'.",
        paste(bad, collapse = ", ")
      )
    )
  }

  # Normalize "linear" alias to "horizontal"
  layout_norm <- ifelse(layout == "linear", "horizontal", layout)
  names(layout_norm) <- names(layout)

  # Initialize per-line mode
  if (length(layout_norm) == 1L && is.null(names(layout_norm))) {
    line_modes <- stats::setNames(rep(unname(layout_norm), length(lines)), lines)
  } else {
    if (is.null(names(layout_norm))) {
      if (length(layout_norm) != length(lines)) {
        rlang::abort("Unnamed `layout` vector must have length 1 or match the number of lines.")
      }
      line_modes <- stats::setNames(unname(layout_norm), lines)
    } else {
      line_modes <- stats::setNames(rep("hybrid", length(lines)), lines)
      matched <- intersect(names(layout_norm), lines)
      line_modes[matched] <- layout_norm[matched]
    }
  }

  closed_flags <- stats::setNames(rep(FALSE, length(lines)), lines)
  clean_rows <- list()

  for (ln in lines) {
    sub_df <- data_df[data_df$line == ln, , drop = FALSE]
    st <- sub_df$station
    has_closed_repeat <- length(st) >= 4L && identical(st[1L], st[length(st)])
    has_circular_type <- any(tolower(sub_df$type) == "circular", na.rm = TRUE)

    if (line_modes[ln] == "circular" ||
        (line_modes[ln] %in% c("hybrid", "horizontal") && (has_closed_repeat || has_circular_type))) {
      line_modes[ln] <- "circular"
      closed_flags[ln] <- TRUE
      if (has_closed_repeat) {
        sub_df <- sub_df[-nrow(sub_df), , drop = FALSE]
      }
    } else if (line_modes[ln] == "hybrid") {
      if (grepl("(cycle|krebs|tca|citric|loop|ring|calvin|urea)", ln, ignore.case = TRUE)) {
        line_modes[ln] <- "circular"
        closed_flags[ln] <- TRUE
      }
    }
    clean_rows[[ln]] <- sub_df
  }

  clean_df <- dplyr::bind_rows(clean_rows)
  stations_by_line <- lapply(lines, function(ln) {
    clean_df$station[clean_df$line == ln]
  })
  names(stations_by_line) <- lines

  hybrid_lines <- names(line_modes)[line_modes == "hybrid"]
  for (ln in hybrid_lines) {
    st <- stations_by_line[[ln]]
    s_start <- st[1L]
    s_end <- st[length(st)]
    if (!identical(s_start, s_end)) {
      for (cand in setdiff(lines, ln)) {
        cand_st <- stations_by_line[[cand]]
        if (length(cand_st) >= 4L && s_start %in% cand_st && s_end %in% cand_st) {
          i1 <- match(s_start, cand_st)
          i2 <- match(s_end, cand_st)
          dist_fwd <- abs(i2 - i1)
          dist_wrap <- length(cand_st) - dist_fwd
          if (min(dist_fwd, dist_wrap) >= 2L && line_modes[cand] %in% c("hybrid", "circular")) {
            line_modes[cand] <- "circular"
            closed_flags[cand] <- TRUE
            line_modes[ln] <- "chord"
            break
          }
        }
      }
    }
  }

  circ_lines <- names(line_modes)[line_modes == "circular"]
  for (ln in names(line_modes)[line_modes == "hybrid"]) {
    st <- stations_by_line[[ln]]
    s_start <- st[1L]
    s_end <- st[length(st)]
    is_chord <- FALSE
    if (!identical(s_start, s_end) && length(circ_lines) > 0L) {
      for (cl in circ_lines) {
        cl_st <- stations_by_line[[cl]]
        if (s_start %in% cl_st && s_end %in% cl_st) {
          is_chord <- TRUE
          break
        }
      }
    }
    line_modes[ln] <- if (is_chord) "chord" else "horizontal"
  }

  # Also if user passed "linear" for a shunt when a circular line exists,
  # preserve user's explicit "linear" unless they used "hybrid"
  list(
    line_layouts = line_modes,
    is_closed = closed_flags,
    clean_df = clean_df
  )
}
