#' nf-core Inspired Metro Map Color Palette
#'
#' Returns the official 6-color metro map palette inspired by nf-core graphical
#' components (licensed under CC-BY 4.0). When more than 6 colors are requested,
#' a smooth interpolated ramp is generated automatically.
#'
#' @param n Optional positive integer specifying the number of colors to return.
#'   When \code{NULL} (the default), all 6 base palette colors are returned.
#' @param reverse Logical; if \code{TRUE}, reverses the order of the base colors.
#'
#' @return A character vector of hexadecimal color codes.
#'
#' @details
#' The 6 base colors are \code{"#24B064"} (emerald green), \code{"#ECDC86"}
#' (warm yellow), \code{"#F18046"} (tangerine orange), \code{"#3F2B29"}
#' (espresso brown), \code{"#3d95fd"} (azure blue), and \code{"#FA6863"}
#' (coral red). This palette and the accompanying metro map styling conventions
#' are inspired by nf-core pipeline metro maps (CC-BY 4.0).
#'
#' @export
#' @examples
#' metromap_pal()
#' metromap_pal(3)
#' metromap_pal(10)
metromap_pal <- function(n = NULL, reverse = FALSE) {
  base_colors <- c(
    "#24B064",
    "#ECDC86",
    "#F18046",
    "#3F2B29",
    "#3d95fd",
    "#FA6863"
  )
  if (!is.logical(reverse) || length(reverse) != 1L || is.na(reverse)) {
    rlang::abort("`reverse` must be a single non-NA logical value.")
  }
  if (reverse) {
    base_colors <- rev(base_colors)
  }
  if (is.null(n)) {
    return(base_colors)
  }
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1 || n != floor(n)) {
    rlang::abort("`n` must be a positive integer.")
  }
  n <- as.integer(n)
  if (n <= length(base_colors)) {
    return(base_colors[seq_len(n)])
  }
  grDevices::colorRampPalette(base_colors)(n)
}

#' Internal palette factory for ggplot2 discrete scales
#'
#' @param reverse Logical; whether to reverse the base palette.
#' @return A function taking \code{n} and returning \code{n} colors.
#' @noRd
metromap_pal_factory <- function(reverse = FALSE) {
  function(n) {
    metromap_pal(n = n, reverse = reverse)
  }
}

#' Metro Map Discrete Color and Fill Scales for ggplot2
#'
#' Discrete color and fill scales for \code{ggplot2} using \code{metromap_pal()},
#' which provides the 6 official nf-core metro colors and automatically
#' interpolates additional colors when more than 6 groups are present.
#'
#' @param ... Additional arguments passed to \code{\link[ggplot2]{discrete_scale}}.
#' @param reverse Logical; if \code{TRUE}, reverses the base color palette.
#' @param aesthetics Character string or vector of aesthetic names that the
#'   scale works with.
#'
#' @return A \code{ggplot2} discrete scale object.
#'
#' @details
#' The default color palette is inspired by nf-core metro map visual components
#' (CC-BY 4.0).
#'
#' @export
#' @examples
#' library(ggplot2)
#' df <- data.frame(x = 1:4, y = 1:4, grp = LETTERS[1:4])
#' ggplot(df, aes(x, y, color = grp)) +
#'   geom_point(size = 4) +
#'   scale_color_metromap()
scale_color_metromap <- function(..., reverse = FALSE, aesthetics = "colour") {
  ggplot2::discrete_scale(
    aesthetics = aesthetics,
    palette = metromap_pal_factory(reverse = reverse),
    ...
  )
}

#' @rdname scale_color_metromap
#' @export
scale_colour_metromap <- scale_color_metromap

#' @rdname scale_color_metromap
#' @export
scale_fill_metromap <- function(..., reverse = FALSE, aesthetics = "fill") {
  ggplot2::discrete_scale(
    aesthetics = aesthetics,
    palette = metromap_pal_factory(reverse = reverse),
    ...
  )
}
