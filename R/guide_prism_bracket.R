#' Axis guide with brackets
#'
#' This guide turns the axis into brackets drawn around each axis label.
#'
#' The number of brackets can be adjusted using the `breaks`
#' argument in `scale_(x|y)_continuous()` or `scale_(x|y)_discrete()`.
#'
#' @inheritParams ggplot2::guide_axis
#' @param width `numeric`. Controls the width of the bracket. Try
#' values between 0 and 1.
#' @param outside `logical`. Default is `TRUE` and brackets point
#' outwards. If `FALSE` the bracket crossbar is moved so the ticks appear
#' to point inwards towards the plotting area.
#'
#' @return Returns a \emph{GuidePrismBracket} ggproto object.
#'
#' @example inst/examples/ex-guide_prism_bracket.R
#'
#' @export
guide_prism_bracket <- function(title = waiver(), check.overlap = FALSE,
                                angle = NULL, n.dodge = 1, order = 0,
                                position = waiver(), width = NULL,
                                outside = TRUE, theme = NULL) {
  if (!is_bool(outside)) {
    stop("`outside` must be TRUE or FALSE", call. = FALSE)
  }

  new_guide(
    title = title,
    theme = theme,
    check.overlap = check.overlap,
    angle = angle,
    n.dodge = n.dodge,
    width = width,
    outside = outside,
    order = order,
    position = position,
    available_aes = c("x", "y"),
    name = "axis",
    super = GuidePrismBracket
  )
}

#' @rdname ggprism-ggproto
#' @format NULL
#' @usage NULL
#' @export
GuidePrismBracket <- ggproto(
  "GuidePrismBracket",
  GuideAxis,
  params = c(GuideAxis$params, list(width = NULL, outside = TRUE)),
  extract_decor = function(scale, aesthetic, position, key, ...) {
    NULL
  },
  build_decor = function(decor, grobs, elements, params) {
    key <- params$key
    n_breaks <- if (is.null(key)) 0L else nrow(key)
    if (n_breaks < 1L || inherits(elements$line, "element_blank")) {
      return(zeroGrob())
    }

    breaks <- key[[params$aes]]
    half_bracket <- bracket_half_width(n_breaks, params$width)
    para_coords <- unit(
      c(rbind(breaks - half_bracket, breaks + half_bracket)),
      "npc"
    )

    orth_coord <- unit(params$orth_side, "npc")
    if (isFALSE(params$outside)) {
      tick_dir <- if (params$secondary) 1 else -1
      orth_coord <- orth_coord + (tick_dir * elements$major_length)
    }
    orth_coords <- rep(orth_coord, times = 2L * n_breaks)

    if (params$vertical) {
      element_grob(
        elements$line,
        x = orth_coords,
        y = para_coords,
        id.lengths = rep(2L, n_breaks)
      )
    } else {
      element_grob(
        elements$line,
        x = para_coords,
        y = orth_coords,
        id.lengths = rep(2L, n_breaks)
      )
    }
  },
  build_ticks = function(key, elements, params, position = params$opposite) {
    breaks <- key[[params$aes]]
    n_breaks <- length(breaks)
    if (n_breaks < 1L) {
      return(zeroGrob())
    }

    half_bracket <- bracket_half_width(n_breaks, params$width)
    bracket_breaks <- c(breaks - half_bracket, breaks + half_bracket)
    Guide$build_ticks(
      bracket_breaks,
      elements$ticks,
      params,
      position,
      elements$major_length
    )
  }
)
