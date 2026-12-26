#' Axis guide with minor ticks
#'
#' This guide is like the standard \code{\link[ggplot2]{guide_axis}}, but
#' with minor ticks.
#'
#' The number of minor ticks can be changed using the `minor_breaks`
#' argument. Control the length of minor ticks by setting
#' `prism.ticks.length` to a \code{\link[grid]{unit}} object using
#' \code{\link[ggplot2]{theme}}, for example:
#' `prism.ticks.length = unit(2, "pt")`. The major tick lengths
#' are adjusted using the standard `axis.ticks.length`.
#'
#' @inheritParams ggplot2::guide_axis
#'
#' @return Returns a \emph{GuidePrismMinor} ggproto object.
#'
#' @example inst/examples/ex-guide_prism_minor.R
#'
#' @export
guide_prism_minor <- function(title = waiver(), check.overlap = FALSE,
                              angle = NULL, n.dodge = 1, order = 0,
                              position = waiver(), theme = NULL) {
  new_guide(
    title = title,
    theme = theme,
    check.overlap = check.overlap,
    angle = angle,
    n.dodge = n.dodge,
    minor.ticks = TRUE,
    cap = "none",
    order = order,
    position = position,
    available_aes = c("x", "y"),
    name = "axis",
    super = GuidePrismMinor
  )
}

#' @rdname ggprism-ggproto
#' @format NULL
#' @usage NULL
#' @export
GuidePrismMinor <- ggproto(
  "GuidePrismMinor",
  GuideAxis,
  params = utils::modifyList(
    GuideAxis$params,
    list(minor.ticks = TRUE, cap = "none")
  ),
  elements = utils::modifyList(
    GuideAxis$elements,
    list(minor_length = "prism.ticks.length")
  ),
  extract_key = function(scale, aesthetic, minor.ticks = TRUE, ...) {
    extract_prism_minor_key(
      scale = scale,
      aesthetic = aesthetic,
      minor.ticks = minor.ticks,
      guide_name = "guide_prism_minor",
      ...
    )
  }
)
