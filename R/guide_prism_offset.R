#' Offset axis guide
#'
#' This guide draws the axis only as wide as the outermost tick marks,
#' similar to offset axes from Prism.
#'
#' Control the length of the axis by adjusting the `breaks` argument in
#' `scale_(x|y)_continuous()` or `scale_(x|y)_discrete()`.
#'
#' @inheritParams ggplot2::guide_axis
#'
#' @return Returns a \emph{GuidePrismOffset} ggproto object.
#'
#' @example inst/examples/ex-guide_prism_offset.R
#'
#' @export
guide_prism_offset <- function(title = waiver(), check.overlap = FALSE,
                               angle = NULL, n.dodge = 1, order = 0,
                               position = waiver(), theme = NULL) {
  new_guide(
    title = title,
    theme = theme,
    check.overlap = check.overlap,
    angle = angle,
    n.dodge = n.dodge,
    minor.ticks = FALSE,
    cap = "both",
    order = order,
    position = position,
    available_aes = c("x", "y"),
    name = "axis",
    super = GuidePrismOffset
  )
}

#' @rdname ggprism-ggproto
#' @format NULL
#' @usage NULL
#' @export
GuidePrismOffset <- ggproto(
  "GuidePrismOffset",
  GuideAxis,
  params = utils::modifyList(
    GuideAxis$params,
    list(cap = "both", minor.ticks = FALSE)
  )
)
