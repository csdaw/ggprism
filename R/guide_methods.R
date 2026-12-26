# Shared helpers for ggprism ggproto axis guides

extract_prism_minor_key <- function(scale, aesthetic, minor.ticks = TRUE,
                                    guide_name = "guide_prism_minor", ...) {
  if (isTRUE(scale$scale_is_discrete) || is.null(scale$scale$minor_breaks)) {
    stop(
      "No minor breaks exist, ", guide_name, " needs minor breaks to work",
      call. = FALSE
    )
  }
  GuideAxis$extract_key(scale, aesthetic, minor.ticks = minor.ticks, ...)
}

bracket_half_width <- function(n_breaks, width = NULL) {
  if (is.null(width)) {
    if (n_breaks == 1L) {
      width <- 0.75
    } else if (n_breaks > 1L) {
      width <- (0.8 + 0.01 * n_breaks) / n_breaks
    } else {
      width <- 0
    }
  }
  width / 2
}
