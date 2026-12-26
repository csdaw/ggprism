#### Setup ---------------------------------------------------------------------

## load libraries
library(ggplot2)

old_lifecycle <- options(lifecycle_verbosity = "error")
on.exit(options(old_lifecycle), add = TRUE)

p <- ggplot(ToothGrowth, aes(x = as.factor(dose), y = len)) +
  geom_point(na.rm = TRUE) +
  theme(axis.line = element_line(colour = "black"))

# grab axis function from teunbrand/ggh4x tests
grab_axis <- function(plot, side = "b") {
  gt <- ggplotGrob(plot)
  grb <- gt$grobs[grep(paste0("axis-", side), gt$layout$name)][[1]]
  grb <- grb$children[vapply(grb$children, inherits, logical(1), "gtable")][[1]]
  return(grb)
}

grab_axis_line <- function(plot, side = "b") {
  gt <- ggplotGrob(plot)
  grb <- gt$grobs[grep(paste0("axis-", side), gt$layout$name)][[1]]
  grb$children[[1]]
}

#### Tests ---------------------------------------------------------------------
# test that guide_prism_offset_minor uses ggproto Guide system without deprecation warning
expect_true(inherits(
  guide_prism_offset_minor(),
  c("GuidePrismOffsetMinor", "GuidePrismMinor", "GuideAxis", "Guide")
))

# test that guide_prism_offset_minor defaults work with scale and guides()
g1 <- p + scale_y_continuous(guide = "axis")
g2 <- p + scale_y_continuous(guide = "prism_offset_minor")
g3 <- p + guides(y = "prism_offset_minor")

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))
expect_silent(ggplotGrob(g3))

control <- grab_axis(g1, side = "l")
test <- grab_axis(g2, side = "l")
test_guides <- grab_axis(g3, side = "l")

expect_equal(
  length(test$grobs[[1]]$children[[1]]$y) +
    length(test$grobs[[1]]$children[[2]]$y),
  (length(control$grobs[[1]]$y) * 2) + 2
)
expect_equal(
  length(test_guides$grobs[[1]]$children[[1]]$y) +
    length(test_guides$grobs[[1]]$children[[2]]$y),
  (length(control$grobs[[1]]$y) * 2) + 2
)

# test that axis line spans outermost major/minor breaks
g_outer <- p + scale_y_continuous(
  limits = c(0, 40),
  breaks = c(10, 20, 30),
  minor_breaks = c(5, 15, 25, 35),
  guide = "prism_offset_minor"
)
line_outer <- grab_axis_line(g_outer, side = "l")
expect_true(min(as.numeric(line_outer$y)) < 0.2)
expect_true(max(as.numeric(line_outer$y)) > 0.8)

# test that guide_prism_offset_minor works with coord flip
g1 <- p + scale_y_continuous(guide = "axis") +
  coord_flip()
g2 <- p + scale_y_continuous(guide = "prism_offset_minor") +
  coord_flip()

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))

control <- grab_axis(g1, side = "b")
test <- grab_axis(g2, side = "b")

expect_equal(
  length(test$grobs[[1]]$children[[1]]$x) +
    length(test$grobs[[1]]$children[[2]]$x),
  (length(control$grobs[[1]]$x) * 2) + 2
)

# test that prism.ticks.length theme element works
g <- p + scale_y_continuous(guide = "prism_offset_minor") +
  theme(prism.ticks.length = unit(20, "pt"))

expect_silent(ggplotGrob(g))

ticks <- grab_axis(g, side = "l")$grobs[[1]]
expect_equal(
  length(unique(c(
    as.character(ticks$children[[1]]$x),
    as.character(ticks$children[[2]]$x)
  ))),
  3
)

# test that guide_prism_offset_minor produces error with no minor breaks
g1 <- p + scale_x_discrete(guide = "prism_offset_minor")
g2 <- p + scale_y_continuous(guide = "prism_offset_minor", minor_breaks = NULL)

expect_error(ggplotGrob(g1), "No minor breaks exist")
expect_error(ggplotGrob(g2), "No minor breaks exist")
