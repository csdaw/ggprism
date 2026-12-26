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
# test that guide_prism_offset uses ggproto Guide system without deprecation warning
expect_true(inherits(guide_prism_offset(), c("GuidePrismOffset", "GuideAxis", "Guide")))

# test that guide_prism_offset defaults work with continuous scale and guides()
g1 <- p + scale_y_continuous(guide = "axis")
g2 <- p + scale_y_continuous(guide = "prism_offset")
g3 <- p + guides(y = "prism_offset")

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))
expect_silent(ggplotGrob(g3))

control <- grab_axis(g1, side = "l")
test <- grab_axis(g2, side = "l")
test_guides <- grab_axis(g3, side = "l")

expect_equal(length(test$grobs[[1]]$y), length(control$grobs[[1]]$y))
expect_equal(length(test_guides$grobs[[1]]$y), length(control$grobs[[1]]$y))

# test that axis line is capped to outermost breaks
line_control <- grab_axis_line(g1, side = "l")
line_test <- grab_axis_line(g2, side = "l")
expect_equal(as.numeric(line_control$y), c(0, 1))
expect_true(min(as.numeric(line_test$y)) > 0)
expect_true(max(as.numeric(line_test$y)) < 1)

# test that guide_prism_offset defaults work with discrete scale
g1 <- p + scale_x_discrete(guide = "axis")
g2 <- p + scale_x_discrete(guide = "prism_offset")

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))

control <- grab_axis(g1, side = "b")
test <- grab_axis(g2, side = "b")

expect_equal(length(test$grobs[[1]]$x), length(control$grobs[[1]]$x))

# test that guide_prism_offset works with coord flip
g1 <- p + scale_y_continuous(guide = "axis") +
  coord_flip()
g2 <- p + scale_y_continuous(guide = "prism_offset") +
  coord_flip()

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))

control <- grab_axis(g1, side = "b")
test <- grab_axis(g2, side = "b")

expect_equal(length(test$grobs[[1]]$x), length(control$grobs[[1]]$x))
