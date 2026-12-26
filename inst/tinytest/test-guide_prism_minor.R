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

#### Tests ---------------------------------------------------------------------
# test that guide_prism_minor uses ggproto Guide system without deprecation warning
expect_true(inherits(guide_prism_minor(), c("GuidePrismMinor", "GuideAxis", "Guide")))

# test that guide_prism_minor defaults work with scale and guides()
g1 <- p + scale_y_continuous(guide = "axis")
g2 <- p + scale_y_continuous(guide = "prism_minor")
g3 <- p + guides(y = "prism_minor")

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

# test that guide_prism_minor works with coord flip
g1 <- p + scale_y_continuous(guide = "axis") +
  coord_flip()
g2 <- p + scale_y_continuous(guide = "prism_minor") +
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
g <- p + scale_y_continuous(guide = "prism_minor") +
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

# test that guide_prism_minor produces error with no minor breaks
g1 <- p + scale_x_discrete(guide = "prism_minor")
g2 <- p + scale_y_continuous(guide = "prism_minor", minor_breaks = NULL)

expect_error(ggplotGrob(g1), "No minor breaks exist")
expect_error(ggplotGrob(g2), "No minor breaks exist")
