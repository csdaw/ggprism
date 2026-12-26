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
# test that guide_prism_bracket uses ggproto Guide system without deprecation warning
expect_true(inherits(guide_prism_bracket(), c("GuidePrismBracket", "GuideAxis", "Guide")))

# test that guide_prism_bracket defaults work with scale and guides()
g1 <- p + scale_x_discrete(guide = "axis")
g2 <- p + scale_x_discrete(guide = "prism_bracket")
g3 <- p + guides(x = "prism_bracket")

expect_silent(ggplotGrob(g2))
expect_silent(ggplotGrob(g3))
expect_equal(dim(ggplotGrob(g1)), c(16, 13))
expect_equal(dim(ggplotGrob(g2)), c(16, 13))

control <- grab_axis(g1, side = "b")
test <- grab_axis(g2, side = "b")
test_guides <- grab_axis(g3, side = "b")

expect_equal(length(test$grobs[[1]]$x), length(control$grobs[[1]]$x) * 2)
expect_equal(length(test_guides$grobs[[1]]$x), length(control$grobs[[1]]$x) * 2)

# test that guide_prism_bracket works with coord flip
g1 <- p + scale_x_discrete(guide = "axis") +
  coord_flip()
g2 <- p + scale_x_discrete(guide = "prism_bracket") +
  coord_flip()

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))

control <- grab_axis(g1, side = "l")
test <- grab_axis(g2, side = "l")

expect_equal(length(test$grobs[[1]]$y), length(control$grobs[[1]]$y) * 2)

# test that guide_prism_bracket works with y axis and continuous scale
g1 <- p + scale_y_continuous(guide = "axis")
g2 <- p + scale_y_continuous(guide = "prism_bracket")

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))

# test that bracket width can be adjusted or left missing
g1 <- p + scale_x_discrete(guide = "prism_bracket")
g2 <- p + scale_x_discrete(guide = guide_prism_bracket(width = (0.8 + 0.01 * 3) / 3))

expect_silent(ggplotGrob(g1))
expect_silent(ggplotGrob(g2))

control <- grab_axis(g1, side = "b")
test <- grab_axis(g2, side = "b")

expect_equal(control$grobs[[1]]$x, test$grobs[[1]]$x)

# test that bracket direction can be adjusted
g_out <- p + scale_x_discrete(guide = guide_prism_bracket(outside = TRUE))
g_in <- p + scale_x_discrete(guide = guide_prism_bracket(outside = FALSE))

expect_silent(ggplotGrob(g_out))
expect_silent(ggplotGrob(g_in))

line_out <- grab_axis_line(g_out, side = "b")
line_in <- grab_axis_line(g_in, side = "b")
expect_equal(as.character(line_out$y[1]), "1npc")
expect_false(identical(as.character(line_in$y[1]), "1npc"))

expect_error(guide_prism_bracket(outside = "invalid"))
