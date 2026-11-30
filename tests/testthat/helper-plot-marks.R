# Compare the built vertical lines with estimator results in every facet.
expect_built_marks <- function(plot, colour, expected, panels) {
  built <- ggplot2::ggplot_build(plot)
  lines <- which(vapply(plot$layers, function(layer) {
    inherits(layer$geom, "GeomVline") &&
      identical(layer$aes_params$colour, colour)
  }, logical(1)))
  testthat::expect_length(lines, 1L)
  data <- built$data[[lines]]
  for (level in names(panels)) {
    panel <- built$layout$layout$PANEL[
      as.character(built$layout$layout$model) == panels[[level]]
    ]
    testthat::expect_length(panel, 1L)
    actual <- data$xintercept[as.character(data$PANEL) == as.character(panel)]
    target <- if (is.data.frame(expected)) {
      row <- expected[expected$level == level, c("Q50", "Q2.5", "Q97.5")]
      unname(unlist(row, use.names = FALSE))
    } else {
      as.numeric(expected)
    }
    testthat::expect_length(actual, 3L)
    testthat::expect_equal(actual, target, label = paste(colour, level))
  }
}
