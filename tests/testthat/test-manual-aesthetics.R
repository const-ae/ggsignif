test_that("manual brackets accept their mapped aesthetics", {
  data <- data.frame(
    group = rep(c("a", "b"), 2),
    value = 1:4,
    panel = rep(c("one", "two"), each = 2)
  )
  annotations <- data.frame(
    panel = c("one", "two"),
    start = "a",
    end = "b",
    height = c(2.5, 4.5),
    label = c("First", "Second")
  )

  expect_no_warning(
    built <- ggplot2::ggplot_build(
      ggplot2::ggplot(data, ggplot2::aes(group, value)) +
        ggplot2::geom_point() +
        geom_signif(
          data = annotations,
          ggplot2::aes(xmin = start, xmax = end, annotations = label, y_position = height),
          manual = TRUE
        ) +
        ggplot2::facet_wrap(~panel)
    )
  )
  expect_identical(unique(built$data[[2]]$annotation), annotations$label)
})
