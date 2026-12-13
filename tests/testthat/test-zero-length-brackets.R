test_that("fully collapsed brackets are omitted", {
  data <- data.frame(x = rep(c("A", "B"), each = 5), y = seq_len(10))
  plot <- ggplot2::ggplot(data, ggplot2::aes(x, y)) + ggplot2::geom_boxplot()

  bracket_children <- function(end) {
    annotations <- data.frame(
      start = "A", end = end, height = 12, label = "Label", tip = 0
    )
    layer <- suppressWarnings(geom_signif(
      data = annotations,
      mapping = ggplot2::aes(
        xmin = start, xmax = end, y_position = height,
        annotations = label, tip_length = tip
      ),
      manual = TRUE, inherit.aes = FALSE
    ))
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())

    table <- ggplot2::ggplotGrob(plot + layer)
    panel <- table$grobs[[which(table$layout$name == "panel")]]
    tree <- panel$children[[grep("^geom_signif", names(panel$children))]]
    tree$children
  }

  coincident <- bracket_children("A")
  text <- Filter(function(grob) inherits(grob, "text"), coincident)
  expect_length(text, 1)
  expect_identical(unique(text[[1]]$label), "Label")
  expect_length(Filter(function(grob) inherits(grob, "segments"), coincident), 0)

  separate <- bracket_children("B")
  segments <- Filter(function(grob) inherits(grob, "segments"), separate)
  expect_length(segments, 1)
  expect_true(any(as.numeric(segments[[1]]$x0) != as.numeric(segments[[1]]$x1)))
})
