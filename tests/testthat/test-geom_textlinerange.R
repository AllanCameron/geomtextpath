test_that("geom_textlinerange matches labeled segments in both orientations", {
  dat <- data.frame(group = c("A", "B"), lower = c(1, 4), upper = c(2, 8))

  vertical <- ggplot(dat, aes(x = group, ymin = lower, ymax = upper)) +
    geom_textlinerange(label = "Range") +
    scale_y_log10()
  vertical_segments <- ggplot(dat, aes(x = group, xend = group,
                                       y = lower, yend = upper)) +
    geom_textsegment(label = "Range") +
    scale_y_log10()

  horizontal <- ggplot(dat, aes(y = group, xmin = lower, xmax = upper)) +
    geom_textlinerange(label = "Range")
  horizontal_segments <- ggplot(dat, aes(y = group, yend = group,
                                         x = lower, xend = upper)) +
    geom_textsegment(label = "Range")

  for (plots in list(list(vertical, vertical_segments),
                     list(horizontal, horizontal_segments),
                     list(horizontal + coord_flip(), horizontal_segments + coord_flip()))) {
    actual <- layer_grob(plots[[1]])[[1]]$textpath
    expected <- layer_grob(plots[[2]])[[1]]$textpath
    expect_equal(actual$data, expected$data)
    expect_equal(actual$label, expected$label)
    expect_length(actual$label, 2)
  }
})

test_that("geom_textlinerange removes rows with missing endpoints", {
  dat <- data.frame(x = c(1, 2), ymin = c(0, NA_real_), ymax = c(2, 3))
  plot <- ggplot(dat, aes(x, ymin = ymin, ymax = ymax)) +
    coord_cartesian(ylim = c(0, 3))

  expect_warning(grob <- layer_grob(plot + geom_textlinerange(label = "Range"))[[1]],
                 "Removed 1 row")
  expect_length(grob$textpath$label, 1)
  expect_silent(layer_grob(plot + geom_textlinerange(label = "Range", na.rm = TRUE)))
})
