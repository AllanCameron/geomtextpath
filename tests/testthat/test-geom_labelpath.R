test_that("The geom_labelpath() constructor works", {

  x <- geom_labelpath(stat = "density")

  expect_s3_class(x, "LayerInstance")
  expect_s3_class(x$geom, "GeomTextpath")
  expect_s3_class(x$geom, "GeomLabelpath")
  expect_s3_class(x$stat, "StatDensity")
})

test_that("Text path grob has correct types", {

  p <- ggplot(iris, aes(Sepal.Width)) +
    geom_labelpath(aes(label = Species, group = Species), stat = "density")

  grobs <- layer_grob(p)[[1]]

  expect_s3_class(grobs, "gTree")
  expect_s3_class(grobs, "labelpath")
  expect_length(grobs$children, 0)

  grobs <- makeContent(grobs)

  expect_length(grobs$children, 7)
  expect_s3_class(grobs$children[[1]], "polyline")
  expect_s3_class(grobs$children[[2]], "polygon")
  expect_s3_class(grobs$children[[3]], "text")
  expect_s3_class(grobs$children[[4]], "polygon")
  expect_s3_class(grobs$children[[5]], "text")
  expect_s3_class(grobs$children[[6]], "polygon")
  expect_s3_class(grobs$children[[7]], "text")
})

test_that("geom_labelvline keeps arrows on labelled and unlabelled paths", {
  grid::grid.newpage()
  data <- data.frame(x = c(1, 2), label = c("", "AB"), colour = c("red", "blue"))
  plot <- ggplot() +
    geom_labelvline(
      aes(xintercept = x, label = label, colour = colour),
      data = data,
      arrow = grid::arrow(ends = c("first", "last"))
    ) +
    scale_colour_identity()

  drawn <- grid::makeContent(layer_grob(plot)[[1]])
  lines <- Filter(function(child) inherits(child, "polyline"), drawn$children)
  expect_length(lines, 1)
  expect_equal(lines[[1]]$gp$col, c("#FF0000", "#0000FF", "#0000FF"))
  expect_equal(lines[[1]]$arrow$ends, c(1L, 2L, 2L))
  expect_equal(as.numeric(lines[[1]]$arrow$length), c(0.25, 0, 0.25))
})
