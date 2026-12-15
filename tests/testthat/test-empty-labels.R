test_that("empty labels preserve separate paths and their arrows", {
  grid.newpage()
  tips <- arrow(ends = c("first", "last"))
  paths <- textpathGrob(
    label = c("", ""),
    x = unit(c(1, 2, 3, 4), "in"),
    y = unit(c(1, 1, 2, 2), "in"),
    id = c(1, 1, 2, 2),
    arrow = tips
  )

  drawn <- makeContent(paths)
  lines <- Filter(function(child) inherits(child, "polyline"), drawn$children)
  expect_length(lines, 1)
  expect_equal(lines[[1]]$id, c(1, 1, 2, 2))
  expect_equal(lines[[1]]$arrow$ends, tips$ends)
})

test_that("mixed labels keep the unlabelled path and its style", {
  grid.newpage()
  cases <- expand.grid(as_label = c(FALSE, TRUE), rich = c(FALSE, TRUE))
  for (case in seq_len(nrow(cases))) {
    as_label <- cases$as_label[case]
    rich <- cases$rich[case]
    labels <- if (rich) c("A<b>B</b>", "", "C<i>D</i>") else c("AB", "", "CD")
    paths <- textpathGrob(
      label = labels,
      x = rep(c(1, 5), 3),
      y = rep(1:3, each = 2),
      id = rep(1:3, each = 2),
      default.units = "in",
      gp_path = gpar(col = c("red", "blue", "green")),
      gp_text = gpar(col = c("orange", "purple", "brown")),
      gp_box = gpar(fill = c("grey", "black", "white")),
      gap = TRUE,
      arrow = arrow(ends = c("first", "both", "last")),
      as_label = as_label,
      rich = rich
    )

    drawn <- makeContent(paths)
    lines <- Filter(function(child) inherits(child, "polyline"), drawn$children)
    expect_length(lines, 1)
    line <- lines[[1]]
    expect_equal(as.numeric(line$x[line$id == 3]), c(1, 5))
    expect_equal(as.numeric(line$y[line$id == 3]), c(2, 2))
    expect_equal(line$gp$col, c("red", "red", "blue", "green", "green"))
    expect_equal(line$arrow$ends[3], 3L)

    labels <- Filter(function(child) inherits(child, "text"), drawn$children)
    letters <- unlist(lapply(labels, function(grob) grob$label), use.names = FALSE)
    colours <- unlist(lapply(labels, function(grob) grob$gp$col), use.names = FALSE)
    expect_equal(letters, c("A", "B", "C", "D"))
    expect_equal(colours, c("orange", "orange", "brown", "brown"))

    boxes <- Filter(function(child) inherits(child, "polygon"), drawn$children)
    expect_length(boxes, if (as_label) 2 else 0)
    if (as_label) {
      expect_equal(vapply(boxes, function(box) box$gp$fill, character(1), USE.NAMES = FALSE),
                   c("grey", "white"))
    }
  }
})
