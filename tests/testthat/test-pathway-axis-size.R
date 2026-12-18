test_that("pathway axes have independent label sizes", {
  p <- ggplot2::ggplot()
  styled <- .apply_plot_font_size(p, 25, x_size = 13, y_size = 23)
  expect_equal(styled$theme$axis.text.x$size, 13)
  expect_equal(styled$theme$axis.text.y$size, 23)
  expect_equal(styled$theme$axis.title.y$size, 26)
  expect_equal(.apply_plot_font_size(p, 25)$theme$axis.text.x$size, 25)
})

test_that("pathway mapping resolves each supported plot function", {
  for (kind in c("dot", "box", "violin", "bar")) {
    expect_identical(get_plot_fun(kind), get(paste0("plot_", kind, "_se")))
  }
})
