test_that("gg_formatted_table lays out every column when widths are omitted", {
  withr::local_options(lifecycle_verbosity = "quiet")
  data = data.frame(a = 1:2, b = c("x", "y"))
  converted = as.long_format_table(data, fontName = "sans")

  for (table in list(data, converted)) {
    plot = gg_formatted_table(table, font = "sans")

    expect_equal(nrow(plot$data), 6L)
    expect_equal(plot$data$x0, (plot$data$col - 1) / 2)
    expect_equal(plot$data$x1, plot$data$col / 2)
  }
})

test_that("gg_formatted_table falls back when widths cannot be normalized", {
  withr::local_options(lifecycle_verbosity = "quiet")
  data = data.frame(a = 1:2, b = c("x", "y"))
  plot = gg_formatted_table(data, colWidths = c(NA_real_, 1), font = "sans")

  expect_equal(nrow(plot$data), 6L)
  expect_equal(plot$data$x1 - plot$data$x0, rep(0.5, 6))
})
