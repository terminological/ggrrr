test_that("gg_save_as returns the saved plot alongside requested formats", {
  plot = ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point()
  directory = withr::local_tempdir()

  rdata = gg_save_as(plot, file.path(directory, "plot-only.Rdata"))
  expect_named(rdata, c("plot", "width", "height", "rds"))
  expect_true(file.exists(rdata$rds))
  expect_identical(readRDS(rdata$rds)$data, plot$data)

  mixed = gg_save_as(
    plot, file.path(directory, "plot-and-figure"),
    formats = c("Rdata", "svg")
  )
  expect_true(file.exists(mixed$rds))
  expect_identical(readRDS(mixed$rds)$data, plot$data)
  expect_true(file.exists(mixed$svg))
})
