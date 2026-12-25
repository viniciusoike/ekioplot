# ---- Tests for Scale Functions v3.0 ----

test_that("discrete scales work with ggplot2", {
  skip_if_not_installed("ggplot2")
  library(ggplot2)

  p1 <- ggplot(mtcars, aes(x = wt, y = mpg, color = factor(cyl))) +
    geom_point() +
    scale_color_ekio_d("full")
  expect_s3_class(p1, "ggplot")
  expect_no_error(ggplot_build(p1))

  p2 <- ggplot(mtcars, aes(x = factor(cyl), fill = factor(cyl))) +
    geom_bar() +
    scale_fill_ekio_d("full")
  expect_s3_class(p2, "ggplot")
  expect_no_error(ggplot_build(p2))
})

test_that("continuous scales work with ggplot2", {
  skip_if_not_installed("ggplot2")
  library(ggplot2)

  p1 <- ggplot(mtcars, aes(x = wt, y = mpg, color = hp)) +
    geom_point() +
    scale_color_ekio_c("blue")
  expect_s3_class(p1, "ggplot")
  expect_no_error(ggplot_build(p1))

  p2 <- ggplot(mtcars, aes(x = wt, y = mpg, fill = hp)) +
    geom_point(shape = 21, size = 3) +
    scale_fill_ekio_c("teal")
  expect_s3_class(p2, "ggplot")
  expect_no_error(ggplot_build(p2))
})

test_that("all categorical palettes work in discrete scales", {
  skip_if_not_installed("ggplot2")
  library(ggplot2)

  qual_palettes <- list_ekio_palettes("categorical")
  for (pal in qual_palettes) {
    p <- ggplot(mtcars, aes(x = wt, y = mpg, color = factor(cyl))) +
      geom_point() +
      scale_color_ekio_d(pal)
    expect_no_error(ggplot_build(p))
  }
})

test_that("all sequential palettes work in continuous scales", {
  skip_if_not_installed("ggplot2")
  library(ggplot2)

  seq_palettes <- list_ekio_palettes("sequential")
  for (pal in seq_palettes) {
    p <- ggplot(mtcars, aes(x = wt, y = mpg, color = hp)) +
      geom_point() +
      scale_color_ekio_c(pal)
    expect_no_error(ggplot_build(p))
  }
})

test_that("all diverging palettes work in continuous scales", {
  skip_if_not_installed("ggplot2")
  library(ggplot2)

  div_palettes <- list_ekio_palettes("diverging")
  for (pal in div_palettes) {
    p <- ggplot(mtcars, aes(x = wt, y = mpg, color = hp)) +
      geom_point() +
      scale_color_ekio_c(pal)
    expect_no_error(ggplot_build(p))
  }
})

test_that("scale reverse parameter works", {
  skip_if_not_installed("ggplot2")
  library(ggplot2)

  p1 <- ggplot(mtcars, aes(x = wt, y = mpg, color = factor(cyl))) +
    geom_point() +
    scale_color_ekio_d("full", reverse = TRUE)
  expect_no_error(ggplot_build(p1))

  p2 <- ggplot(mtcars, aes(x = wt, y = mpg, color = hp)) +
    geom_point() +
    scale_color_ekio_c("blue", reverse = TRUE)
  expect_no_error(ggplot_build(p2))
})

test_that("British spelling aliases work", {
  skip_if_not_installed("ggplot2")

  expect_equal(body(scale_colour_ekio_d), body(scale_color_ekio_d))
  expect_equal(body(scale_colour_ekio_c), body(scale_color_ekio_c))
})

test_that("invalid continuous palette name errors", {
  expect_error(scale_color_ekio_c("nonexistent"))
})

test_that("discrete scales draw missing groups in a visible color", {
  dat <- data.frame(x = 1:2, g = c("u", NA))
  p <- ggplot2::ggplot(dat, ggplot2::aes(x, x, color = g, fill = g)) +
    ggplot2::geom_point(shape = 21)

  drawn <- ggplot2::layer_data(p + scale_color_ekio_d() + scale_fill_ekio_d())
  expect_false(anyNA(drawn$colour))
  expect_false(anyNA(drawn$fill))

  custom <- ggplot2::layer_data(p + scale_fill_ekio_d(na.value = "#FF0000"))
  expect_equal(custom$fill[2], "#FF0000")
})

test_that("accent palettes give a single group the accent color", {
  dat <- data.frame(x = 1:2, g = "only")
  p <- ggplot2::ggplot(dat, ggplot2::aes(x, x, color = g)) +
    ggplot2::geom_point()

  for (palette in c("accent_blue", "accent_orange")) {
    drawn <- ggplot2::layer_data(p + scale_color_ekio_d(palette))
    expect_equal(unique(drawn$colour), as.character(ekio_pal(palette))[1])
  }
})
