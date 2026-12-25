test_that("theme_ekio_patchwork carries plot styling from theme_ekio", {
  base <- theme_ekio(background = "#F9F8F3", base_size = 14)
  patchwork <- theme_ekio_patchwork(background = "#F9F8F3", base_size = 14)

  expect_s3_class(patchwork, "theme")
  expect_equal(patchwork$plot.background, base$plot.background)
  expect_equal(patchwork$plot.margin, base$plot.margin)
  for (element in c("plot.title", "plot.subtitle", "plot.caption")) {
    expect_equal(
      ggplot2::calc_element(element, patchwork),
      ggplot2::calc_element(element, base)
    )
  }
  expect_null(patchwork$panel.background)
  expect_null(patchwork$axis.text)
})

# patchwork adds the annotation theme to a default theme, so a relative size
# would resolve against that theme's base size instead of `base_size`.
test_that("theme_ekio_patchwork keeps base_size when added to another theme", {
  title_size <- function(base_size) {
    theme <- ggplot2::theme_grey(base_size = 11) +
      theme_ekio_patchwork(base_size = base_size)
    ggplot2::calc_element("plot.title", theme)$size
  }

  expect_equal(title_size(30) / title_size(10), 3)
})
