# ---- Tests for the Color System ----

test_that("ekio_pal returns correct structure", {
  colors_default <- ekio_pal()
  expect_type(colors_default, "character")
  expect_length(colors_default, 8)
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", colors_default)))

  expect_length(ekio_pal("full"), 8)

  pal_rev <- ekio_pal("full", reverse = TRUE)
  pal_norm <- ekio_pal("full")
  expect_equal(as.character(pal_rev), rev(pal_norm))
})

test_that("ekio_pal n parameter works", {
  expect_length(ekio_pal("full", n = 0), 0)
  expect_length(ekio_pal("blue", n = 0), 0)
  expect_length(ekio_pal("full", n = 4), 4)
  expect_length(ekio_pal("full", n = 2), 2)

  # Interpolation when n > palette length
  interp <- ekio_pal("full", n = 10)
  expect_length(interp, 10)
})

test_that("fixed categorical palettes use the current brand colors", {
  expect_identical(
    as.character(ekio_pal("cool3")),
    c(.ekio("blue", 700), .ekio("blue", 400), .ekio("teal", 600))
  )
  expect_identical(
    as.character(ekio_pal("cool4")),
    c(
      .ekio("blue", 700),
      .ekio("blue", 400),
      .ekio("teal", 600),
      .ekio("green", 500)
    )
  )

  full <- as.character(ekio_pal("full"))
  muted <- as.character(ekio_pal("full_muted"))
  expect_length(muted, length(full))
  expect_identical(
    muted,
    c(
      .ekio("blue", 800),
      .ekio("orange", 500),
      .ekio("teal", 700),
      .ekio("gold", "mid"),
      .ekio("red", 600),
      .ekio("green", 600),
      .ekio("gray", 800),
      .ekio("stone", 400)
    )
  )
  lum <- function(x) {
    rgb <- grDevices::col2rgb(x)
    0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]
  }
  expect_true(all(lum(muted) < lum(full)))
})

test_that("light categorical palettes suit filled marks", {
  lum <- function(x) {
    rgb <- grDevices::col2rgb(x)
    0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]
  }
  full <- as.character(ekio_pal("full"))

  light <- as.character(ekio_pal("full_light"))
  expect_identical(
    light,
    c(
      .ekio("blue", 500),
      .ekio("orange", 400),
      .ekio("teal", 500),
      .ekio("gold", "light"),
      .ekio("red", 400),
      .ekio("green", 500),
      .ekio("gray", 600),
      .ekio("stone", 300)
    )
  )
  expect_true(all(lum(light) >= lum(full)))
  expect_gt(mean(lum(light)), mean(lum(full)))

  spectrum <- as.character(ekio_pal("spectrum_light"))
  expect_identical(
    spectrum,
    c(
      .ekio("blue", 500),
      .ekio("teal", 500),
      .ekio("green", 400),
      .ekio("gold", "light"),
      .ekio("orange", 400),
      .ekio("red", 300),
      .ekio("purple", 400),
      .ekio("stone", 300)
    )
  )
  expect_gt(mean(lum(spectrum)), mean(lum(full)))
})

test_that("accent palettes keep their main color while varying in size", {
  blue <- as.character(ekio_pal("accent_blue"))
  orange <- as.character(ekio_pal("accent_orange"))
  gray <- ekio_pal("gray")

  expect_length(blue, 4)
  expect_length(orange, 4)
  expect_identical(blue[1], .ekio("blue", 700))
  expect_identical(orange[1], .ekio("orange", 400))
  expect_identical(
    blue[2:4],
    unname(gray[c("500", "400", "300")])
  )
  expect_identical(
    orange[2:4],
    unname(gray[c("500", "400", "300")])
  )

  expect_identical(
    as.character(ekio_pal("accent_blue", n = 2)),
    blue[1:2]
  )
  expect_length(ekio_pal("accent_blue", n = 6), 6)
  expect_identical(
    as.character(ekio_pal("accent_orange", n = 6))[1],
    orange[1]
  )

  expect_snapshot(error = TRUE, ekio_pal("accent_blue", n = 1))
  expect_snapshot(error = TRUE, ekio_pal("accent_orange", n = 7))
})

test_that("ekio_brand exposes the EKIO identity colors", {
  brand <- ekio_pal("ekio_brand")

  expect_identical(list_ekio_palettes("brand"), "ekio_brand")
  expect_named(
    brand,
    c(
      "Baltic Blue",
      "Alabaster Grey",
      "Soft Linen",
      "Air Force Blue",
      "Soft Linen 2",
      "white",
      "black"
    )
  )
  expect_identical(
    as.character(brand),
    c(
      "#225A7E",
      "#D4DED9",
      "#EFE8DC",
      "#517A90",
      "#F2EDE2",
      "#FFFFFF",
      "#000000"
    )
  )
  expect_error(scale_color_ekio_c("ekio_brand"), "not found")
})

test_that("academy palettes expose the Yoro ramps", {
  expect_identical(list_ekio_palettes("academy"), c("yoro_blue", "yoro_green"))
  expect_identical(
    as.character(ekio_pal("yoro_blue")),
    c("#CFE2E9", "#97BACB", "#6590A7", "#40667C", "#284355")
  )
  expect_identical(
    as.character(ekio_pal("yoro_green")),
    c("#E1E1B8", "#ABBC8E", "#78936B", "#4C694D", "#2F4633")
  )

  # Ramps: n spans the range instead of taking the lightest colors
  expect_identical(
    as.character(ekio_pal("yoro_blue", n = 3)),
    c("#CFE2E9", "#6590A7", "#284355")
  )

  # Both ramps darken monotonically, and steps 4 and 5 are text-safe on the
  # cold surface the Academy materials use
  for (pal in c("yoro_blue", "yoro_green")) {
    contrast <- ekio_contrast(as.character(ekio_pal(pal)), ekio_surface("cold"))
    expect_true(all(diff(contrast) > 0), info = pal)
    expect_true(all(contrast[4:5] >= 4.5), info = pal)
  }

  expect_s3_class(scale_fill_ekio_c("yoro_green"), "ScaleContinuous")
})

test_that("scientific palettes are accessible via ekio_pal", {
  expect_length(ekio_pal("okabe_ito"), 8)
  expect_length(ekio_pal("viridis"), 9)
  expect_length(ekio_pal("inferno"), 10)
  expect_length(ekio_pal("plasma"), 10)

  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", ekio_pal("okabe_ito"))))
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", ekio_pal("viridis"))))
})

test_that("sequential palettes are accessible via ekio_pal", {
  seq_names <- list_ekio_palettes("sequential")
  for (pal in seq_names) {
    colors <- ekio_pal(pal)
    expect_type(colors, "character")
    expect_true(length(colors) >= 9)
    expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", colors)))
  }
})

test_that("diverging palettes are accessible via ekio_pal", {
  div_names <- list_ekio_palettes("diverging")
  expect_true(length(div_names) >= 3)
  for (pal in div_names) {
    colors <- ekio_pal(pal)
    expect_type(colors, "character")
    expect_true(length(colors) >= 9)
    expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", colors)))
  }
})

test_that("list_ekio_palettes returns correct structure", {
  all_palettes <- list_ekio_palettes("all")
  expect_type(all_palettes, "list")
  expect_named(
    all_palettes,
    c(
      "accent",
      "brand",
      "academy",
      "categorical",
      "sequential",
      "diverging",
      "scientific"
    )
  )

  expect_identical(
    list_ekio_palettes("categorical"),
    c("full", "full_muted", "full_light", "spectrum_light", "cool3", "cool4")
  )
  expect_identical(
    list_ekio_palettes("accent"),
    c("gold", "accent_blue", "accent_orange")
  )
  expect_identical(list_ekio_palettes("brand"), "ekio_brand")
  expect_true("okabe_ito" %in% list_ekio_palettes("scientific"))
  expect_true("blue" %in% list_ekio_palettes("sequential"))
  expect_true("stone" %in% list_ekio_palettes("sequential"))
  expect_true("purple" %in% list_ekio_palettes("sequential"))
  expect_true("purple_orange" %in% list_ekio_palettes("diverging"))
  expect_false("blue_orange" %in% list_ekio_palettes("diverging"))
  expect_true("purple_green" %in% list_ekio_palettes("diverging"))
  expect_error(list_ekio_palettes("highlight"), "Unknown palette type")
  expect_error(list_ekio_palettes("small_group"), "Unknown palette type")
})

test_that("ekio_pal returns ekio_palette class that auto-prints", {
  p <- ekio_pal("full")
  expect_s3_class(p, "ekio_palette")
  expect_type(p, "character")
  expect_length(p, 8)

  stripped <- as.character(p)
  expect_type(stripped, "character")
  expect_null(attr(stripped, "class"))
})

test_that("retired color vectors are gone", {
  for (nm in c(
    "ekio_blue",
    "ekio_gray",
    "ekio_teal",
    "ekio_orange",
    "ekio_accent"
  )) {
    expect_false(nm %in% getNamespaceExports("ekioplot"))
  }
})

test_that("brand scales are nine steps named 100..900", {
  shades <- as.character(seq(100, 900, by = 100))
  for (nm in list_ekio_palettes("sequential")) {
    pal <- ekio_pal(nm)
    expect_length(pal, 9)
    expect_named(pal, shades)
    expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", as.character(pal))))
  }
})

test_that("position and shade are aligned in brand scales", {
  for (nm in list_ekio_palettes("sequential")) {
    pal <- ekio_pal(nm)
    for (i in seq_len(9)) {
      expect_identical(
        unname(pal[i]),
        unname(pal[as.character(i * 100)]),
        info = paste0(nm, " position ", i)
      )
    }
  }
})

test_that("brand scales darken monotonically", {
  lum <- function(x) {
    rgb <- grDevices::col2rgb(x)
    0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]
  }
  for (nm in list_ekio_palettes("sequential")) {
    expect_true(
      all(diff(lum(as.character(ekio_pal(nm)))) < 0),
      info = nm
    )
  }
})

test_that("n interpolates across ramps but truncates categorical palettes", {
  # Sequential: n = 3 spans the full range rather than taking the 3 lightest
  three <- as.character(ekio_pal("blue", n = 3))
  expect_length(three, 3)
  expect_identical(three[1], unname(as.character(ekio_pal("blue"))[1]))
  expect_identical(three[3], unname(as.character(ekio_pal("blue"))[9]))

  # Categorical: n = 3 takes the first 3, which are ordered by preference
  expect_identical(
    as.character(ekio_pal("full", n = 3)),
    as.character(ekio_pal("full"))[1:3]
  )
})

test_that("the internal token accessor rejects bad scales and shades", {
  expect_identical(
    ekioplot:::.ekio("blue", 700),
    unname(as.character(ekio_pal("blue")["700"]))
  )
  expect_error(ekioplot:::.ekio("blue", 50), "Unknown shade")
  expect_error(ekioplot:::.ekio("blue", 999), "Unknown shade")
  expect_error(ekioplot:::.ekio("chartreuse", 500), "Unknown color scale")
})

test_that("n equal to the palette length preserves shade names", {
  full <- ekio_pal("blue")
  same <- ekio_pal("blue", n = length(full))
  expect_identical(as.character(same), as.character(full))
  expect_named(same, names(full))
  expect_identical(unname(same["700"]), unname(full["700"]))
})

test_that("invalid palette names produce errors", {
  expect_error(ekio_pal("nonexistent_palette"))
})

test_that("palette arguments require valid scalar values", {
  expect_snapshot(error = TRUE, ekio_pal(c("full", "blue")))
  expect_snapshot(error = TRUE, ekio_pal("full", n = 2.5))
  expect_snapshot(error = TRUE, ekio_pal("full", n = NA_real_))
  expect_snapshot(error = TRUE, ekio_pal("full", reverse = NA))
  expect_snapshot(error = TRUE, list_ekio_palettes(c("all", "accent")))
})

# ---- .ekio token access ----

test_that(".ekio resolves scales by shade and by position", {
  expect_identical(.ekio("blue", 700), unname(.ekio_scales$blue[["700"]]))
  expect_identical(.ekio("blue", 7), .ekio("blue", 700))
  expect_identical(.ekio("gray", "100"), .ekio("gray", 1))
})

test_that(".ekio resolves palettes by name and by position", {
  expect_identical(.ekio("basic", "white"), "#FFFFFF")
  expect_identical(.ekio("basic", "offwhite"), "#FBFBF6")
  expect_identical(.ekio("basic", 1), .ekio("basic", "white"))
  expect_identical(.ekio("full", 2), as.character(ekio_pal("full"))[2])
})

test_that("basic holds the interface surfaces and their text color", {
  expect_identical(.ekio("basic", "card"), "#FFFFFC")
  expect_identical(.ekio("basic", "sunk"), "#F3EFE4")
  expect_identical(.ekio("basic", "nav"), "#F7F5EE")
  expect_identical(.ekio("basic", "sunk_text"), "#63676C")
})

test_that(".ekio prefers the scale when a palette shares its name", {
  # Sequential palettes are their scale, so both routes must agree
  expect_identical(.ekio("blue", 700), unname(ekio_pal("blue")[["700"]]))
})

test_that(".ekio rejects unknown tokens and non-scalar input", {
  expect_error(.ekio("bogus", 1), "Unknown color scale or palette")
  expect_error(.ekio("blue", 750), "Unknown shade")
  expect_error(.ekio("basic", "beige"), "Unknown color")
  expect_error(.ekio("full", 99), "Unknown color")
  expect_error(.ekio("full", 0), "Unknown color")
  expect_error(.ekio(c("blue", "gray"), 700), "single scale or palette name")
  expect_error(.ekio("blue", c(100, 200)), "single shade")
})

test_that("basic is a token group, not a user-facing palette", {
  # white/offwhite/black are surfaces, not something data maps onto
  expect_false("basic" %in% unlist(list_ekio_palettes()))
  expect_false("basic" %in% names(list_ekio_palettes()))
  expect_error(ekio_pal("basic"), "not found")
  expect_error(list_ekio_palettes("basic"), "Unknown palette type")

  # ...but it stays reachable as a brand token
  expect_identical(.ekio("basic", "offwhite"), "#FBFBF6")
})

# ---- Palette swatch ----

test_that("swatch labels always show hex codes", {
  skip_if_not_installed("ggplot2")

  scale_swatch <- .palette_plot(ekio_pal("blue"))
  expect_no_error(ggplot2::ggplot_build(scale_swatch))
  expect_equal(
    ggplot2::layer_data(scale_swatch, 2)$label,
    as.character(ekio_pal("blue"))
  )

  flat_swatch <- .palette_plot(ekio_pal("full"))
  expect_no_error(ggplot2::ggplot_build(flat_swatch))
  expect_equal(
    ggplot2::layer_data(flat_swatch, 2)$label,
    as.character(ekio_pal("full"))
  )
})

test_that("the swatch fills with the palette and titles with its name", {
  skip_if_not_installed("ggplot2")
  p <- .palette_plot(ekio_pal("okabe_ito"))

  expect_equal(
    ggplot2::layer_data(p, 1)$fill,
    as.character(ekio_pal("okabe_ito"))
  )
  expect_equal(p$labels$title, "Palette: okabe_ito")
  # Labels are picked for contrast against their own tile
  expect_true(all(
    ggplot2::layer_data(p, 2)$colour %in% c("white", .ekio("gray", 900))
  ))
})

# ---- Palette subsetting ----

test_that("subsetting a palette drops names", {
  blue <- ekio_pal("blue")

  expect_null(names(blue["700"]))
  expect_null(names(blue[7]))
  expect_null(names(blue[2:4]))
  expect_null(names(ekio_pal("gold")["mid"]))
  expect_null(names(ekio_pal("ekio_brand")["Baltic Blue"]))
})

test_that("subsetting a palette resolves shade and accent names", {
  blue <- ekio_pal("blue")

  expect_identical(blue["700"], .ekio("blue", 700))
  expect_identical(blue["700"], blue[7])
  expect_identical(ekio_pal("gold")["mid"], .ekio("gold", "mid"))
})

test_that("subset palettes combine into an unnamed vector for ggplot2", {
  # The reason names are dropped: scale_*_manual() matches names to data
  # levels, so a named vector silently mismaps or blanks the scale
  custom <- c(
    ekio_pal("blue")["700"],
    ekio_pal("orange")["500"],
    ekio_pal("gold")["mid"]
  )

  expect_null(names(custom))
  expect_length(custom, 3)
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", custom)))
})

test_that("subsetting returns a plain character vector", {
  sub <- ekio_pal("blue")["700"]
  expect_type(sub, "character")
  expect_false(inherits(sub, "ekio_palette"))
  expect_null(attr(sub, "palette"))
})

test_that("whole palettes keep their names", {
  # ekio_text_on() labels a palette by name, so the unsubset object keeps them
  blue <- ekio_pal("blue")
  expect_named(blue, as.character(seq(100, 900, by = 100)))
  expect_named(ekio_text_on(blue), names(blue))
})

test_that("out-of-range subsetting still gives NA", {
  expect_true(is.na(ekio_pal("blue")["950"]))
  expect_true(is.na(ekio_pal("full")[99]))
})

test_that("double-bracket extraction is unchanged", {
  expect_identical(ekio_pal("blue")[["700"]], .ekio("blue", 700))
  expect_null(names(ekio_pal("blue")[["700"]]))
})

test_that("blue_orange still works as a deprecated name for purple_orange", {
  expect_warning(pal <- ekio_pal("blue_orange"), "purple_orange")
  expect_equal(pal, ekio_pal("purple_orange"))
  expect_warning(ekio_pal("blue_orange"), "colors differ")

  expect_warning(scale <- scale_fill_ekio_c("blue_orange"), "purple_orange")
  expect_equal(
    scale$palette(c(0, 1)),
    scale_fill_ekio_c("purple_orange")$palette(c(0, 1))
  )
})
