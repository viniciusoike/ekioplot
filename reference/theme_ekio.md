# Apply the EKIO theme to ggplot2 plots

A minimal, professional theme for EKIO visualizations built on
[`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).

## Usage

``` r
theme_ekio(
  base_size = 11,
  font_title = "Lora",
  font_text = "Lato",
  title_align = "plot",
  grid = "y",
  ticks = "x",
  background = "offwhite",
  ...
)
```

## Arguments

- base_size:

  Numeric. Base font size in points (default: 11).

- font_title:

  Character. Font family passed only to the chart title. Defaults to
  'Lora'.

- font_text:

  Character. Font family passed to all textual elements except the
  title. Defaults to 'Lato'.

- title_align:

  Argument passed to
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html).
  Can be one of 'plot' or 'panel'.

- grid:

  Character. Which major grid lines to show: `"y"` (default), `"x"`,
  `"xy"`, or `"none"`. Only the requested grid themes are added.

- ticks:

  Character. Which axis ticks and lines to show: `"x"` (default), `"y"`,
  `"xy"`, or `"none"`. This is independent of `grid`.

- background:

  Character. Plot and panel background: `"offwhite"` (default,
  `#FBFBF6`, a warm white), `"white"` (`#FFFFFF`), `"cold"` (`#F6F7F8`),
  `"card"` (`#FFFFFC`, for plots inside dashboard cards), or
  `"transparent"`. A hex code such as `"#F0EAD6"` is also accepted,
  though only the named surfaces are checked for contrast against the
  brand scales.

- ...:

  Additional arguments passed to
  [`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).

## Value

A ggplot2 theme object

## Fonts

Without Lora or Lato installed, the theme falls back to the `"serif"`
and `"sans"` families. Set the options `ekioplot.font_title` and
`ekioplot.font_text` to change the default families for a session.

The default PDF device cannot draw installed fonts such as Lora and
fails with "invalid font type". Save PDF files with
`ggplot2::ggsave("plot.pdf", device = cairo_pdf)`.

## See also

[`ekio_surface()`](https://viniciusoike.github.io/ekioplot/reference/ekio_surface.md)

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() +
  theme_ekio(font_title = "serif", font_text = "sans")
```
