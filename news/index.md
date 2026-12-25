# Changelog

## ekioplot 1.2.0

### Breaking changes

- Diverging palettes now stop at shade 600 instead of 800 and use more
  gradual steps, so their ends are lighter in filled graphics.

- `purple_orange` replaces the `blue_orange` diverging palette. The old
  name still works in this release, with a warning. It returns the
  colors of `purple_orange`, whose cool arm is purple instead of blue.

- `theme_ekio(background = "offwhite")` now draws on `#FBFBF6`, the warm
  white unohana-iro, rather than `#FEFEFE`. The old value sat within
  dE2000 0.2 of pure white, so the two surfaces were indistinguishable.
  Plots on the default background change appearance, and the pkgdown
  site already used this color.

- Shades 200 to 600 of every brand scale shifted by dE2000 2.1 or less.
  The lightness spine now compresses slightly below shade 500 so that
  500 clears WCAG AA for text on the warm and cold surfaces. Shades 100,
  700, 800 and 900 are unchanged, and `blue.700` still pins the brand
  navy `#1E3A5F`. The three `gold` accents shifted by a similar amount.

- `theme_ekio(background = )` needs the full surface name. Abbreviations
  such as `"trans"` are now an error. `"gray"` still works but is no
  longer documented.

### New features

- Added
  [`theme_ekio_patchwork()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio_patchwork.md)
  to style patchwork’s outer background and annotations with the
  plot-level settings from
  [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md).

- Added the named `ekio_brand` palette for EKIO identity assets, with
  five Hokusai-derived colors plus white and black.

- Added the `academy` palette group with `yoro_blue` and `yoro_green`,
  two five-step ramps for EKIO Academy tutorials and books. They come
  from Hokusai’s *Yoro Waterfall in Mino Province* and are tuned for the
  cold background. Both work with
  [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  and `scale_*_ekio_c()`.

- Added the `full_light` and `spectrum_light` categorical palettes for
  filled marks such as bars, boxplots, and areas. `full_light` lifts the
  dark colors of `full` and keeps its order. `spectrum_light` orders its
  colors around the color wheel, from blue to purple.

- Added the `purple` brand scale, a nine-step ramp on the same lightness
  spine as the other scales.

- Added the `purple_green` diverging palette, which runs the purple
  scale and the green scale out from the neutral pivot, following
  ColorBrewer’s PRGn.

- Added the `card`, `nav` and `sunk` interface surfaces and the
  `sunk_text` color to the brand tokens in `inst/ekio-palettes.yaml`.
  Cards sit one step above the offwhite page; light navigation bars and
  recessed bands sit below it. `theme_ekio(background = "card")` and
  `ekio_surface("card")` use the card surface for plots inside dashboard
  cards.

- Added `theme_ekio(background = "cold")`, the cool white enpaku
  `#F6F7F8`. With `"white"` and `"offwhite"` it gives three surfaces on
  one warm-to-cold axis.

- `theme_ekio(background = )` now accepts a hex code, so a surface the
  package does not name is one argument away. Only the named surfaces
  are checked for contrast against the brand scales.

- Added
  [`ekio_surface()`](https://viniciusoike.github.io/ekioplot/reference/ekio_surface.md),
  which resolves a brand surface name or hex code to a single hex code,
  taking the same vocabulary as `theme_ekio(background = )`.

- Added the `brazil_population_forecast` dataset with Brazilian
  population projections by five-year age group from 2025 to 2100.

### Bug fixes

- Discrete scales and recipes now draw missing groups in `"grey50"`, as
  ggplot2 does. They were invisible before. `scale_*_ekio_d()` gained
  `na.value` to change the color.

- Discrete scales accept a single group with `accent_blue` and
  `accent_orange`, which gets the accent color.

- `theme_ekio(background = "transparent")` no longer hides geoms that
  use the default fill, such as
  [`geom_col()`](https://ggplot2.tidyverse.org/reference/geom_bar.html).

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  uses the generic families `"sans"`, `"serif"` and `"mono"` as
  requested in `font_title` and `font_text`.

- `ekio_barplot(horizontal = TRUE)` draws grid lines on the value axis
  and the axis line along the categories.

- Recipes accept a color held in a variable, as in `fill = my_color` or
  `fill = ekio_pal("orange")["500"]`. They drew it as a one-level
  mapping before.

- [`ekio_histogram()`](https://viniciusoike.github.io/ekioplot/reference/ekio_histogram.md)
  ignores infinite values when it computes the number of bins.

### Minor improvements

- [`?theme_ekio`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  documents the font fallback, the font options, and how to save PDF
  files.

- Subsetting a palette now drops its names, so
  `c(ekio_pal("blue")["700"], ekio_pal("orange")["500"])` returns an
  unnamed vector that
  [`ggplot2::scale_color_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html)
  accepts. `scale_*_manual()` matches a named vector against the data
  levels, and shade numbers are never those levels, so hand-built
  palettes previously needed
  [`unname()`](https://rdrr.io/r/base/unname.html). Whole palettes keep
  their names, and `ekio_pal("blue")["700"]` still resolves.

## ekioplot 1.1.0

CRAN release: 2026-09-08

### Breaking changes

- Removed the `ips_brasil` dataset because its source does not state
  terms permitting redistribution.

- Removed the `fuels` dataset because the upstream data combine sources
  with redistribution terms that are not sufficiently clear for bundling
  on CRAN. Area-plot examples now use
  [`ggplot2::economics_long`](https://ggplot2.tidyverse.org/reference/economics.html)
  instead.

- Every brand scale is regenerated from one OKLCH specification, so
  every hex code changes except `blue.700`, `blue.800` and `blue.900`.
  All seven scales now share one lightness spine and one chroma arc,
  which makes a shade number mean the same visual weight in every
  family: `blue.500` and `orange.500` are interchangeable in weight. The
  specification lives in `data-raw/build-ramps.R` and
  `data-raw/palettes.R` checks the shipped hex against it.

- Removed the `purple` and `amber` scales and added `stone`, a warm
  neutral. The seven scales are now `blue`, `gray`, `stone`, `teal`,
  `green`, `orange` and `red`.

- `gold` replaces `amber` as an accent rather than a scale: three colors
  named `"light"`, `"mid"` and `"deep"`, reached as
  `ekio_pal("gold")["mid"]`. A nine-step gold ramp turns brown at the
  dark end, so only the top of it was ever gold. The three sit on the
  same lightness rungs as scale shades 300, 400 and 500, and `deep`
  clears WCAG AA on the off-white surface. There is no `gold` sequential
  palette.

- `gray` is a true cool neutral rather than a blue-tinted one, and its
  pale steps moved down the ramp. `gray.500` now clears WCAG AA on the
  off-white surface at 4.75:1, where it previously sat at 2.1:1 and
  failed. This is the color
  [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  uses for muted text.

- The previous `cool`, `minimal`, `contrast`, `muted`, `muted_warm`,
  `binary` and `political` categorical palettes have been removed, along
  with the `highlight` and `small_group` palette groups. `full` remains
  available.

- Diverging palettes return nine colors rather than eleven. Both arms
  step through the even shades, so the halves carry equal weight rung
  for rung.

- [`ekio_areaplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_areaplot.md),
  [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md)
  and
  [`ekio_histogram()`](https://viniciusoike.github.io/ekioplot/reference/ekio_histogram.md)
  no longer accept `add_zero`;
  [`ekio_lineplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_lineplot.md)
  and
  [`ekio_scatterplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_scatterplot.md)
  retain the argument.

- Removed the `verbose` argument from
  [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md).

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  draws grid lines in `gray.200` rather than `gray.300`, following the
  ramp’s new spacing.

### New features

- [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  gains the fixed `cool3`, `cool4` and `full_muted` categorical
  palettes. The new `accent_blue` and `accent_orange` palettes return
  four colors by default and accept `n` from 2 to 6, keeping the accent
  first and adding receding grays as needed.

- Added `basic.pivot`, the neutral shared by the diverging palettes.

- A palette member can now point at any named token group, not just a
  scale shade: `gold.light` and `basic.pivot` resolve by the same rule
  as `blue.700`.

- [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md)
  accepts `type = "accent"`.

### Improvements

- [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  and
  [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md)
  now validate scalar arguments and return clear errors for missing,
  fractional, or vector inputs.

### Color provenance

- No shipped brand color derives from Chakra UI any more. The matplotlib
  and Okabe & Ito notices remain for the `scientific` palettes, while
  bundled IBGE datasets are documented separately in `inst/COPYRIGHTS`.

## ekioplot 0.8.1

- Credited the third-party sources of the color scales. The `gray`,
  `teal`, `orange`, `red`, `green`, `purple` and `amber` scales derive
  from Chakra UI v2’s default theme colors (MIT); the scientific
  palettes come from matplotlib and from Okabe & Ito. Notices are in
  `inst/COPYRIGHTS`, reachable as
  `system.file("COPYRIGHTS", package = "ekioplot")`. No color values
  changed.

## ekioplot 0.8.0

### Breaking changes

- `show_all_ekio_palettes()` is removed. It was deprecated in 0.5.1; use
  [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md)
  to inspect available palette names instead.

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  draws on off-white (`#FEFEFE`) rather than the `gray.100` brand tint
  (`#F7FAFC`). Every plot changes appearance. Pass
  `theme_ekio(background = "gray")` to keep the old surface.

- The recipes are now opinionated about continuous color and fill
  mappings.
  [`ekio_histogram()`](https://viniciusoike.github.io/ekioplot/reference/ekio_histogram.md),
  [`ekio_lineplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_lineplot.md),
  [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md)
  and
  [`ekio_areaplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_areaplot.md)
  error and point at the fix — bin the variable or wrap it in
  [`factor()`](https://rdrr.io/r/base/factor.html).
  [`ekio_scatterplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_scatterplot.md),
  where a ramp does read well, warns and keeps the continuous scale.
  0.7.1 made all five support continuous mappings uniformly, which
  removed an inconsistency but was never the right default for a binned,
  bar or band chart.

- A color or fill mapping that cannot be evaluated against `data` now
  errors in the recipe, naming the argument and expression. It was
  previously swallowed and treated as discrete, so a typo’d column
  surfaced as ggplot2’s “object not found” from inside the build.

### New features

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  gains a `background` argument: `"offwhite"` (default), `"white"`,
  `"gray"` (the `gray.100` brand tint) or `"transparent"`. It sets the
  paper, plot and panel surfaces together, so the three can no longer
  drift apart.

- A `basic` brand token group — `white`, `offwhite`, `black` — supplies
  plot surfaces and inverted text. These are tokens, not a palette:
  [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  and
  [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md)
  do not offer them, since white-on-offwhite is not something data maps
  onto.

### Improvements

- Arguments passed through `...` now override the recipe’s own geom
  defaults instead of failing with a duplicate-argument error, so
  `ekio_histogram(df, x, fill = g, alpha = 0.3)` works.

- [`ekio_areaplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_areaplot.md)
  honors `position` when there is no fill mapping. It was previously
  applied only to the grouped case, so `position = "fill"` was silently
  ignored on a single series.

### Internal

- The five recipes share one internal layer builder (`.recipe_layer()`)
  instead of each reimplementing the missing / static-color /
  variable-mapping branch tree. Both bugs fixed in 0.7.1 came from that
  duplication.

- The internal token accessor `.ekio()` resolves palettes as well as
  scales, and accepts a position or a name where the colors carry one:
  `.ekio("basic", "white")`, `.ekio("blue", 7)`. It remains the only way
  package code reaches a brand color.

- `print.ekio_palette()` is split from the swatch builder it calls, so
  the plot can be tested without opening a graphics device.

- R-CMD-check runs on R 4.1 through 4.4 as well as release and devel.
  The matrix stopped at oldrel-1, so the `R (>= 4.1.0)` floor in
  `DESCRIPTION` was never exercised — which is how the `%||%` bug fixed
  in 0.7.1 went unnoticed.

## ekioplot 0.7.1

A maintenance release: bug fixes and cleanup, no API changes.

### Bug fixes

- Recipe functions no longer error on a continuous color or fill
  mapping. `palette` defaulted to `"contrast"` for every mapping, but
  `"contrast"` is categorical and `scale_*_ekio_c()` rejects it, so the
  documented continuous path failed in all five recipes. The default is
  now `"blue"` when the mapping is continuous and `"contrast"` when it
  is discrete.

- [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md)
  applied
  [`scale_fill_ekio_d()`](https://viniciusoike.github.io/ekioplot/reference/scale_color_ekio_d.md)
  regardless of the mapping, so a continuous `fill` failed with
  “Continuous value supplied to a discrete scale”. It now branches on
  the detected type like the other four recipes.

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  passed `paper = colors$off_white`, a typo for `offwhite` that resolved
  to `NULL` and silently dropped the paper color. Paper is now the
  `gray.100` brand token, matching the plot and panel backgrounds.

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  validates `grid` with
  [`match.arg()`](https://rdrr.io/r/base/match.arg.html). An
  unrecognized value such as `grid = "bogus"` previously returned a
  theme with no grid lines instead of erroring, matching how `ticks`
  already behaved.

- [`ekio_lineplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_lineplot.md),
  [`ekio_scatterplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_scatterplot.md),
  and
  [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md)
  check that `data` is a data frame, as
  [`ekio_histogram()`](https://viniciusoike.github.io/ekioplot/reference/ekio_histogram.md)
  and
  [`ekio_areaplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_areaplot.md)
  did.

- [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md)
  draws the zero baseline on the correct axis when `horizontal = TRUE`.

- Recipe functions now show the axis ticks appropriate to each chart
  while keeping the requested grid lines independent.

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  no longer restores major grid lines that were not requested through
  the `grid` argument.

- `%||%` is imported from rlang. It was previously resolved from base R,
  which only gained the operator in 4.4.0, so
  [`scale_color_ekio_c()`](https://viniciusoike.github.io/ekioplot/reference/scale_color_ekio_c.md)
  failed on the R 4.1–4.3 that `Depends` claimed to support.

### Dependencies

- `ggplot2` minimum is now 4.0.0.
  [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  passes `paper` to
  [`theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html),
  which 3.5.x does not accept, so the declared `>= 3.5.0` never actually
  worked.

### Documentation

- Removed references to `ekio_font()` from `NEWS.md` and the
  getting-started vignette. The function was announced in 0.7.0 but
  never shipped; brand tokens reach downstream packages through
  [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md).

- Dropped the 0.7.0 note announcing the “Color accessibility” article,
  which was removed before release.

- Corrected the `ips_brasil` `@format` variable count from 8 to 9.

### Internal

- Removed the blanket `@import ggplot2` in favor of `ggplot2::`
  prefixes, with `@importFrom` retained for `theme.R`, the one file with
  many calls.

- `print.ekio_palette()` picks swatch label colors with
  [`ekio_text_on()`](https://viniciusoike.github.io/ekioplot/reference/ekio_text_on.md)
  instead of a private luminance approximation, removing the third copy
  of luminance math in the package.

- Dropped an unused `param_name` argument from
  `.detect_aesthetic_type()`, an unused
  [`rlang::as_name`](https://rlang.r-lib.org/reference/as_name.html)
  import, dead assignments in the grid theme branches, and a stale
  [`globalVariables()`](https://rdrr.io/r/utils/globalVariables.html)
  declaration.

## ekioplot 0.7.0

This release makes `inst/ekio-palettes.yaml` the single source of truth
for EKIO brand color, aligns scale position with shade number, and moves
gt table styling into a companion package. It contains several breaking
changes; see below before upgrading.

### Breaking changes

- The exported color vectors `ekio_blue`, `ekio_gray`, `ekio_teal`,
  `ekio_orange`, and `ekio_accent` have been removed. All brand color is
  now reached through
  [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md).
  `ekio_accent` was byte-identical to `ekio_pal("full")`; the four
  scales are now `ekio_pal("blue")` and friends.

- Brand scales are **nine steps named `"100"` to `"900"`** instead of
  ten named `"50"` to `"900"`. Position and shade are now aligned by
  construction, so `ekio_pal("blue")[7]` and `ekio_pal("blue")["700"]`
  return the same color. Code that indexed the old ramps positionally
  will need updating.

- The `"50"` shades are gone. They were near-duplicates of `"100"` — a
  luminance gap of 1, 2, and -1 for gray, teal, and orange against a
  median interior gap of 24 — and orange’s inverted the ramp.
  [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)’s
  background is now `gray.100`, a change of two luminance points.

- `theme_ekio_map()` is removed. It only blanked the axes and moved the
  legend; most of what a map needs (`coord_sf(expand = FALSE)`, colorbar
  sizing) cannot be expressed in a theme object.

- `gt_theme_ekio()` is no longer part of `ekioplot`; `gt` is no longer a
  dependency of the package.

- For sequential and diverging palettes, `n` now interpolates across the
  whole ramp instead of returning the `n` lightest colors.
  `ekio_pal("blue", n = 3)` gives a light/mid/dark triple. Categorical,
  small-group, and scientific palettes still take the first `n`.

- `teal["50"]` was `#F0FFF4` — identical to green’s lightest tint, not a
  teal — and is removed. `blue["800"]` changes from `#1B3A4B` to
  `#152A44`; the old value sat 3 luminance points from `blue.700` and
  was hue-shifted toward teal.

- The `purple`, `red`, `green`, and `amber` scales drop their lightest
  tint and gain a `"900"`, so all eight scales now have identical
  structure.

- All three diverging palettes change slightly. Their neutral pivot is
  now guaranteed to be the lightest color in the palette, so the visual
  center of the scale lands on the data’s zero:

  - `teal_orange` previously peaked at `teal.100` (luminance 247) rather
    than at its pivot (241), putting the lightest point one slot off
    center. Its cool arm now stops at `teal.200`, and the shared warm
    pivot is lighter.
  - `blue_red`’s warm arm was irregular
    (`red.100, .300, .500, .600, .800` — a 100-shade step among 200s),
    which left `red.500` and `red.600` only 19 luminance points apart
    where their neighbours were 61 and 54, wasting a class. It now
    mirrors the cool arm as `red.100, .300, .500, .700, .900`. This also
    narrows the gap between the two extreme ends from 39 luminance
    points to 26, so equally extreme values read with more equal weight.
  - `blue_orange` keeps its arms and gains the lighter pivot, which
    removes a 4-point step between the pivot and `orange.200`.

### New features

- [`ekio_contrast()`](https://viniciusoike.github.io/ekioplot/reference/ekio_contrast.md)
  computes the WCAG 2.1 contrast ratio between two colors.

- [`ekio_text_on()`](https://viniciusoike.github.io/ekioplot/reference/ekio_text_on.md)
  picks the more readable text color (black or white) for a given
  background, for labels on colored fills.

- All five recipe functions gain `title`, `subtitle`, and `caption`
  arguments. They previously had no way to set plot text: a `title`
  passed by name fell through `...` into the geom, where ggplot2 ignored
  it with a warning — or, for
  [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md),
  failed outright.

- Color is defined once in `inst/ekio-palettes.yaml` and compiled into
  the package by `data-raw/palettes.R`. The YAML ships with the package,
  so downstream projects can read the canonical tokens via
  `system.file("ekio-palettes.yaml", package = "ekioplot")`.

- Palettes are defined by `scale.shade` token reference rather than
  literal hex, so a palette can no longer drift out of sync with the
  scale it was built from. The build script fails if a token does not
  resolve, if a scale stops darkening monotonically, or if a diverging
  palette’s pivot is not its lightest color. A test re-resolves the YAML
  and compares it against the built data, so editing one without
  rebuilding the other fails loudly.

### Bug fixes

- `ekio_pal(pal, n = length(pal))` routed through `colorRampPalette`,
  which returns an unnamed vector, so `ekio_pal("blue", n = 9)["700"]`
  gave `NA` while `ekio_pal("blue")["700"]` worked. An `n` matching the
  palette length is now a no-op.

## ekioplot 0.5.1

### New features

- [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  now returns an object of class `ekio_palette`, a character vector with
  a custom print method that automatically displays a color swatch in
  interactive sessions. This replaces the need for a separate
  `show_ekio_palette()` function. Use
  [`as.character()`](https://rdrr.io/r/base/character.html) to strip the
  class when only hex codes are needed.

### Deprecations

- `show_all_ekio_palettes()` is deprecated in favor of
  [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md).
  It still works but warns once per session, and is no longer listed on
  the pkgdown reference index.

- `show_ekio_palette()` is deprecated in favor of
  [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  (which auto-displays a swatch on print). It still works but warns once
  per session.

## ekioplot 0.5.0

### Breaking changes

- `gt` moved from `Imports` to `Suggests`. It is only needed by
  `gt_theme_ekio()`, which now prompts to install it on first use via
  [`rlang::check_installed()`](https://rlang.r-lib.org/reference/is_installed.html).
  This drops 43 transitive dependencies (including `V8`, `Rcpp`, `curl`,
  `bslib`, `htmlwidgets`, `reactable`, `knitr`, and `rmarkdown`) from a
  default install, leaving core plotting dependent only on `ggplot2`’s
  tree. Users who style `gt` tables should add `gt` to their own
  dependencies.

- [`ekio_scatterplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_scatterplot.md)
  no longer forces a y = 0 baseline by default (`add_zero = FALSE`).
  Scatter plots whose y values are far from zero were distorted by the
  forced baseline. Pass `add_zero = TRUE` to restore the old behavior.

### Bug fixes

- [`ekio_histogram()`](https://viniciusoike.github.io/ekioplot/reference/ekio_histogram.md)
  now handles transformed x expressions such as `log(mpg)`; previously
  the bin calculation errored on anything other than a bare column name.

### Documentation

- Replaced a dead Imazon reference URL in the `ips_brasil` dataset
  documentation.

## ekioplot 0.4.0

### Breaking changes

- Removed the bundled Shiny app, dropping 8 app-only `Suggests`
  (`bslib`, `colorspace`, `colourpicker`, `forcats`, `ggbump`,
  `patchwork`, `shiny`, `stringr`) and leaving `ekioplot` a lean
  visualization package.

## ekioplot 0.3.1

### Documentation

- Rewrote `README.md` to match the current API (the previous version
  referenced removed font helpers, theme style names, and palette names
  that no longer exist).

### Infrastructure

- Added an `R-CMD-check` GitHub Actions workflow covering Windows,
  macOS, and Linux (release, devel, and oldrel).
- Removed stale repository artifacts and scratch files.

## ekioplot 0.3.0

### Breaking changes

- Complete API overhaul. Palette system, themes, and scales have been
  redesigned with a cleaner, more consistent interface.

### Color system

- Unified palette access through
  [`ekio_pal()`](https://viniciusoike.github.io/ekioplot/reference/ekio_pal.md)
  — all palette types (categorical, small-group, scientific, sequential,
  diverging) are accessible from a single function.
- Added 8 sequential palettes (blue, teal, gray, orange, purple, red,
  green, amber) and 3 diverging palettes (blue_orange, blue_red,
  teal_orange).
- Added curated small-group variants: `duo_warm`, `duo_cool`,
  `trio_bold`, `trio_cool`, `quad_earth`, `quad_vivid`.
- Added scientific palettes: `okabe_ito`, `viridis`, `inferno`,
  `plasma`.
- [`list_ekio_palettes()`](https://viniciusoike.github.io/ekioplot/reference/list_ekio_palettes.md)
  now validates the `type` argument and errors on invalid types.
- `ekio_orange` now has 10 shades (50-900), matching the other color
  scales.

### Themes

- [`theme_ekio()`](https://viniciusoike.github.io/ekioplot/reference/theme_ekio.md)
  rebuilt using ggplot2’s modular `theme_sub_*()` helpers (requires
  ggplot2 \>= 3.5.0).
- Added `theme_ekio_map()` for choropleth and spatial visualizations.

### Scales

- Added continuous scale functions:
  [`scale_color_ekio_c()`](https://viniciusoike.github.io/ekioplot/reference/scale_color_ekio_c.md)
  and
  [`scale_fill_ekio_c()`](https://viniciusoike.github.io/ekioplot/reference/scale_color_ekio_c.md)
  for sequential and diverging palettes.
- British spelling aliases
  ([`scale_colour_ekio_c()`](https://viniciusoike.github.io/ekioplot/reference/scale_color_ekio_c.md),
  [`scale_colour_ekio_d()`](https://viniciusoike.github.io/ekioplot/reference/scale_color_ekio_d.md))
  included.

### Recipe functions

- Added high-level chart builders:
  [`ekio_histogram()`](https://viniciusoike.github.io/ekioplot/reference/ekio_histogram.md),
  [`ekio_lineplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_lineplot.md),
  [`ekio_scatterplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_scatterplot.md),
  [`ekio_barplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_barplot.md),
  [`ekio_areaplot()`](https://viniciusoike.github.io/ekioplot/reference/ekio_areaplot.md).
- Smart aesthetic detection automatically distinguishes static colors
  from variable mappings and applies appropriate scales.

### Tables

- Added `gt_theme_ekio()` for professional gt table styling with EKIO
  branding.
- Fixed `gt_theme_ekio()` crashing on tables without summary rows or row
  groups.

### Datasets

- Added `fuels` dataset (global fuel consumption time series).
- Added `brazil_agriculture`, `brazil_agriculture_states`, `brazil_gdp`,
  and `brazil_population` datasets.
- Added `ips_brasil` dataset (Social Progress Index for Brazilian
  municipalities).

### Other

- Removed `dplyr` dependency.
- Removed `scales` from Imports (not used directly).
- Removed dead code and obsolete prototype files.
- Added Shiny palette explorer app (`inst/shiny-app/`).
- Added test coverage for recipe functions and gt theme.
