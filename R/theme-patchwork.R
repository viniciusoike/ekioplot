#' Theme for patchwork annotations
#'
#' Returns the plot-level parts of [theme_ekio()] for use with
#' `patchwork::plot_annotation(theme = )`. The theme colors the outer canvas
#' and styles titles without changing the panels or axes of child plots.
#'
#' @param background Character. Background surface accepted by [theme_ekio()].
#' @param ... Additional arguments passed to [theme_ekio()].
#' @return A partial ggplot2 theme.
#' @seealso [theme_ekio()]
#' @export
#' @examples
#' theme_ekio_patchwork(background = "offwhite")
theme_ekio_patchwork <- function(background = "offwhite", ...) {
  base <- theme_ekio(background = background, ...)

  # Resolve relative sizes here: patchwork would otherwise apply them to its
  # own base size and ignore `base_size`
  return(
    ggplot2::theme(
      plot.background = base$plot.background,
      plot.title = ggplot2::calc_element("plot.title", base),
      plot.subtitle = ggplot2::calc_element("plot.subtitle", base),
      plot.caption = ggplot2::calc_element("plot.caption", base),
      plot.margin = base$plot.margin
    )
  )
}
