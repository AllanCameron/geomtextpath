#' Add text to line ranges
#'
#' `geom_textlinerange()` places a text label along the interval drawn by
#' [ggplot2::geom_linerange()]. Map `x`, `ymin`, and `ymax` for vertical
#' ranges, or `y`, `xmin`, and `xmax` for horizontal ranges. Supply a
#' `label` for each range. Text aesthetics are the same as in [geom_textpath()].
#'
#' @inheritParams ggplot2::geom_linerange
#' @inheritParams geom_textpath
#' @param straight Whether letters share a straight baseline. With `NULL`
#'   (the default), the text is straight in linear coordinate systems and
#'   follows the path in non-linear coordinate systems.
#' @eval rd_dots(geom_textlinerange)
#' @return A `Layer` ggproto object that can be added to a plot.
#' @seealso [sibling_layers] for other geoms that place text on paths.
#' @export
#' @md
#' @examples
#' ranges <- data.frame(
#'   group = c("A", "B"),
#'   lower = c(1, 4),
#'   upper = c(3, 8)
#' )
#' ggplot(ranges, aes(x = group, ymin = lower, ymax = upper, label = group)) +
#'   geom_textlinerange()
geom_textlinerange <- function(
  mapping     = NULL,
  data        = NULL,
  stat        = "identity",
  position    = "identity",
  ...,
  orientation = NA,
  lineend     = "butt",
  na.rm       = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  straight    = NULL
) {
  layer(
    data        = data,
    mapping     = mapping,
    stat        = stat,
    geom        = GeomTextlinerange,
    position    = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params      = set_params(
      orientation = orientation,
      lineend     = lineend,
      na.rm       = na.rm,
      straight    = straight,
      ...
    )
  )
}

#' @include geom_textsegment.R
#' @rdname GeomTextpath
#' @format NULL
#' @usage NULL
#' @export
GeomTextlinerange <- ggproto("GeomTextlinerange", GeomTextsegment,

  required_aes = c(GeomLinerange$required_aes, "label"),
  extra_params = c(GeomTextsegment$extra_params, "orientation"),

  setup_params = function(data, params) {
    params <- GeomLinerange$setup_params(data, params)
    GeomTextsegment$setup_params(data, params)
  },

  setup_data = function(data, params) {
    GeomLinerange$setup_data(data, params)
  },

  draw_panel = function(
    data, panel_params, coord,
    lineend = "butt", flipped_aes = FALSE, na.rm = FALSE,
    text_params = static_text_params("text")
  ) {
    data <- flip_data(data, flipped_aes)
    data$xend <- data$x
    data$y <- data$ymin
    data$yend <- data$ymax
    data <- flip_data(data, flipped_aes)
    data <- remove_missing(data, na.rm, c("x", "y", "xend", "yend"),
                           name = "geom_textlinerange")

    GeomTextsegment$draw_panel(
      data, panel_params, coord, lineend = lineend, text_params = text_params
    )
  }
)
