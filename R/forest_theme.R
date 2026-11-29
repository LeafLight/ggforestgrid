#' Theme settings for `forest_grid()`
#'
#' This helper returns a small list of theme/layout defaults that can be passed
#' to `forest_grid()` through `theme`. It is deliberately separate from a
#' `ggplot2::theme()` object because row labels, headers, and metadata bars are
#' drawn by grid and are not ordinary ggplot panels.
#'
#' @param base_size Base font size in points.
#' @param base_family Font family passed to grid text grobs.
#' @param text_color Default text colour.
#' @param grid_color Colour of the major vertical grid lines.
#' @param border_color Colour of panel borders.
#' @param axis_color Colour of x-axis text and ticks.
#' @return A list suitable for `forest_grid(theme = ...)`.
#' @export
forest_grid_theme <- function(
    base_size = 12,
    base_family = "",
    text_color = "#111111",
    grid_color = "#E6E6E6",
    border_color = "#222222",
    axis_color = "#222222") {
  if (!is.numeric(base_size) || length(base_size) != 1L || base_size <= 0) {
    stop("`base_size` must be one positive number.", call. = FALSE)
  }
  list(
    base_size = base_size,
    base_family = base_family,
    text_color = text_color,
    grid_color = grid_color,
    border_color = border_color,
    axis_color = axis_color
  )
}

#' Built-in colour palettes for `forest_grid()`
#'
#' @return A named list of character colour vectors.
#' @export
forest_grid_palettes <- function() {
  list(
    classic = c("#C62845", "#F39A27", "#27A85B", "#299BD6", "#7B61A8", "#8C564B", "#6B7280", "#E76F51"),
    okabe_ito = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#F0E442", "#000000"),
    tableau = c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F", "#EDC949", "#B07AA1", "#FF9DA7"),
    pastel = c("#8DD3C7", "#FFFFB3", "#BEBADA", "#FB8072", "#80B1D3", "#FDB462", "#B3DE69", "#FCCDE5")
  )
}

#' Built-in facet-header colour palettes for `forest_grid()`
#'
#' @return A named list of character colour vectors.
#' @export
forest_grid_header_palettes <- function() {
  list(
    classic = c("#C73562", "#E49A3A", "#4C78A8", "#59A14F", "#8C6BB1", "#7A5195", "#8C564B", "#355C7D"),
    classic_index = c("#2F6690", "#1B998B", "#6A4C93", "#3A7D44", "#264653", "#577590", "#5E548E", "#386641"),
    okabe_ito = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9"),
    tableau = c("#4E79A7", "#F28E2B", "#E15759", "#59A14F", "#B07AA1", "#76B7B2"),
    pastel = c("#6C8EBF", "#D98C3F", "#79A87A", "#9B84B7", "#C86B61", "#6BA6A6")
  )
}

resolve_theme <- function(theme) {
  defaults <- forest_grid_theme()
  if (is.null(theme)) return(defaults)
  if (inherits(theme, "theme")) {
    return(utils::modifyList(defaults, list(ggplot_theme = theme)))
  }
  if (!is.list(theme)) stop("`theme` must be NULL, a ggplot2 theme, or a list from `forest_grid_theme()`.", call. = FALSE)
  utils::modifyList(defaults, theme)
}

resolve_panel_color <- function(value, key, fallback) {
  if (length(value) == 1L) return(value)
  if (!is.null(names(value)) && key %in% names(value)) return(unname(value[[key]]))
  fallback
}

make_header_grob <- function(label, fill, color, width, height, fontsize, family, border_color,
                             inset = 0.05, fontface = "bold", sub_label = NULL,
                             sub_fill = fill) {
  label <- as.character(label)
  inset <- as_header_unit(inset, "header_inset")
  header_width <- max(
    0.01,
    width - 2 * header_unit_to_inches(inset, width)
  )
  make_box <- function(text, box_fill, y, box_height) {
    grid::grobTree(
      grid::rectGrob(
        x = grid::unit(0.5, "npc"),
        y = grid::unit(y, "npc"),
        width = grid::unit(header_width, "in"),
        height = grid::unit(box_height, "in"),
        gp = grid::gpar(fill = box_fill, col = border_color, lwd = 1.1)
      ),
      grid::textGrob(
        text,
        x = grid::unit(0.5, "npc"),
        y = grid::unit(y, "npc"),
        just = "centre",
        gp = grid::gpar(col = color, fontsize = fontsize, fontfamily = family, fontface = fontface)
      )
    )
  }
  children <- if (is.null(sub_label)) {
    list(make_box(label, fill, 0.5, height))
  } else {
    box_gap <- min(0.04, height * 0.08)
    box_height <- max(0.01, (height - box_gap) / 2)
    list(
      make_box(label, fill, 1 - box_height / (2 * height), box_height),
      make_box(as.character(sub_label), sub_fill, box_height / (2 * height), box_height)
    )
  }
  grid::gTree(
    children = do.call(grid::gList, children),
    vp = grid::viewport(width = grid::unit(width, "in"), height = grid::unit(height, "in"))
  )
}

