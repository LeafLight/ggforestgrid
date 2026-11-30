#' Create a table-aligned multi-panel forest plot
#'
#' `forest_grid()` builds a complete grid graphic from a long-format data
#' frame. Each facet/index combination receives a forest panel and an aligned
#' statistics column; the left-hand row labels and metadata bar are shared by
#' all panels.
#'
#' @param data A data.frame in long format.
#' @param row Name of the row-label column.
#' @param facet Name of the facet/outcome column.
#' @param index Optional name of a second grouping column. When supplied, each
#'   index is rendered as a subpanel within every facet.
#' @param estimate Name of the point-estimate column.
#' @param lower Name of the lower confidence-limit column.
#' @param upper Name of the upper confidence-limit column.
#' @param colors Named row-colour vector, an unnamed vector with one value per
#'   row, or `NULL` for a default palette.
#' @param palette Built-in palette name used when `colors = NULL`, or a custom
#'   character colour vector. Available built-ins are `"classic"`,
#'   `"okabe_ito"`, `"tableau"`, and `"pastel"`.
#' @param reference Reference value shown as a dotted vertical line.
#' @param x_scales Either `"free"`/`"free_x"` for independently scaled panels
#'   or `"fixed"` for one common x scale.
#' @param x_limits Optional numeric limits, or a named list of limits by facet
#'   or facet/index panel.
#' @param x_breaks Optional numeric breaks, or a named list by panel.
#' @param x_labels Optional labels for `x_breaks`, or a named list by panel.
#' @param point_size Point size in mm.
#' @param ci_linewidth Confidence-interval line width in mm.
#' @param cap_width Height of confidence-interval caps in y units.
#' @param row_fontsize Row-label and statistics font size in points.
#' @param row_fontface Row-label font face; defaults to `"bold"`.
#' @param header_fontsize Header font size in points.
#' @param header_fontface Facet-header font face; defaults to `"bold"`.
#' @param header_fill Header fill colour, or a named vector by facet.
#' @param header_palette Built-in facet-header palette name or a custom colour
#'   vector used when `header_fill = NULL`. Available built-ins are
#'   `"classic"`, `"okabe_ito"`, `"tableau"`, and `"pastel"`.
#' @param index_header_palette Built-in palette used for the second header box
#'   when `index` is supplied. The facet and index boxes are rendered as
#'   separate stacked colour blocks. `"classic"` automatically selects the
#'   coordinated cool-toned `classic_index` palette.
#' @param header_color Header text colour, or a named vector by facet.
#' @param header_inset Horizontal inset of the facet title colour block from
#'   the panel column edges. Numeric values are interpreted as inches; use
#'   `grid::unit(value, "npc")` for a relative inset.
#' @param header_offset Additional distance between the facet title colour
#'   block and the panel frame. Numeric values are interpreted as inches; a
#'   `grid::unit(..., "npc")` value scales with the panel width.
#' @param bar_width Metadata-bar width in inches.
#' @param panel_width Forest-panel width in inches.
#' @param statistics_width Statistics-column width in inches.
#' @param statistics_gap Equal spacer width on both sides of every statistics
#'   column, in inches.
#' @param row_bar_gap Gap between row labels and the metadata colour bar, in
#'   inches.
#' @param row_spacing Spacing between metadata-bar cells, in npc units. Use
#'   zero for a continuous bar.
#' @param row_compression Relative compression of the vertical row positions.
#'   `1` uses the full panel height; smaller values bring rows toward the
#'   centre while leaving balanced top and bottom space.
#' @param compress_frame Whether the recommended export height from
#'   [forest_grid_height()] should shrink with `row_compression`; defaults to
#'   `TRUE`.
#' @param show_ci Whether to draw confidence intervals.
#' @param show_values Whether to draw the aligned statistics text.
#' @param digits Number of decimal places in statistics text.
#' @param stat_label Header text for statistics columns.
#' @param stat_format Optional function `function(estimate, lower, upper,
#'   digits)` returning one text value.
#' @param panel_border_width Forest-panel border width in mm.
#' @param axis_tick_width X-axis tick width in mm.
#' @param axis_fontsize X-axis label font size in points.
#' @param axis_tick_length X-axis tick length in centimetres.
#' @param theme Either a `ggplot2` theme or a list returned by
#'   [forest_grid_theme()].
#' @param ... Reserved for future layout options.
#' @return An object inheriting from `gtable`, `grob`, and `ggforestgrid`.
#' @examples
#' data(example_forest_data)
#' data(example_forest_colors)
#' p <- forest_grid(example_forest_data, colors = example_forest_colors)
#' if (interactive()) print(p)
#' @export
forest_grid <- function(
    data,
    row = "rowname",
    facet = "facet",
    index = NULL,
    estimate = "estimate",
    lower = "lower",
    upper = "upper",
    colors = NULL,
    palette = "classic",
    reference = 1,
    x_scales = "free",
    show_ci = TRUE,
    show_values = TRUE,
    x_limits = NULL,
    x_breaks = NULL,
    x_labels = NULL,
    point_size = 2.8,
    ci_linewidth = 0.8,
    cap_width = 0.18,
    row_fontsize = 14,
    row_fontface = "bold",
    header_fontsize = 15,
    header_fontface = "bold",
    header_fill = NULL,
    header_palette = "classic",
    index_header_palette = "classic",
    header_color = "#FFFFFF",
    header_inset = grid::unit(0.04, "npc"),
    header_offset = grid::unit(0.04, "npc"),
    bar_width = 0.34,
    panel_width = 2.55,
    statistics_width = 1.45,
    statistics_gap = 0.16,
    row_bar_gap = 0.12,
    row_spacing = 0,
    row_compression = 0.70,
    compress_frame = TRUE,
    digits = 2,
    stat_label = "OR (95% CI)",
    stat_format = NULL,
    panel_border_width = 2,
    axis_tick_width = 1,
    axis_fontsize = 15,
    axis_tick_length = 0.30,
    theme = NULL,
    ...) {
  row <- as_column_name(row, "row")
  facet <- as_column_name(facet, "facet")
  estimate <- as_column_name(estimate, "estimate")
  lower <- as_column_name(lower, "lower")
  upper <- as_column_name(upper, "upper")
  if (!is.null(index)) index <- as_column_name(index, "index")
  validate_forest_data(data, row, facet, index, estimate, lower, upper)
  if (!is.numeric(reference) || length(reference) != 1L || is.na(reference) || !is.finite(reference)) {
    stop("`reference` must be one finite numeric value.", call. = FALSE)
  }
  x_scales <- match.arg(x_scales, c("free", "free_x", "fixed"))
  if (!is.logical(show_ci) || length(show_ci) != 1L || is.na(show_ci)) stop("`show_ci` must be TRUE or FALSE.", call. = FALSE)
  if (!is.logical(show_values) || length(show_values) != 1L || is.na(show_values)) stop("`show_values` must be TRUE or FALSE.", call. = FALSE)
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits) || digits < 0 || digits != as.integer(digits)) {
    stop("`digits` must be one non-negative integer.", call. = FALSE)
  }
  if (!is.numeric(point_size) || length(point_size) != 1L || point_size <= 0) stop("`point_size` must be positive.", call. = FALSE)
  if (!is.numeric(ci_linewidth) || length(ci_linewidth) != 1L || ci_linewidth <= 0) stop("`ci_linewidth` must be positive.", call. = FALSE)
  if (!is.numeric(cap_width) || length(cap_width) != 1L || cap_width <= 0) stop("`cap_width` must be positive.", call. = FALSE)
  if (!is.numeric(panel_border_width) || length(panel_border_width) != 1L || panel_border_width <= 0) stop("`panel_border_width` must be positive.", call. = FALSE)
  if (!is.numeric(axis_tick_width) || length(axis_tick_width) != 1L || axis_tick_width <= 0) stop("`axis_tick_width` must be positive.", call. = FALSE)
  if (!is.numeric(axis_fontsize) || length(axis_fontsize) != 1L || axis_fontsize <= 0) stop("`axis_fontsize` must be positive.", call. = FALSE)
  if (!is.numeric(axis_tick_length) || length(axis_tick_length) != 1L || axis_tick_length <= 0) stop("`axis_tick_length` must be positive.", call. = FALSE)
  if (!is.numeric(row_spacing) || length(row_spacing) != 1L || row_spacing < 0 || row_spacing >= 0.5) stop("`row_spacing` must be in [0, 0.5).", call. = FALSE)
  if (!is.numeric(row_compression) || length(row_compression) != 1L || is.na(row_compression) || !is.finite(row_compression) || row_compression <= 0 || row_compression > 1) {
    stop("`row_compression` must be greater than 0 and less than or equal to 1.", call. = FALSE)
  }
  if (!is.logical(compress_frame) || length(compress_frame) != 1L || is.na(compress_frame)) {
    stop("`compress_frame` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(row_bar_gap) || length(row_bar_gap) != 1L || row_bar_gap < 0 || !is.finite(row_bar_gap)) stop("`row_bar_gap` must be a non-negative finite number.", call. = FALSE)
  if (!is.numeric(row_fontsize) || length(row_fontsize) != 1L || row_fontsize <= 0) stop("`row_fontsize` must be positive.", call. = FALSE)
  if (!is.character(row_fontface) || length(row_fontface) != 1L || is.na(row_fontface) || !nzchar(row_fontface)) stop("`row_fontface` must be one non-empty character value.", call. = FALSE)
  if (!is.numeric(header_fontsize) || length(header_fontsize) != 1L || header_fontsize <= 0) stop("`header_fontsize` must be positive.", call. = FALSE)
  if (!is.character(header_fontface) || length(header_fontface) != 1L || is.na(header_fontface) || !nzchar(header_fontface)) stop("`header_fontface` must be one non-empty character value.", call. = FALSE)
  bar_width <- as_inch(bar_width, "bar_width", 0.34)
  panel_width <- as_inch(panel_width, "panel_width", 2.55)
  statistics_width <- as_inch(statistics_width, "statistics_width", 1.45)
  statistics_gap <- as_inch(statistics_gap, "statistics_gap", 0.16)
  header_height_in <- if (is.null(index)) bar_width else max(2 * bar_width + 0.04, 0.73)
  header_inset <- as_header_unit(header_inset, "header_inset")
  header_offset <- as_header_unit(header_offset, "header_offset")
  if (!is.character(stat_label) || length(stat_label) != 1L || is.na(stat_label)) stop("`stat_label` must be one character value.", call. = FALSE)
  rows <- ordered_values(data[[row]], row)
  facets <- ordered_values(data[[facet]], facet)
  indexes <- if (is.null(index)) NULL else ordered_values(data[[index]], index)
  row_colors <- normalise_colors(colors, rows, palette)
  header_palette_values <- normalise_header_palette(header_palette, facets)
  index_header_palette_values <- if (is.null(index)) NULL else normalise_header_palette(index_header_palette, indexes, role = "index")
  theme_info <- resolve_theme(theme)
  if (is.null(theme_info$ggplot_theme)) theme_info$ggplot_theme <- ggplot2::theme()
  if (!is.null(x_limits) && is.numeric(x_limits) && length(x_limits) == 2L) x_limits <- validate_pair(x_limits, "x_limits")
  if (!is.null(x_limits) && is.list(x_limits)) x_limits <- lapply(x_limits, validate_pair, name = "x_limits")
  if (x_scales == "fixed" && is.null(x_limits)) {
    global_values <- c(data[[estimate]], data[[lower]], data[[upper]], reference)
    global_values <- global_values[is.finite(global_values)]
    x_limits <- range(global_values)
    if (x_limits[1] == x_limits[2]) x_limits <- x_limits + c(-0.5, 0.5)
  }
  if (!is.null(x_breaks) && is.list(x_breaks)) {
    if (any(vapply(x_breaks, function(x) !is.numeric(x), logical(1)))) stop("Every entry of `x_breaks` must be numeric.", call. = FALSE)
  } else if (!is.null(x_breaks) && !is.numeric(x_breaks)) stop("`x_breaks` must be numeric or a named list of numeric vectors.", call. = FALSE)
  if (!is.null(x_labels) && is.list(x_labels)) {
    if (any(vapply(x_labels, function(x) !is.character(x), logical(1)))) stop("Every entry of `x_labels` must be character.", call. = FALSE)
  } else if (!is.null(x_labels) && !is.character(x_labels)) stop("`x_labels` must be character or a named list of character vectors.", call. = FALSE)
  row_colours_for_plot <- stats::setNames(rep("#4D4D4D", length(rows)), rev(rows))
  panel_specs <- list()
  layout_row_compression <- if (compress_frame) 1 else row_compression
  panel_pairs <- if (is.null(index)) {
    data.frame(facet = facets, index = NA_character_, stringsAsFactors = FALSE)
  } else {
    expand.grid(facet = facets, index = indexes, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
  }
  n_facets <- length(facets)
  for (i in seq_len(nrow(panel_pairs))) {
    f <- panel_pairs$facet[[i]]
    idx <- if (is.null(index)) NULL else panel_pairs$index[[i]]
    subset_data <- data[as.character(data[[facet]]) == f, , drop = FALSE]
    if (!is.null(index)) subset_data <- subset_data[as.character(subset_data[[index]]) == idx, , drop = FALSE]
    limits_i <- lookup_panel_option(x_limits, f, idx, default = NULL)
    breaks_i <- lookup_panel_option(x_breaks, f, idx, default = NULL)
    labels_i <- lookup_panel_option(x_labels, f, idx, default = NULL)
    if (x_scales == "fixed" && is.null(limits_i)) limits_i <- x_limits
    plot <- panel_plot(
      subset_data, rows, row, estimate, lower, upper, reference,
      limits_i, breaks_i, labels_i, show_ci, point_size, ci_linewidth,
      cap_width, theme_info$ggplot_theme, theme_info$border_color,
      theme_info$grid_color, theme_info$axis_color, theme_info$base_size,
      theme_info$base_family, row_colors, panel_border_width, axis_tick_width,
      axis_fontsize, axis_tick_length, layout_row_compression
    )
    extracted <- extract_panel_grobs(plot)
    header_key <- as.character(f)
    header_fill_i <- resolve_panel_color(header_fill, header_key, unname(header_palette_values[[f]]))
    header_color_i <- resolve_panel_color(header_color, header_key, "#FFFFFF")
    header_label <- f
    index_header_fill_i <- if (is.null(index)) NULL else unname(index_header_palette_values[[idx]])
    statistics <- make_statistics_grob(
      subset_data, rows, row, estimate, lower, upper, digits, stat_format,
      row_fontsize, theme_info$base_family, theme_info$text_color, show_values,
      layout_row_compression
    )
    panel_specs[[i]] <- list(
      panel = extracted$panel,
      axis = extracted$axis,
      panel_width = panel_width,
      header = make_header_grob(
        header_label, header_fill_i, header_color_i, panel_width, header_height_in,
        header_fontsize, theme_info$base_family, theme_info$border_color,
        inset = header_inset, fontface = header_fontface,
        sub_label = if (is.null(index)) NULL else idx,
        sub_fill = index_header_fill_i %||% header_fill_i
      ),
      stat_header = grid::textGrob(
        stat_label,
        x = grid::unit(0.5, "npc"), y = grid::unit(0.5, "npc"),
        just = c("centre", "centre"),
        gp = grid::gpar(col = theme_info$text_color, fontsize = header_fontsize,
          fontfamily = theme_info$base_family, fontface = "bold")
      ),
      statistics = statistics
    )
  }
  label_width_in <- max(vapply(rows, function(label) {
    as.numeric(grid::convertWidth(
      grid::grobWidth(grid::textGrob(
        label,
        gp = grid::gpar(
          fontsize = row_fontsize,
          fontfamily = theme_info$base_family,
          fontface = row_fontface
        )
      )),
      "in",
      valueOnly = TRUE
    ))
  }, numeric(1)))
  label_width <- grid::unit(max(0.8, label_width_in) + 0.18, "in")
  label_grob <- make_row_label_grob(
    rows, row_fontsize, theme_info$base_family, theme_info$text_color, row_fontface,
    row_compression = layout_row_compression
  )
  bar_grob <- make_bar_grob(rows, row_colors, theme_info$border_color, row_spacing, layout_row_compression)
  result <- assemble_forest_gtable(
    rows, row_colors, panel_specs, label_grob, bar_grob, label_width, row_bar_gap, bar_width,
    gap_width = statistics_gap, header_height = grid::unit(header_height_in, "in"),
    header_gap = grid::unit(header_unit_to_inches(header_offset, panel_width), "in"),
    body_height = grid::unit(1, "null"), axis_height = grid::unit(0.35, "in"),
    theme_info = list(statistics_width = statistics_width)
  )
  class(result) <- c("ggforestgrid", class(result))
  result$forest_grid <- list(
    data = data, row = row, facet = facet, index = index,
    estimate = estimate, lower = lower, upper = upper,
    rows = rows, facets = facets, indexes = indexes,
    x_scales = x_scales, reference = reference, digits = digits,
    show_ci = show_ci, show_values = show_values,
    row_compression = row_compression,
    compress_frame = compress_frame
  )
  result
}

#' @export
print.ggforestgrid <- function(x, newpage = TRUE, ...) {
  if (newpage) grid::grid.newpage()
  grid::grid.draw(x)
  invisible(x)
}

