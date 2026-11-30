row_grob_positions <- function(rows, compression = 1) {
  n <- length(rows)
  base <- (rev(seq_len(n)) - 0.5) / n
  stats::setNames(0.5 + (base - 0.5) * compression, rows)
}

make_row_label_grob <- function(rows, fontsize, family, color, fontface = "bold", hjust = 1,
                                lineheight = 1.05, row_compression = 1) {
  n <- length(rows)
  ys <- unname(row_grob_positions(rows, row_compression))
  children <- lapply(seq_along(rows), function(i) {
    grid::textGrob(
      rows[[i]],
      x = grid::unit(if (hjust == 1) 1 else if (hjust == 0) 0 else 0.5, "npc"),
      y = grid::unit(ys[[i]], "npc"),
      just = c(if (hjust == 1) "right" else if (hjust == 0) "left" else "centre", "centre"),
      gp = grid::gpar(col = color, fontsize = fontsize, fontfamily = family, fontface = fontface, lineheight = lineheight)
    )
  })
  do.call(grid::grobTree, children)
}

make_bar_grob <- function(rows, colors, border_color, inset = 0, row_compression = 1) {
  n <- length(rows)
  ys <- unname(row_grob_positions(rows, row_compression))
  children <- lapply(seq_along(rows), function(i) {
    grid::rectGrob(
      x = grid::unit(0.5, "npc"),
      y = grid::unit(ys[[i]], "npc"),
      width = grid::unit(1 - inset * 2, "npc"),
      height = grid::unit((1 - inset * 2) * row_compression / n, "npc"),
      gp = grid::gpar(fill = unname(colors[[rows[[i]]]]), col = border_color, lwd = 2)
    )
  })
  do.call(grid::grobTree, children)
}

make_statistics_grob <- function(data, rows, row_col, estimate_col, lower_col, upper_col,
                                 digits, formatter, fontsize, family, color, show_values,
                                 row_compression = 1) {
  n <- length(rows)
  ys <- unname(row_grob_positions(rows, row_compression))
  children <- lapply(seq_along(rows), function(i) {
    row_data <- data[data[[row_col]] == rows[[i]], , drop = FALSE]
    if (!show_values || !nrow(row_data)) return(NULL)
    grid::textGrob(
      format_statistic(
        row_data[[estimate_col]][[1]],
        row_data[[lower_col]][[1]],
        row_data[[upper_col]][[1]],
        digits,
        formatter
      ),
      x = grid::unit(0.5, "npc"),
      y = grid::unit(ys[[i]], "npc"),
      just = c("centre", "centre"),
      gp = grid::gpar(col = color, fontsize = fontsize, fontfamily = family)
    )
  })
  children <- children[!vapply(children, is.null, logical(1))]
  if (!length(children)) return(grid::nullGrob())
  do.call(grid::grobTree, children)
}

make_blank_grob <- function() grid::nullGrob()

panel_plot <- function(data, rows, row_col, estimate_col, lower_col, upper_col,
                       reference, x_limits, x_breaks, x_labels, show_ci, point_size,
                       ci_linewidth, cap_width, panel_theme, panel_border, grid_color,
                       axis_color, base_size, base_family, row_colors, panel_border_width,
                       axis_tick_width, axis_fontsize, axis_tick_length, row_compression = 1) {
  data[[row_col]] <- factor(data[[row_col]], levels = rev(rows))
  row_y <- row_grob_positions(rows, row_compression)
  data$.ggforestgrid_y <- unname(row_y[as.character(data[[row_col]])] * length(rows) + 0.5)
  has_ci <- !is.na(data[[lower_col]]) & !is.na(data[[upper_col]])
  p <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[estimate_col]], y = .data$.ggforestgrid_y)) +
    ggplot2::geom_vline(xintercept = reference, linetype = "dotted", linewidth = 0.65, colour = "#222222") +
    ggplot2::geom_point(ggplot2::aes(colour = .data[[row_col]]), size = point_size, show.legend = FALSE, na.rm = TRUE)
  if (show_ci && any(has_ci)) {
    ci_data <- data[has_ci, , drop = FALSE]
    p <- p +
      ggplot2::geom_errorbar(
        data = ci_data,
        ggplot2::aes(
          xmin = .data[[lower_col]], xmax = .data[[upper_col]],
          y = .data$.ggforestgrid_y, colour = .data[[row_col]]
        ),
        width = cap_width,
        orientation = "y",
        linewidth = ci_linewidth,
        show.legend = FALSE,
        inherit.aes = FALSE,
        na.rm = TRUE
      )
  }
  p <- p + ggplot2::scale_colour_manual(values = stats::setNames(unname(row_colors[rev(rows)]), rev(rows)), limits = rev(rows), drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0.5, length(rows) + 0.5), breaks = NULL, expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = grid_color, linewidth = 0.35),
      panel.border = ggplot2::element_rect(colour = panel_border, fill = NA, linewidth = panel_border_width),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(
        colour = axis_color, size = axis_fontsize, face = "bold"
      ),
      axis.ticks.x = ggplot2::element_line(colour = axis_color, linewidth = axis_tick_width),
      axis.ticks.length = grid::unit(axis_tick_length, "cm"),
      axis.title = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(0, 0, 0, 0, unit = "pt")
    )
  if (!is.null(panel_theme)) p <- p + panel_theme
  if (!is.null(x_limits)) p <- p + ggplot2::coord_cartesian(xlim = x_limits, expand = TRUE)
  if (!is.null(x_breaks) || !is.null(x_labels)) {
    p <- p + ggplot2::scale_x_continuous(breaks = x_breaks, labels = x_labels)
  }
  p
}

extract_panel_grobs <- function(plot) {
  gt <- ggplot2::ggplotGrob(plot)
  panel_idx <- which(gt$layout$name == "panel")
  axis_idx <- which(gt$layout$name == "axis-b")
  if (!length(panel_idx) || !length(axis_idx)) stop("Could not extract the ggplot2 panel or x-axis grob.", call. = FALSE)
  list(
    panel = gt$grobs[[panel_idx[[1]]]],
    axis = gt$grobs[[axis_idx[[1]]]],
    panel_width = gt$widths[gt$layout$l[panel_idx[[1]]]],
    axis_height = sum(gt$heights[gt$layout$t[axis_idx[[1]]]:gt$layout$b[axis_idx[[1]]]])
  )
}

assemble_forest_gtable <- function(rows, row_colors, panels, label_grob, bar_grob,
                                   label_width, label_bar_gap, bar_width, gap_width, header_height,
                                   header_gap, body_height, axis_height, theme_info) {
  n_panels <- length(panels)
  widths <- grid::unit.c(
    label_width,
    grid::unit(label_bar_gap, "in"),
    grid::unit(bar_width, "in"),
    grid::unit(gap_width, "in")
  )
  top_grobs <- list(
    grid::nullGrob(),
    grid::nullGrob(),
    grid::nullGrob(),
    grid::nullGrob()
  )
  body_grobs <- list(label_grob, grid::nullGrob(), bar_grob, grid::nullGrob())
  axis_grobs <- list(grid::nullGrob(), grid::nullGrob(), grid::nullGrob(), grid::nullGrob())
  for (i in seq_len(n_panels)) {
    widths <- grid::unit.c(
      widths,
      grid::unit(panels[[i]]$panel_width, "in"),
      grid::unit(gap_width, "in"),
      grid::unit(theme_info$statistics_width, "in"),
      grid::unit(gap_width, "in")
    )
    top_grobs <- c(top_grobs, list(
      panels[[i]]$header, grid::nullGrob(), panels[[i]]$stat_header, grid::nullGrob()
    ))
    body_grobs <- c(body_grobs, list(
      panels[[i]]$panel, grid::nullGrob(), panels[[i]]$statistics, grid::nullGrob()
    ))
    axis_grobs <- c(axis_grobs, list(
      panels[[i]]$axis, grid::nullGrob(), grid::nullGrob(), grid::nullGrob()
    ))
  }
  g <- gtable::gtable(
    widths = widths,
    heights = grid::unit.c(header_height, header_gap, body_height, axis_height),
    name = "ggforestgrid"
  )
  g <- gtable::gtable_add_grob(
    g,
    grid::rectGrob(gp = grid::gpar(fill = "white", col = NA)),
    t = 1, l = 1, b = 4, r = length(widths),
    z = -Inf, name = "background", clip = "off"
  )
  for (j in seq_along(top_grobs)) {
    g <- gtable::gtable_add_grob(g, top_grobs[[j]], t = 1, l = j, name = paste0("header-", j), clip = "off")
    g <- gtable::gtable_add_grob(g, body_grobs[[j]], t = 3, l = j, name = paste0("body-", j), clip = "off")
    g <- gtable::gtable_add_grob(g, axis_grobs[[j]], t = 4, l = j, name = paste0("axis-", j), clip = "off")
  }
  g$layout_info <- list(rows = rows, row_colors = row_colors, n_panels = n_panels)
  g
}

