# Internal helpers ---------------------------------------------------------

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Calculate an export height for a compressed forest grid
#'
#' When `compress_frame = TRUE`, use this helper to reduce the output canvas
#' while preserving the fixed header, gap, and axis components. The body and
#' the frame then shrink with `row_compression` instead of leaving extra blank
#' space around the compressed rows.
#'
#' @param plot A `ggforestgrid` object returned by [forest_grid()].
#' @param height Reference output height in inches before compression.
#' @return One numeric height in inches.
#' @export
forest_grid_height <- function(plot, height = 7) {
  if (!inherits(plot, "ggforestgrid")) {
    stop("`plot` must be a `ggforestgrid` object.", call. = FALSE)
  }
  if (!is.numeric(height) || length(height) != 1L || is.na(height) || !is.finite(height) || height <= 0) {
    stop("`height` must be one positive finite number in inches.", call. = FALSE)
  }
  if (!isTRUE(plot$forest_grid$compress_frame)) return(as.numeric(height))
  fixed_height <- grid::convertHeight(
    sum(plot$heights[c(1L, 2L, 4L)]),
    "in",
    valueOnly = TRUE
  )
  if (height <= fixed_height) {
    stop("`height` must exceed the fixed header, gap, and axis height.", call. = FALSE)
  }
  fixed_height + (height - fixed_height) * plot$forest_grid$row_compression
}

utils::globalVariables(".data")

as_column_name <- function(x, arg) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop(sprintf("`%s` must be a single non-empty column name.", arg), call. = FALSE)
  }
  x
}

ordered_values <- function(x, arg) {
  if (is.factor(x)) {
    values <- levels(x)
    used <- unique(as.character(x[!is.na(x)]))
    values <- values[values %in% used]
  } else {
    values <- unique(as.character(x[!is.na(x)]))
  }
  if (!length(values)) {
    stop(sprintf("`%s` must contain at least one non-missing value.", arg), call. = FALSE)
  }
  values
}

validate_numeric_column <- function(x, name) {
  if (!is.numeric(x)) {
    stop(sprintf("Column `%s` must be numeric.", name), call. = FALSE)
  }
  invisible(TRUE)
}

validate_forest_data <- function(data, row, facet, index, estimate, lower, upper) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame or tibble.", call. = FALSE)
  }
  cols <- names(data)
  requested <- c(row, facet, estimate, lower, upper, index)
  requested <- requested[!is.null(requested)]
  missing_cols <- setdiff(requested, cols)
  if (length(missing_cols)) {
    stop(
      sprintf("Column%s not found in `data`: %s.",
        if (length(missing_cols) == 1L) "" else "s",
        paste(sprintf("`%s`", missing_cols), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  if (!nrow(data)) {
    stop("`data` must contain at least one row.", call. = FALSE)
  }
  if (anyNA(data[[row]]) || any(!nzchar(trimws(as.character(data[[row]]))))) {
    stop(sprintf("Column `%s` cannot contain missing or empty row labels.", row), call. = FALSE)
  }
  if (anyNA(data[[facet]]) || any(!nzchar(trimws(as.character(data[[facet]]))))) {
    stop(sprintf("Column `%s` cannot contain missing or empty facet labels.", facet), call. = FALSE)
  }
  if (!is.null(index) && (anyNA(data[[index]]) || any(!nzchar(trimws(as.character(data[[index]])))))) {
    stop(sprintf("Column `%s` cannot contain missing or empty index labels.", index), call. = FALSE)
  }
  validate_numeric_column(data[[estimate]], estimate)
  validate_numeric_column(data[[lower]], lower)
  validate_numeric_column(data[[upper]], upper)
  if (any(!is.finite(data[[estimate]]))) {
    stop(sprintf("Column `%s` must contain only finite values.", estimate), call. = FALSE)
  }
  partial_ci <- xor(is.na(data[[lower]]), is.na(data[[upper]]))
  if (any(partial_ci)) {
    stop(
      sprintf("Columns `%s` and `%s` must both be missing or both be present for every row.", lower, upper),
      call. = FALSE
    )
  }
  has_ci <- !is.na(data[[lower]])
  if (any(!is.finite(data[[lower]][has_ci])) || any(!is.finite(data[[upper]][has_ci]))) {
    stop(sprintf("Columns `%s` and `%s` must contain finite values when supplied.", lower, upper), call. = FALSE)
  }
  if (any(data[[lower]][has_ci] > data[[upper]][has_ci])) {
    stop(sprintf("Every `%s` value must be less than or equal to its `%s` value.", lower, upper), call. = FALSE)
  }
  key <- paste(
    as.character(data[[row]]),
    as.character(data[[facet]]),
    if (is.null(index)) "" else as.character(data[[index]]),
    sep = "\r"
  )
  if (anyDuplicated(key)) {
    stop("Each row/facet/index combination must occur at most once.", call. = FALSE)
  }
  invisible(TRUE)
}

normalise_colors <- function(colors, rows, palette = "classic") {
  n <- length(rows)
  if (is.null(colors)) {
    if (is.character(palette) && length(palette) == 1L) {
      available <- forest_grid_palettes()
      if (!palette %in% names(available)) {
        stop(
          sprintf("Unknown `palette` '%s'. Choose from: %s.", palette, paste(names(available), collapse = ", ")),
          call. = FALSE
        )
      }
      palette <- available[[palette]]
    }
    if (!is.character(palette) || !length(palette)) {
      stop("`palette` must be a built-in palette name or a non-empty colour vector.", call. = FALSE)
    }
    if (length(palette) < n) palette <- grDevices::colorRampPalette(palette)(n)
    return(stats::setNames(unname(palette[seq_len(n)]), rows))
  }
  if (!is.character(colors) || !length(colors)) {
    stop("`colors` must be NULL or a non-empty character vector.", call. = FALSE)
  }
  if (is.null(names(colors)) || any(!nzchar(names(colors)))) {
    if (length(colors) != n) {
      stop("An unnamed `colors` vector must have one colour per row.", call. = FALSE)
    }
    colors <- stats::setNames(colors, rows)
  } else {
    missing_colors <- setdiff(rows, names(colors))
    if (length(missing_colors)) {
      stop(sprintf("`colors` is missing entries for: %s.", paste(missing_colors, collapse = ", ")), call. = FALSE)
    }
    colors <- colors[rows]
  }
  bad <- vapply(colors, function(x) {
    tryCatch({ grDevices::col2rgb(x); FALSE }, error = function(e) TRUE)
  }, logical(1))
  if (any(bad)) {
    stop(sprintf("Invalid colour value(s) for: %s.", paste(names(colors)[bad], collapse = ", ")), call. = FALSE)
  }
  colors
}

normalise_header_palette <- function(palette, facets, role = c("facet", "index")) {
  role <- match.arg(role)
  if (is.character(palette) && length(palette) == 1L) {
    available <- forest_grid_header_palettes()
    if (identical(role, "index") && identical(palette, "classic")) palette <- "classic_index"
    if (!palette %in% names(available)) {
      stop(
        sprintf("Unknown `header_palette` '%s'. Choose from: %s.", palette, paste(names(available), collapse = ", ")),
        call. = FALSE
      )
    }
    palette <- available[[palette]]
  }
  if (!is.character(palette) || !length(palette)) {
    stop("`header_palette` must be a built-in palette name or a non-empty colour vector.", call. = FALSE)
  }
  if (length(palette) < length(facets)) palette <- grDevices::colorRampPalette(palette)(length(facets))
  bad <- vapply(palette, function(x) {
    tryCatch({ grDevices::col2rgb(x); FALSE }, error = function(e) TRUE)
  }, logical(1))
  if (any(bad)) stop("`header_palette` contains invalid colour values.", call. = FALSE)
  stats::setNames(unname(palette[seq_along(facets)]), facets)
}

panel_key <- function(facet, index = NULL) {
  if (is.null(index)) as.character(facet) else paste(as.character(facet), as.character(index), sep = "\r")
}

lookup_panel_option <- function(option, facet, index, default = NULL) {
  if (is.null(option)) return(default)
  if (is.numeric(option) && length(option) == 2L) return(option)
  key <- panel_key(facet, index)
  facet_key <- as.character(facet)
  index_key <- if (is.null(index)) NULL else as.character(index)
  if (is.list(option)) {
    if (!is.null(names(option)) && key %in% names(option)) return(option[[key]])
    if (!is.null(names(option)) && facet_key %in% names(option)) return(option[[facet_key]])
    if (!is.null(index_key) && !is.null(names(option)) && index_key %in% names(option)) return(option[[index_key]])
    return(default)
  }
  option
}

format_number <- function(x, digits) {
  if (is.na(x)) return(NA_character_)
  formatC(x, format = "f", digits = digits, big.mark = "", drop0trailing = FALSE)
}

format_statistic <- function(estimate, lower, upper, digits, formatter = NULL) {
  if (is.function(formatter)) {
    value <- formatter(estimate, lower, upper, digits)
    if (length(value) != 1L || is.na(value)) {
      stop("`stat_format` must return one non-missing character value per observation.", call. = FALSE)
    }
    return(as.character(value))
  }
  est <- format_number(estimate, digits)
  if (is.na(lower) || is.na(upper)) return(est)
  sprintf("%s (%s - %s)", est, format_number(lower, digits), format_number(upper, digits))
}

as_inch <- function(x, name, default) {
  x <- x %||% default
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) || x <= 0) {
    stop(sprintf("`%s` must be one positive finite number in inches.", name), call. = FALSE)
  }
  x
}

as_header_unit <- function(x, name) {
  if (inherits(x, "unit") && length(x) == 1L) {
    type <- grid::unitType(x)
    if (type %in% c("npc", "inches", "cm", "mm", "points", "picas")) return(x)
  }
  if (is.numeric(x)) {
    if (length(x) != 1L || is.na(x) || !is.finite(x) || x < 0) {
      stop(sprintf("`%s` must be a non-negative finite number or a grid unit.", name), call. = FALSE)
    }
    return(grid::unit(x, "in"))
  }
  stop(sprintf("`%s` must be a non-negative number in inches or a length-one grid unit.", name), call. = FALSE)
}

header_unit_to_inches <- function(x, panel_width) {
  type <- grid::unitType(x)
  value <- as.numeric(x)
  switch(
    type,
    npc = value * panel_width,
    inches = value,
    cm = value / 2.54,
    mm = value / 25.4,
    points = value / 72,
    picas = value / 6,
    stop("Unsupported header spacing unit.", call. = FALSE)
  )
}

validate_pair <- function(x, name) {
  if (!is.numeric(x) || length(x) != 2L || anyNA(x) || any(!is.finite(x)) || x[1] >= x[2]) {
    stop(sprintf("`%s` must be a finite numeric vector of length two in increasing order.", name), call. = FALSE)
  }
  x
}

