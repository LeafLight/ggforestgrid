data(example_forest_data)
data(example_forest_colors)

test_that("the example data produces an aligned forest grid", {
  p <- forest_grid(example_forest_data, colors = example_forest_colors)
  expect_s3_class(p, "ggforestgrid")
  expect_s3_class(p, "gtable")
  expect_equal(p$forest_grid$rows, unique(example_forest_data$rowname))
  expect_equal(p$forest_grid$facets, unique(example_forest_data$facet))
  expect_equal(p$layout_info$n_panels, 2)
})

test_that("a single facet and custom factor order are supported", {
  d <- example_forest_data[example_forest_data$facet == "END", , drop = FALSE]
  d$rowname <- factor(d$rowname, levels = rev(unique(d$rowname)))
  p <- forest_grid(d, colors = example_forest_colors)
  expect_equal(p$forest_grid$rows, levels(d$rowname))
  expect_equal(p$layout_info$n_panels, 1)
})

test_that("advanced index mode creates facet by index panels", {
  d <- example_forest_data
  d$model <- rep(c("Model A", "Model B"), each = 4)
  p <- forest_grid(d, index = "model", colors = example_forest_colors)
  expect_equal(p$forest_grid$indexes, c("Model A", "Model B"))
  expect_equal(p$layout_info$n_panels, 4)
})

test_that("reference rows without confidence intervals are accepted", {
  p <- forest_grid(example_forest_data, colors = example_forest_colors)
  expect_true(inherits(p, "grob"))
  expect_no_error({
    grid::grid.newpage()
    grid::grid.draw(p)
  })
})

test_that("custom colours and panel scale options are accepted", {
  custom <- c(
    "High IL-6 & High Lp(a)" = "#AA0000",
    "High IL-6 & Low Lp(a)" = "#CC8800",
    "Low IL-6 & High Lp(a)" = "#008844",
    "Low IL-6 & Low Lp(a)" = "#2288CC"
  )
  p <- forest_grid(
    example_forest_data,
    colors = custom,
    x_scales = "fixed",
    x_limits = c(0, 4),
    x_breaks = 0:4
  )
  expect_equal(p$forest_grid$x_scales, "fixed")
})

test_that("built-in palettes are available out of the box", {
  palettes <- forest_grid_palettes()
  expect_true(all(c("classic", "okabe_ito", "tableau", "pastel") %in% names(palettes)))
  expect_gte(length(palettes$classic), 8)
  expect_no_error(forest_grid(example_forest_data, palette = "okabe_ito"))
  expect_error(forest_grid(example_forest_data, palette = "not_a_palette"), "Unknown `palette`")
  header_palettes <- forest_grid_header_palettes()
  expect_true(all(c("classic", "okabe_ito", "tableau", "pastel") %in% names(header_palettes)))
  expect_gte(length(header_palettes$classic), 8)
  expect_gte(length(header_palettes$classic_index), 8)
  expect_no_error(forest_grid(example_forest_data, header_palette = "okabe_ito"))
  expect_error(forest_grid(example_forest_data, header_palette = "not_a_palette"), "Unknown `header_palette`")
})

test_that("header spacing accepts relative grid units", {
  expect_no_error(forest_grid(
    example_forest_data,
    header_inset = grid::unit(0.08, "npc"),
    header_offset = grid::unit(0.02, "npc")
  ))
})

test_that("row compression is stored and validated", {
  p_default <- forest_grid(example_forest_data)
  expect_equal(p_default$forest_grid$row_compression, 0.7)
  p <- forest_grid(example_forest_data, row_compression = 0.9)
  expect_equal(p$forest_grid$row_compression, 0.9)
  expect_error(forest_grid(example_forest_data, row_compression = 0), "greater than 0")
  expect_error(forest_grid(example_forest_data, row_compression = 1.1), "less than or equal to 1")
})

test_that("compressed frames provide a matching export height", {
  p_default <- forest_grid(example_forest_data)
  expect_true(p_default$forest_grid$compress_frame)
  expect_lt(forest_grid_height(p_default, height = 5.6), 5.6)
  p <- forest_grid(example_forest_data, row_compression = 0.6, compress_frame = TRUE)
  expect_lt(forest_grid_height(p, height = 5.6), 5.6)
  expect_equal(forest_grid_height(forest_grid(example_forest_data, compress_frame = FALSE), height = 5.6), 5.6)
  expect_error(forest_grid(example_forest_data, compress_frame = NA), "TRUE or FALSE")
})

test_that("invalid and incomplete data fail clearly", {
  bad <- example_forest_data
  bad$lower[1] <- NA_real_
  expect_error(forest_grid(bad), "both be missing or both be present")
  bad <- example_forest_data
  bad$upper[1] <- 0
  expect_error(forest_grid(bad), "less than or equal")
  expect_error(forest_grid(example_forest_data, row = "missing"), "not found")
})

test_that("long labels and additional facets remain drawable", {
  d <- example_forest_data
  d$rowname <- paste0(d$rowname, " with a deliberately long explanatory label")
  d <- d[rep(seq_len(nrow(d)), length.out = 16), , drop = FALSE]
  d$rowname <- rep(unique(d$rowname)[seq_len(4)], 4)
  d$facet <- rep(c("A", "B", "C", "D"), each = 4)
  d$estimate <- rep(c(1.2, 1.5, 0.8, 1), 4)
  d$lower <- rep(c(1, 1.1, 0.5, NA), 4)
  d$upper <- rep(c(1.5, 2, 1.1, NA), 4)
  p <- forest_grid(d)
  expect_equal(p$layout_info$n_panels, 4)
  expect_no_error({
    grid::grid.newpage()
    grid::grid.draw(p)
  })
})

test_that("TIFF, PDF, and SVG devices can save the result", {
  skip_on_cran()
  p <- forest_grid(example_forest_data, colors = example_forest_colors)
  tiff_file <- tempfile(fileext = ".tiff")
  pdf_file <- tempfile(fileext = ".pdf")
  svg_file <- tempfile(fileext = ".svg")
  ggplot2::ggsave(tiff_file, p, width = 6, height = 3, units = "in", dpi = 72, compression = "lzw")
  ggplot2::ggsave(pdf_file, p, width = 6, height = 3, units = "in")
  ggplot2::ggsave(svg_file, p, width = 6, height = 3, units = "in")
  expect_true(all(file.exists(c(tiff_file, pdf_file, svg_file))))
  expect_gt(file.info(tiff_file)$size, 0)
  expect_gt(file.info(pdf_file)$size, 0)
  expect_gt(file.info(svg_file)$size, 0)
})
