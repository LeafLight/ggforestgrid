# ggforestgrid

[![R-CMD-check](https://github.com/LeafLight/ggforestgrid/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/LeafLight/ggforestgrid/actions/workflows/R-CMD-check.yaml)
[![testthat](https://github.com/LeafLight/ggforestgrid/actions/workflows/testthat.yaml/badge.svg)](https://github.com/LeafLight/ggforestgrid/actions/workflows/testthat.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

`ggforestgrid` builds table-aligned, multi-panel forest plots from a single
long-format data frame. Row labels, metadata colour bars, forest panels, and
statistics columns are assembled as one `grid`/`gtable` graphic.

![Synthetic ggforestgrid example](man/figures/README-example.png)

The figure above is generated from synthetic data included in this README. Its
labels, outcomes, model names, and values are independent of any reference
figure.

### Alternative layouts

Two columns with wider, approximately square forest frames:

![Two-column layout with near-square frames](man/figures/README-example-two-column.png)

Several facets arranged as a compact multi-column figure:

![Multi-column forest plot layout](man/figures/README-example-multi-column.png)

## Installation

Install the development version from a local checkout with:

```r
install.packages("remotes")
remotes::install_local("path/to/ggforestgrid")
```

After publishing the repository, install directly from GitHub with:

```r
remotes::install_github("<owner>/ggforestgrid")
```

## Quick start

The minimum data structure has one row-label column, one facet column, and
three numeric columns for the estimate and confidence limits:

```r
library(ggforestgrid)

dat <- data.frame(
  rowname = c("Low exposure", "Intermediate exposure",
              "High exposure", "Reference group"),
  facet = "Event-free survival",
  estimate = c(0.62, 0.93, 1.48, 1.00),
  lower = c(0.45, 0.67, 1.07, NA),
  upper = c(0.86, 1.25, 2.04, NA)
)

p <- forest_grid(dat, reference = 1)
print(p)
```

The last row demonstrates a reference group: it has an estimate but no
confidence limits. Row and facet order follows factor levels when supplied;
otherwise first appearance is used.

## Facets and a second grouping dimension

Add an `index` column when every outcome should contain multiple aligned
subpanels. The following example uses the same synthetic design as the figure
above, while generating the values programmatically:

```r
rows <- c("Low exposure", "Intermediate exposure",
          "High exposure", "Reference group")
facets <- c("Event-free survival", "Hospital readmission")
models <- c("Unadjusted", "Adjusted")

dat <- expand.grid(
  rowname = rows,
  facet = facets,
  model = models,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)

base_est <- c(
  "Low exposure" = 0.62,
  "Intermediate exposure" = 0.93,
  "High exposure" = 1.48,
  "Reference group" = 1
)
facet_mult <- c("Event-free survival" = 1.18,
                "Hospital readmission" = 0.86)
model_mult <- c("Unadjusted" = 1, "Adjusted" = 1.13)

dat$estimate <- base_est[dat$rowname] * facet_mult[dat$facet] * model_mult[dat$model]
dat$estimate[dat$rowname == "Reference group"] <- 1
dat$lower <- ifelse(dat$rowname == "Reference group", NA, dat$estimate * 0.72)
dat$upper <- ifelse(dat$rowname == "Reference group", NA, dat$estimate * 1.34)

forest_grid(dat, index = "model", reference = 1)
```

Each facet/index combination receives its own forest panel. Missing
combinations remain as aligned empty panels, which is useful when comparing
incomplete model sets.

## Palettes and styling

The default row palette is `classic`. Other built-in choices are
`okabe_ito`, `tableau`, and `pastel`:

```r
forest_grid(dat, index = "model", palette = "okabe_ito")
forest_grid_palettes()
forest_grid_header_palettes()
```

Facet headers and index headers have separate palettes. With the default
`header_palette = "classic"` and `index_header_palette = "classic"`, the
package uses coordinated warm and cool colour sets. Custom `colors`,
`header_fill`, or palette vectors take precedence over built-ins.

Common layout controls include:

- `panel_width` and `statistics_width` for panel and text-column widths;
- `statistics_gap` for equal spacing around statistics columns;
- `header_inset` and `header_offset` for relative header spacing;
- `panel_border_width`, `axis_tick_width`, and `axis_tick_length` for frame and
  tick styling;
- `row_fontsize`, `header_fontsize`, and `axis_fontsize` for typography.

By default, `header_inset` and `header_offset` use relative panel units. An
explicit relative unit can be supplied with `grid::unit()`:

```r
forest_grid(
  dat,
  header_inset = grid::unit(0.04, "npc"),
  header_offset = grid::unit(0.04, "npc")
)
```

## Scales and export

`x_scales = "free"` is the default, so each panel chooses its own x range.
Use `x_scales = "fixed"`, `x_limits`, `x_breaks`, or `x_labels` for a common
or explicitly controlled scale.

The return value is both a `gtable` and a grid grob. It can be printed or
passed directly to `ggsave()`:

```r
ggplot2::ggsave(
  "forest_plot.pdf", p,
  width = 8, height = 5, units = "in"
)
```

For many facets, set the output dimensions explicitly. `ggsave()` does not
automatically infer the ideal page size from the number of panels.

## Development

Run the test suite from the package root with:

```r
devtools::test()
R CMD check .
```

## License

MIT © ggforestgrid authors.
