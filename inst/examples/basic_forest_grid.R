library(ggforestgrid)

data(example_forest_data)
data(example_forest_colors)

p <- forest_grid(
  data = example_forest_data,
  row = "rowname",
  facet = "facet",
  estimate = "estimate",
  lower = "lower",
  upper = "upper",
  colors = example_forest_colors,
  reference = 1
)

print(p)
