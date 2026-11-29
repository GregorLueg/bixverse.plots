# One line per group of an ATAC fragment profile

One line per group of an ATAC fragment profile

## Usage

``` r
.plot_group_lines(x, x_col, y_col, palette)
```

## Arguments

- x:

  data.table. A table of
  [`bixverse::fragment_profiles_sc()`](https://gregorlueg.github.io/bixverse/reference/fragment_profiles_sc.html)
  with a `group` column.

- x_col:

  String. Column on the x-axis.

- y_col:

  String. Column on the y-axis.

- palette:

  String. Discrete palette for the groups, see
  [`bx_colors()`](https://gregorlueg.github.io/bixverse.plots/reference/bx_colors.md).

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html) object
without labels. The legend is only drawn with more than one group.
