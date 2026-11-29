# Tn5 insertions around the TSSs

Signac's `TSSPlot()`, one line per group.

## Usage

``` r
tss_profile_plot_sc(x, value = c("enrichment", "insertions"), palette = "main")
```

## Arguments

- x:

  data.table. The `tss` element of
  [`bixverse::fragment_profiles_sc()`](https://gregorlueg.github.io/bixverse/reference/fragment_profiles_sc.html),
  with `group`, `offset`, `insertions` and `enrichment`.

- value:

  String. One of `c("enrichment", "insertions")`: enrichment over the
  flank background, or the raw insertions.

- palette:

  String. Discrete palette for the groups, see
  [`bx_colors()`](https://gregorlueg.github.io/bixverse.plots/reference/bx_colors.md).

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.
