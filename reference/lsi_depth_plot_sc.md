# Correlation of each LSI component with sequencing depth

Signac's `DepthCor()`. A component that tracks sequencing depth carries
depth, not biology; components the LSI left out of the embedding are
drawn hollow.

## Usage

``` r
lsi_depth_plot_sc(x, threshold = 0.75)
```

## Arguments

- x:

  data.table. Output of
  [`bixverse::get_lsi_depth_cor()`](https://gregorlueg.github.io/bixverse/reference/get_lsi_depth_cor.html),
  with `component` and `depth_cor`, and optionally the logical
  `dropped`.

- threshold:

  Numeric. Dashed guides at `+-threshold`. Between 0 and 1.

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.
