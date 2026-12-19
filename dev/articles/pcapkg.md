# Introduction to pcapkg

The `pcapkg` package contains the general functions necessary for the
unsupervised exploratory analysis of high-dimensional proteomic data
using Principal Component Analysis (PCA). Primary tools related to
calculation of principal components and the visualization of rotation
(loadings) and projection spaces of these components.

------------------------------------------------------------------------

## Useful functions in `pcapkg`

- [`pca()`](https://stufield.github.io/pcapkg/dev/reference/pca.md)
  - perform principal component analysis (PCA) on a matrix of
    high-dimensional proteomic data.
- [`plot_scree()`](https://stufield.github.io/pcapkg/dev/reference/pca.md)
  - generate a “scree”-plot of the top variances for a `pca` class
    object.
- [`plot_rotation()`](https://stufield.github.io/pcapkg/dev/reference/plot_rotation.md),
  [`plot_projection()`](https://stufield.github.io/pcapkg/dev/reference/plot_projection.md)
  - plot specific rotation and projection space objects
- `get_*()`
  - various “getter” functions to retrieve features from the PCA.

------------------------------------------------------------------------

## The PCA

Perform principal component analysis (PCA) on a 2-dim data matrix, via
the decomposition of the variance-covariance matrix (`SVD`). Some
modification of the standard
[`stats::prcomp()`](https://rdrr.io/r/stats/prcomp.html) is performed.
Data transformations (e.g. centering and/or scaling) can be performed
via its arguments.

``` r

pr <- pca(pcapkg:::log10_ft(simdata))
pr
#> ── PCA Object ─────────────────────────────────────────────────────────
#> Rotation                 40 x 49 (PC1:PC40)
#> Projection               100 x 56 (PC1:PC40)
#> Projection variables     '.id', 'id', 'class_response', 'reg_response', 'time', 'status', 'SampleId', 'SlideId', 'Subarray', 'SiteId', 'age', 'gender', 'HybControlNormScale', 'NormScale_40', 'NormScale_0_005', 'NormScale_1'
#> ═══════════════════════════════════════════════════════════════════════
```

## Plotting

There are convenient plotting methods for both the `rotation` and
`projection` spaces.

### Rotation space

``` r

plot(pr, "r", identify = TRUE)
```

![](pcapkg_files/figure-html/rotation-1.png)

### Projection space

``` r

plot(pr, "p", color = SiteId)                   # unquoted string!
```

![](pcapkg_files/figure-html/projection-1.png)

``` r

plot(pr, "p", color = SiteId, id.labels = id)   # with labels
```

![](pcapkg_files/figure-html/projection-2.png)

### Combine rotation and projection

``` r

rot  <- plot(pr, "r", identify = TRUE)
proj <- plot(pr, "p", color = SiteId, id.labels = id) +
  theme(legend.position = "top")
rot + proj
```

![](pcapkg_files/figure-html/combo-1.png)

### Corresponding `Scree` plots

``` r

a <- plot_scree(pr, n = 10L)
b <- plot_scree(pr, n = 10L, type = "l")
a + b
```

![](pcapkg_files/figure-html/scree-1.png)
