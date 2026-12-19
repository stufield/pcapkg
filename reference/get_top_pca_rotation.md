# Get Top Features by PCA Dimension

Interrogates the rotation in each dimension defined by `dims` and orders
the features by the value of the principal components in that dimension.
Each dimension is represented by a column of the resulting data frame.

## Usage

``` r
get_top_pca_rotation(x, dims = 1:5L, n = 30L)
```

## Arguments

- x:

  A `pca` class object.

- dims:

  `integer(n)`. Vector of which dimensions to interrogate.

- n:

  `integer(1)`. The limit on how many features to report (i.e. the rows
  of the resulting data frame).

## Value

A data frame of the top features ordered by the principal components
given in the selected dimension.

## Author

Stu Field, Michael R. Mehan

## Examples

``` r
pca <- pca(pcapkg:::log10_ft(simdata))
get_top_pca_rotation(pca, n = 10L)
#> # A tibble: 10 × 5
#>    PC1         PC2         PC3         PC4         PC5        
#>    <chr>       <chr>       <chr>       <chr>       <chr>      
#>  1 seq.3865.56 seq.9608.12 seq.3363.21 seq.6615.18 seq.4461.56
#>  2 seq.4487.88 seq.9396.38 seq.8797.98 seq.8797.98 seq.4914.10
#>  3 seq.5994.84 seq.1130.49 seq.4936.96 seq.9297.97 seq.4936.96
#>  4 seq.2277.95 seq.5751.80 seq.8441.53 seq.8993.16 seq.9373.82
#>  5 seq.3459.49 seq.3476.4  seq.9879.88 seq.1942.70 seq.5002.7 
#>  6 seq.4914.10 seq.1942.70 seq.9360.55 seq.9360.55 seq.9396.38
#>  7 seq.8797.98 seq.2260.48 seq.3896.5  seq.5002.7  seq.3476.4 
#>  8 seq.7841.8  seq.8142.63 seq.4330.4  seq.3459.49 seq.4487.88
#>  9 seq.9608.12 seq.4330.4  seq.4579.40 seq.6356.60 seq.2802.68
#> 10 seq.3476.4  seq.2772.14 seq.5751.80 seq.9396.38 seq.9011.72
```
