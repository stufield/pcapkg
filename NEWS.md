# pcapkg (development version)

*

# pcapkg 0.1.0

## Breaking changes :warning:

No function is removed or renamed, and no argument is removed.
These calls used to run (or to give a wrong result) and now
give a different result or an error:

| Call                                                                                                                                          | Before                                                                                                     | Now                                                                                      |
|-----------------------------------------------------------------------------------------------------------------------------------------------|------------------------------------------------------------------------------------------------------------|------------------------------------------------------------------------------------------|
| `get_top_pca_rotation()`                                                                                                                      | The row numbers of the rotation ("7", "9", ...), not the features                                          | The names of the features                                                                |
| `plot()` of a `pca` projection with `color = age`, when there is an object `age` in the session                                               | Error "`quo` must be a quosure" (or "object 'female' not found"): the session was evaluated first          | The column of the projection; the session is used if there is none                       |
| `plot_pca_dims()`, `plot_projection()` and `plot_rotation()` with a `col` for each point (or `col` with `classes`)                            | The colors went to the sorted levels, not to the points: the wrong colors, or all the same                 | Each point has its color; `col` overrides `classes` and `scores`, and there is no legend |
| `plot_pca_dims(add_ellipse = TRUE)` with a `col`                                                                                              | An ellipse for each color                                                                                  | 1 ellipse of all of the points, in the `col` (the 1st, if there are many)                |
| `plot_pca_dims(pca, "x")` with no `dims` or `classes`                                                                                         | Error "argument 'classes' is missing, with no default"                                                     | Defaults `dims = 1:2` and `classes = NULL`                                               |
| `plot_pca_dims(add_ellipse = TRUE)` of a projection                                                                                           | No message (the check compared to "projection", which `value` never is)                                    | The message that a projection has no ellipse                                             |
| `dims`, `dim` or `n` that is not in the components (`plot()`, `plot_pca_dims()`, `get_pca_names()`, `get_top_pca_rotation()`, `plot_scree()`) | "subscript out of bounds", "object 'PC99' not found", or "`breaks` and `labels` must have the same length" | Error "must be ... whole number(s) from 1 to <the components>"                           |
| `get_pca_names(value = NA)`                                                                                                                   | Error "could not find function"                                                                            | Error "`value` must be a single number"                                                  |
| `plot_scree(type = "lines")`                                                                                                                  | A warning that `size` of a line is deprecated, at each plot                                                | No warning (`linewidth`)                                                                 |
| `plot_projection(samples = )` with a `pt_cex`                                                                                                 | `pt_cex` was 2.5 for the points that are not marked                                                        | `pt_cex`                                                                                 |
| `plot_projection(samples = )` with no names of the samples, or none found                                                                     | "arguments imply differing number of rows", or nothing marked with no message                              | An error that says so, or a warning                                                      |
| `pca()` of a feature that is not in the data, text, a factor, or has a missing value; `data` that is not a data frame                         | "undefined columns selected", "infinite or missing values in 'x'", or silently the codes of the levels     | Error that names the features                                                            |
| `prcomp2()` of a data frame with text or a factor, a missing value, 1 row, or a bad `tol`                                                     | The codes of the levels (silently), or an error of `svd()`                                                 | Error                                                                                    |
| `prcomp2(tol = )`                                                                                                                             | `basis` and `single.vals` had all of the components, the rotation and `sdev` only those kept               | All have those kept                                                                      |
| `screeplot_auc()` with `auc.classes` of 3 or more classes, of another length than the samples, or with a missing value, or a bad `nPCs`       | "length(tab) == 2L is not TRUE", or a wrong result with no message                                         | Error                                                                                    |
| `map_plot_pch()` with the same feature in 2 forms (`seq.1000.1` and `1000-1`)                                                                 | The feature had 2 rows (more points than features)                                                         | 1 row for each feature                                                                   |
| `peel_pca_dims()` with more than 1 dimension                                                                                                  | Only the last was peeled                                                                                   | All of them                                                                              |

## Dependencies :package:

* `libml` and `viridisLite` are in `Imports`: the AUC of `screeplot_auc()` was
  a copy of `libml::calc_auc()` (older, with no checks), and `viridisLite` was
  in `Suggests` but called by the plot. `libml` is in `Remotes`, as are
  `helpr` and `wranglr`, and not in the workflows.
* Remove the internal data `sysdata.rda` (`smvs` and `sh_list`): the
  `plot_sample_handling()` that used them is gone.
* `vdiffr` is in `Suggests`, for the snapshots of the plots.

## Tests :test_tube:

* Coverage is 100%, from 35%. The tests of the plots build them and look at
  the layers (the points, the colors, the symbols, the labels): the snapshots of
  the pictures are skipped on a Mac, so most of the plots had no test there.
* The snapshots of the 19 plots are SVG, made with `vdiffr`, and no longer
  PNG made with `helpr::expect_snapshot_plot()` (superseded in `helpr`). A PNG
  is compared byte for byte, and it changed with the fonts and the graphics
  libraries of the machine.
* Test that the ellipse of `plot_pca_dims()` has the color of `col`.
* Fix the lints, the links to `ggplot2` in the docs (a NOTE of `R CMD check`),
  2 typos, and add the words of the docs to the word list.

# pcapkg 0.0.1

* Initial release!
