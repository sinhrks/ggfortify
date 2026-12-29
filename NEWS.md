## ggfortify 0.4.25

* Connected multistate survival curves now use the fitted starting time and initial state probabilities in each stratum.
* Removed ggplot2 deprecation warnings from `autoplot.lm()` and `autoplot.glm()` (#263).
* The leverage plot for GLMs now consistently shows standardized Pearson residuals across R versions.
* `ggsave()` now defaults to the whole printed `ggmultiplot` with ggplot2 3.0.0 or later (#226).
* Fixed `autoplot()` and `fortify()` for `survfit()` results with `conf.type = "none"`.
* Fixed `autoplot()` and `fortify()` for `survfit()` results of a Cox model with several rows in `newdata`; each row is now one curve.

## ggfortify 0.4.24

* Added bar plots for standard discrete PMFs in `ggdistribution`.
* Moved `utils` from Suggests to Imports to reflect its runtime use.

## ggfortify 0.4.23

* Fixed axis label overrides and added step geometry support in `ggdistribution`.
* Added support for fixed and per-group colours in survival curves.
* Added function facet labellers to `ggfreqplot`.
* Updated tests and tidyselect usage for compatibility with current dependencies.

## ggfortify 0.4.22

* Updated tests for compatibility with recent dependency behavior.

## ggfortify 0.4.21

* Added `loadings.cutoff` for filtering PCA loading vectors.
* Fixed `surv.connect = TRUE` for unstratified survival fits.
* Replaced the deprecated `guide = FALSE` with `guide = "none"` in spline plots.

## ggfortify 0.4.20

* Replaced deprecated `ggplot2::aes_string()` calls with `ggplot2::aes()` and the `.data` pronoun.
* Switched from the internal `ggplot2:::GeomRibbon` object to the exported `ggplot2::GeomRibbon` object.

## ggfortify 0.4.19

* Fixed failed tests in test-stat and test-ts with `ggplot2` 4.0.0.

## ggfortify 0.4.18

* Fixed failed tests with `ggplot2` 4.0.0.

## ggfortify 0.4.17

* Fixed an issue with updated `n.censor` from `survfitms` output when using `survival` v3.6.1.

## ggfortify 0.4.16

* Resolved warnings in `R CMD check` related to S3 generic/method consistency.

## ggfortify 0.4.15

* Removed `autoplot()` support for objects in `dlm` library.
* Resolved warnings in `R CMD check`.

## ggfortify 0.4.14

* Switched to use range of leverages to check for constant leverage to be consistent with `plot.lm()`.
* Switched to use MIT license.

## ggfortify 0.4.13

* Added support for `survfit` objects with multiple stratification variables.
* Fixed bug in rendering frames for clustering.

## ggfortify 0.4.12

* Used `QuickStartExample` to access `x` and `y` explicitly to fix CRAN error.
* Fixed the warning related to the non-uniform sampler used in tests.
* Added various missing visible bindings for global variables.

## ggfortify 0.4.11

* Added support of Silhouette plot for `cluster::silhouette` objects, thanks to @damirpolat.
* Fixed issue with `autoplot.lm(which = 2)` when residuals have `AsIs` type, thanks to @richierocks.
* Added `markdown` to `Suggests`. For context, please see [this issue](https://github.com/yihui/knitr/issues/1864).

## ggfortify 0.4.10

* This is a minor release of the package with fixes in tests to be compatible with `survival` (>=3.1-12).

## ggfortify 0.4.9

* This is a minor release of the package with fixes for CRAN check results.

## ggfortify 0.4.8

* This is a minor release of the package with fixes to support new major release of `survival` (>=3.1-7).

## ggfortify 0.4.7

* This is a minor release of the package with a couple of fixes for CRAN check results.

## ggfortify 0.4.6

* Fixed CRAN check results for `R-devel` regarding changes in the default method for generating from a discrete uniform distribution used in `sample()`.

## ggfortify 0.4.5

* Updated tests to work with ggplot2 v2.3.0.

## ggfortify 0.4.4

* Added `label.show.legend` argument to hide/show the legend of text labels.
* `ggmultiplot` arranges a single `ggplot` instance with layout that can now be specified by the user.
* Enhanced unit tests: 1) CRAN MKL build can pass; tests are skipped if the required packages are not installed; several test checks are more robust to upstream package changes.

## ggfortify 0.4.3

* Fixed incorrect y-axis label for plotting `cv.glmnet` objects.
* Removed incorrect y-axis label with `scales::percent` for `ggdistribution`.
* Added support of `autoplot.lm()` for character variables, thanks to @lselzer.
* Fixed tests for `forecast::ets()` to be compatible with newer version of `forecast` package, thanks to @robjhyndman.
* Added support for arbitrary functions in `autoplot.survfit()`, thanks to @jonathon-love.

## ggfortify 0.4.2

* Removed `gglagplot` in favor of `forecast::gglagplot`.
* Added support of `survival::survfitms`, thanks to @yoursdearboy.
* Temporarily dropped support for `xts` and `timeSeries` objects. We will try fix them in the next release.

## ggfortify 0.4.1

* Survival plot now displays legend as it is (without prefix / reordering), thanks to @DarioS.

## ggfortify 0.4.0

* Support `ROCR::performance`, thanks to @austin3dickey
* PCA allows to choose the components to plot, thanks to @lselzer.
* LM autoplot fails when a formula contains polynomial regression.
* GLM autoplot fails when a family function is binomial.

## ggfortify 0.3.0

* Our white paper is on R Journal. Type `citation("ggfortify")` for more info.
* Support `splines::basis`.
* Support several `raster` ojects, such as `RasterBrick`, `RasterCommon`, `RasterLayer`,
  and `RasterStack`.
* `ggmultiplot` objects can now be saved correctly via `ggplot2::ggsave()`.

## ggfortify 0.2.0

* Components of `prcomp` and `princomp` are now scaled. Scaling can be disabled by
  specifying `scale = 0`.
* `autoplot.t` now supports stacked option.
* Support `maps` and `sp` packages.
* Support `ggrepel`.
* Support `ggbiplot`.
* More compatible with recent version of `forecast`, `dplyr`, `tidyr`, etc.

## ggfortify 0.1.0

* Compatible with ggplot2 v2.0.0.
* Support `glmnet`.
* Support `multiplots` from a list of classes supported by autoplot.
* Support `ggmultiplot` extraction getter / setter.
* Support `ggmultiplot` arithmetics.

## ggfortify 0.0.4

* First release on CRAN.
