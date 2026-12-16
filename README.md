# pebbler

<!-- badges: start -->
[![R-CMD-check](https://github.com/SzymMol/pebbler/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/SzymMol/pebbler/actions/workflows/R-CMD-check.yaml)
[![CRAN status](https://www.r-pkg.org/badges/version/pebbler)](https://CRAN.R-project.org/package=pebbler)
<!-- badges: end -->

pebbler: Multivariate Statistics in Geoscience Made Easy

'pebbler' is a graphical R/Shiny workflow to perform multivariate 
statistical analysis. It is optimized for geoscience applications, e.g., 
sediment grains morphometry, geochemistry, particle size distributions, etc.

'pebbler' supports: 
 - compositional data preprocessing, 
 - computation of PCA and LDA with supplementary variables, 
 - biplot and scree plot visualization,
 - interactive measurements of angles and distances on a biplot.

## Installation

You can install 'pebbler' from CRAN:

``` r
install.packages("pebbler")
```

Alternatively, you can install the development version of 'pebbler' from [GitHub repository](https://github.com/SzymMol/pebbler) with:

``` r
# install.packages("pak")
pak::pak("SzymMol/pebbler")
```

## Usage

You can run 'pebbler' app in the following way:

``` r
library(pebbler)
run_pebbler() # opens pebbler app
```

## Examples

You can view a demonstration of 'pebbler' usage in the vignette provided:

``` r
vignette("usage_examples", package = "pebbler")
```

## Citation
If you use 'pebbler' for scientific research, please cite our works. 
You can view the preferred bibliographic source using R console:

``` r
citation("pebbler") # displays pebbler citation information
```
