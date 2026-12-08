# Print Method for an Object of Class `mc`

Print Method for an Object of Class `mc`

## Usage

``` r
# S3 method for class 'mc'
print(x, ...)
```

## Arguments

- x:

  Object of Class `mc`.

- ...:

  additional arguments.

## Value

Prints the first set of simulated parameter estimates and model-implied
covariance matrix.

## Author

Ivan Jacob Agaloos Pesigan

## Examples

``` r
# Data ---------------------------------------------------------------------
data("nas1982", package = "betaMC")

# Fit Model in lm ----------------------------------------------------------
object <- stats::lm(
  formula = QUALITY ~ NARTIC + PCTGRT + PCTSUPP,
  data = nas1982
)

# MC -----------------------------------------------------------------------
mc <- MC(object = object, R = 100)

## Methods -----------------------------------------------------------------
print(x = mc)
#> Call:
#> MC(object = object, R = 100)
#> The first set of simulated parameter estimates
#> and model-implied covariance matrix.
#> 
#> $thetahatstar
#>  [1] 1.048882e-01 2.696279e-01 4.725589e-02 1.752309e+01 3.933272e+03
#>  [6] 4.559908e+02 6.339942e+02 2.049674e+02 1.500701e+02 4.967288e+02
#> 
#> $sigmacap
#>          [,1]      [,2]     [,3]     [,4]
#> [1,] 112.7060  565.4616 110.1847 130.4349
#> [2,] 565.4616 3933.2721 455.9908 633.9942
#> [3,] 110.1847  455.9908 204.9674 150.0701
#> [4,] 130.4349  633.9942 150.0701 496.7288
#> 
```
