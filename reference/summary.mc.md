# Summary Method for an Object of Class `mc`

Summary Method for an Object of Class `mc`

## Usage

``` r
# S3 method for class 'mc'
summary(object, digits = 4, ...)
```

## Arguments

- object:

  Object of Class `mc`, that is, the output of the
  [`MC()`](https://jeksterslab.github.io/betaMC/reference/MC.md)
  function.

- digits:

  Digits to print.

- ...:

  additional arguments.

## Value

Returns a list with the following elements:

- mean:

  Mean of the sampling distribution of \\(\boldsymbol{\hat{\theta}}\\).

- var:

  Variance of the sampling distribution of
  \\(\boldsymbol{\hat{\theta}}\\).

- bias:

  Monte Carlo simulation bias.

- rmse:

  Monte Carlo simulation root mean square error.

- location:

  Location parameter used in the Monte Carlo simulation.

- scale:

  Scale parameter used in the Monte Carlo simulation.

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
summary(object = mc)
#> MC(object = object, R = 100)
#> $mean
#>        b1        b2        b3   sigmasq sigmax1x1 sigmax2x1 sigmax3x1 sigmax2x2 
#>    0.0828    0.2144    0.1132   21.7297 3632.4136  476.7095  522.9384  333.1453 
#> sigmax3x2 sigmax3x3 
#>  157.5288  561.4254 
#> 
#> $var
#>                b1      b2      b3   sigmasq    sigmax1x1  sigmax2x1   sigmax3x1
#> b1         0.0002 -0.0003 -0.0002   -0.0125      -6.0305    -0.0962      0.2623
#> b2        -0.0003  0.0029 -0.0005    0.0419       8.5667     0.2548     -1.2160
#> b3        -0.0002 -0.0005  0.0014   -0.0811       7.7956     0.2752      0.9600
#> sigmasq   -0.0125  0.0419 -0.0811   21.0928    -715.1715  -102.9347   -256.8557
#> sigmax1x1 -6.0305  8.5667  7.7956 -715.1715 1018744.1883 44463.1967 117919.5285
#> sigmax2x1 -0.0962  0.2548  0.2752 -102.9347   44463.1967 31472.3936  18545.1858
#> sigmax3x1  0.2623 -1.2160  0.9600 -256.8557  117919.5285 18545.1858  41647.9925
#> sigmax2x2 -0.1051 -1.1988  0.6836  -31.7817    3346.1217  3687.8497   3363.6342
#> sigmax3x2 -0.2031  0.9302  0.1291  -18.3934    6360.8322  7382.2485   5321.6567
#> sigmax3x3  0.2588  0.9575 -1.2748   88.8670   -3192.6239  -276.6952    385.7084
#>            sigmax2x2 sigmax3x2  sigmax3x3
#> b1           -0.1051   -0.2031     0.2588
#> b2           -1.1988    0.9302     0.9575
#> b3            0.6836    0.1291    -1.2748
#> sigmasq     -31.7817  -18.3934    88.8670
#> sigmax1x1  3346.1217 6360.8322 -3192.6239
#> sigmax2x1  3687.8497 7382.2485  -276.6952
#> sigmax3x1  3363.6342 5321.6567   385.7084
#> sigmax2x2  5876.6552 1817.1574 -1287.1458
#> sigmax3x2  1817.1574 3930.3120   178.9898
#> sigmax3x3 -1287.1458  178.9898  6785.3271
#> 
#> $bias
#>        b1        b2        b3   sigmasq sigmax1x1 sigmax2x1 sigmax3x1 sigmax2x2 
#>   -0.0014   -0.0016    0.0006    0.4849  125.2445    5.5037   12.3954   -0.0842 
#> sigmax3x2 sigmax3x3 
#>    6.6168    6.9868 
#> 
#> $rmse
#>        b1        b2        b3   sigmasq sigmax1x1 sigmax2x1 sigmax3x1 sigmax2x2 
#>    0.0144    0.0531    0.0374    4.5953 1012.0489  176.6011  203.4334   76.2751 
#> sigmax3x2 sigmax3x3 
#>   62.7279   82.2575 
#> 
#> $location
#>        b1        b2        b3   sigmasq sigmax1x1 sigmax2x1 sigmax3x1 sigmax2x2 
#>    0.0842    0.2160    0.1126   21.2448 3507.1691  471.2058  510.5430  333.2295 
#> sigmax3x2 sigmax3x3 
#>  150.9121  554.4386 
#> 
#> $scale
#>                b1      b2      b3   sigmasq    sigmax1x1  sigmax2x1   sigmax3x1
#> b1         0.0002 -0.0003 -0.0002   -0.0073      -6.4514    -0.1818      0.0793
#> b2        -0.0003  0.0027 -0.0006    0.0097       5.4783     0.6385     -1.2960
#> b3        -0.0002 -0.0006  0.0015   -0.0510       4.7717    -0.4470      1.1153
#> sigmasq   -0.0073  0.0097 -0.0510   15.5891    -623.3795   -69.6223   -115.0921
#> sigmax1x1 -6.4514  5.4783  4.7717 -623.3795 1234077.9191 70017.7837 135353.8871
#> sigmax2x1 -0.1818  0.6385 -0.4470  -69.6223   70017.7837 32380.2229  19033.6847
#> sigmax3x1  0.0793 -1.2960  1.1153 -115.0921  135353.8871 19033.6847  43294.1991
#> sigmax2x2  0.1241 -1.2801  0.5313   11.0921    -161.6877  2275.8820   3152.0325
#> sigmax3x2 -0.1904  0.6456  0.2802  -18.6658   10148.7795  6598.7503   5669.9978
#> sigmax3x3  0.2132  0.6850 -0.9885   42.7723   -8922.3944   920.0158   1333.8790
#>            sigmax2x2  sigmax3x2  sigmax3x3
#> b1            0.1241    -0.1904     0.2132
#> b2           -1.2801     0.6456     0.6850
#> b3            0.5313     0.2802    -0.9885
#> sigmasq      11.0921   -18.6658    42.7723
#> sigmax1x1  -161.6877 10148.7795 -8922.3944
#> sigmax2x1  2275.8820  6598.7503   920.0158
#> sigmax3x1  3152.0325  5669.9978  1333.8790
#> sigmax2x2  5980.8603  1092.1986 -1134.2969
#> sigmax3x2  1092.1986  3700.7183   704.7217
#> sigmax3x3 -1134.2969   704.7217  7350.2416
#> 
```
