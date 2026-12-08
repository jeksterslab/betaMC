# betaMC: Example Using the DeltaRSqMC Function

Confidence intervals for improvement in R-squared are generated using
the
[`DeltaRSqMC()`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md)
function from the `betaMC` package. In this example, we use the data set
and the model used in [betaMC: Example Using the BetaMC
Function](https://jeksterslab.github.io/betaMC/articles/example-beta-mc.md).

\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``betaMC``)`

\
`df`` ``<-`` ``betaMC``::`[`nas1982`](https://jeksterslab.github.io/betaMC/reference/nas1982.md)

### Regression

Fit the regression model using the
[`lm()`](https://rdrr.io/r/stats/lm.html) function.

\
`object`` ``<-`` ``stats``::`[`lm`](https://rdrr.io/r/stats/lm.html)`(``formula ``=`` ``QUALITY`` ``~`` ``NARTIC`` ``+`` ``PCTGRT`` ``+`` ``PCTSUPP``, data ``=`` ``df``)`

### Monte Carlo Sampling Distribution of Parameters

#### Normal-Theory Approach

\
`mvn`` ``<-`` `[`MC`](https://jeksterslab.github.io/betaMC/reference/MC.md)`(``object ``=`` ``object``, type ``=`` ``"mvn"``)`

#### Asymptotic distribution-free Approach

\
`adf`` ``<-`` `[`MC`](https://jeksterslab.github.io/betaMC/reference/MC.md)`(``object ``=`` ``object``, type ``=`` ``"adf"``)`

#### Heteroskedasticity Consistent Approach (HC3)

\
`hc3`` ``<-`` `[`MC`](https://jeksterslab.github.io/betaMC/reference/MC.md)`(``object ``=`` ``object``, type ``=`` ``"hc3"``)`

### Improvement in R-squared

#### Normal-Theory Approach

\
`mvn`` ``<-`` `[`DeltaRSqMC`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md)`(``object ``=`` ``mvn``)`

#### Asymptotic distribution-free Approach

\
`adf`` ``<-`` `[`DeltaRSqMC`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md)`(``object ``=`` ``adf``)`

#### Heteroskedasticity Consistent Approach (HC3)

\
`hc3`` ``<-`` `[`DeltaRSqMC`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md)`(``object ``=`` ``hc3``)`

## Methods

### summary

Summary of the results of
[`DeltaRSqMC()`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md).

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``mvn``)`\
`#> Call:`\
`#> DeltaRSqMC(object = mvn)`\
`#> `\
`#> Improvement in R-squared`\
`#> type = "mvn"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.1859 0.0659 20000 0.0326 0.0527 0.0728 0.3279 0.3934 0.4819`\
`#> PCTGRT  0.1177 0.0508 20000 0.0145 0.0247 0.0380 0.2340 0.2876 0.3693`\
`#> PCTSUPP 0.0569 0.0338 20000 0.0004 0.0043 0.0105 0.1406 0.1802 0.2332`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> DeltaRSqMC(object = adf)`\
`#> `\
`#> Improvement in R-squared`\
`#> type = "adf"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.1859 0.0583 20000 0.0144 0.0442 0.0738 0.3006 0.3503 0.4056`\
`#> PCTGRT  0.1177 0.0469 20000 0.0094 0.0227 0.0371 0.2184 0.2627 0.3110`\
`#> PCTSUPP 0.0569 0.0331 20000 0.0001 0.0027 0.0093 0.1364 0.1730 0.2253`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> DeltaRSqMC(object = hc3)`\
`#> `\
`#> Improvement in R-squared`\
`#> type = "hc3"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.1859 0.0690 20000 0.0032 0.0185 0.0507 0.3226 0.3811 0.4640`\
`#> PCTGRT  0.1177 0.0547 20000 0.0013 0.0114 0.0262 0.2366 0.2953 0.3738`\
`#> PCTSUPP 0.0569 0.0378 20000 0.0000 0.0011 0.0059 0.1520 0.1983 0.2490`

### coef

Return the vector of estimates.

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``mvn``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.1858925 0.1176542 0.0568722`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``adf``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.1858925 0.1176542 0.0568722`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``hc3``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.1858925 0.1176542 0.0568722`

### vcov

Return the sampling covariance matrix.

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``mvn``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   0.0043430596 -0.0007036790 -0.0003428453`\
`#> PCTGRT  -0.0007036790  0.0025781777 -0.0002462648`\
`#> PCTSUPP -0.0003428453 -0.0002462648  0.0011445577`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   3.394949e-03  5.332885e-05 -0.0001324301`\
`#> PCTGRT   5.332885e-05  2.198195e-03 -0.0002065641`\
`#> PCTSUPP -1.324301e-04 -2.065641e-04  0.0010950183`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   4.758199e-03  0.0001449928 -6.424352e-05`\
`#> PCTGRT   1.449928e-04  0.0029936063 -1.859524e-04`\
`#> PCTSUPP -6.424352e-05 -0.0001859524  1.432158e-03`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.07283080 0.3279249`\
`#> PCTGRT  0.03802129 0.2339539`\
`#> PCTSUPP 0.01054284 0.1406340`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>               2.5 %    97.5 %`\
`#> NARTIC  0.073803065 0.3006344`\
`#> PCTGRT  0.037110530 0.2183874`\
`#> PCTSUPP 0.009287505 0.1363751`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>               2.5 %    97.5 %`\
`#> NARTIC  0.050656598 0.3226206`\
`#> PCTGRT  0.026199432 0.2366119`\
`#> PCTSUPP 0.005897063 0.1520486`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
