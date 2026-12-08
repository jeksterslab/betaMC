# betaMC: Example Using the DiffBetaMC Function

Confidence intervals for differences of standardized regression slopes
are generated using the
[`DiffBetaMC()`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)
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

### Differences of Standardized Regression Slopes

#### Normal-Theory Approach

\
`mvn`` ``<-`` `[`DiffBetaMC`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)`(``object ``=`` ``mvn``)`

#### Asymptotic distribution-free Approach

\
`adf`` ``<-`` `[`DiffBetaMC`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)`(``object ``=`` ``adf``)`

#### Heteroskedasticity Consistent Approach (HC3)

\
`hc3`` ``<-`` `[`DiffBetaMC`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)`(``object ``=`` ``hc3``)`

## Methods

### summary

Summary of the results of
[`DiffBetaMC()`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md).

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``mvn``)`\
`#> Call:`\
`#> DiffBetaMC(object = mvn)`\
`#> `\
`#> Differences of standardized regression slopes`\
`#> type = "mvn"`\
`#>                   est     se     R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC-PCTGRT  0.1037 0.1359 20000 -0.3390 -0.2495 -0.1716 0.3620 0.4458 0.5346`\
`#> NARTIC-PCTSUPP 0.2319 0.1246 20000 -0.2023 -0.0969 -0.0215 0.4670 0.5364 0.6051`\
`#> PCTGRT-PCTSUPP 0.1282 0.1220 20000 -0.2752 -0.1902 -0.1148 0.3636 0.4309 0.5026`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> DiffBetaMC(object = adf)`\
`#> `\
`#> Differences of standardized regression slopes`\
`#> type = "adf"`\
`#>                   est     se     R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC-PCTGRT  0.1037 0.1208 20000 -0.2794 -0.2091 -0.1349 0.3400 0.4125 0.4980`\
`#> NARTIC-PCTSUPP 0.2319 0.1180 20000 -0.1568 -0.0763 -0.0033 0.4561 0.5372 0.6386`\
`#> PCTGRT-PCTSUPP 0.1282 0.1216 20000 -0.2648 -0.1923 -0.1109 0.3651 0.4374 0.5115`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> DiffBetaMC(object = hc3)`\
`#> `\
`#> Differences of standardized regression slopes`\
`#> type = "hc3"`\
`#>                   est     se     R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC-PCTGRT  0.1037 0.1427 20000 -0.3958 -0.2692 -0.1777 0.3822 0.4744 0.5820`\
`#> NARTIC-PCTSUPP 0.2319 0.1330 20000 -0.2016 -0.1156 -0.0376 0.4854 0.5657 0.6714`\
`#> PCTGRT-PCTSUPP 0.1282 0.1362 20000 -0.3440 -0.2375 -0.1482 0.3864 0.4709 0.5394`

### coef

Return the vector of estimates.

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``mvn``)`\
`#>  NARTIC-PCTGRT NARTIC-PCTSUPP PCTGRT-PCTSUPP `\
`#>      0.1036564      0.2318974      0.1282410`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``adf``)`\
`#>  NARTIC-PCTGRT NARTIC-PCTSUPP PCTGRT-PCTSUPP `\
`#>      0.1036564      0.2318974      0.1282410`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``hc3``)`\
`#>  NARTIC-PCTGRT NARTIC-PCTSUPP PCTGRT-PCTSUPP `\
`#>      0.1036564      0.2318974      0.1282410`

### vcov

Return the sampling covariance matrix.

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``mvn``)`\
`#>                NARTIC-PCTGRT NARTIC-PCTSUPP PCTGRT-PCTSUPP`\
`#> NARTIC-PCTGRT    0.018463292    0.009556138   -0.008907154`\
`#> NARTIC-PCTSUPP   0.009556138    0.015526161    0.005970024`\
`#> PCTGRT-PCTSUPP  -0.008907154    0.005970024    0.014877178`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>                NARTIC-PCTGRT NARTIC-PCTSUPP PCTGRT-PCTSUPP`\
`#> NARTIC-PCTGRT    0.014586639    0.006863779   -0.007722860`\
`#> NARTIC-PCTSUPP   0.006863779    0.013921067    0.007057288`\
`#> PCTGRT-PCTSUPP  -0.007722860    0.007057288    0.014780148`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>                NARTIC-PCTGRT NARTIC-PCTSUPP PCTGRT-PCTSUPP`\
`#> NARTIC-PCTGRT    0.020365523    0.009748808   -0.010616715`\
`#> NARTIC-PCTSUPP   0.009748808    0.017678451    0.007929643`\
`#> PCTGRT-PCTSUPP  -0.010616715    0.007929643    0.018546358`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>                      2.5 %    97.5 %`\
`#> NARTIC-PCTGRT  -0.17162915 0.3619674`\
`#> NARTIC-PCTSUPP -0.02154563 0.4670003`\
`#> PCTGRT-PCTSUPP -0.11483887 0.3635731`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>                       2.5 %    97.5 %`\
`#> NARTIC-PCTGRT  -0.134930174 0.3399887`\
`#> NARTIC-PCTSUPP -0.003322099 0.4560662`\
`#> PCTGRT-PCTSUPP -0.110924878 0.3650510`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>                      2.5 %    97.5 %`\
`#> NARTIC-PCTGRT  -0.17773863 0.3822357`\
`#> NARTIC-PCTSUPP -0.03764713 0.4854379`\
`#> PCTGRT-PCTSUPP -0.14822074 0.3863567`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
