# betaMC: Example Using the SCorMC Function

Confidence intervals for semipartial correlation coefficients are
generated using the
[`SCorMC()`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md)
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

### Semipartial Correlation Coefficients

#### Normal-Theory Approach

\
`mvn`` ``<-`` `[`SCorMC`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md)`(``object ``=`` ``mvn``)`

#### Asymptotic distribution-free Approach

\
`adf`` ``<-`` `[`SCorMC`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md)`(``object ``=`` ``adf``)`

#### Heteroskedasticity Consistent Approach (HC3)

\
`hc3`` ``<-`` `[`SCorMC`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md)`(``object ``=`` ``hc3``)`

## Methods

### summary

Summary of the results of
[`SCorMC()`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md).

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``mvn``)`\
`#> Call:`\
`#> SCorMC(object = mvn)`\
`#> `\
`#> Semipartial correlations`\
`#> type = "mvn"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4312 0.0773 20000 0.1669 0.2299 0.2729 0.5745 0.6268 0.6951`\
`#> PCTGRT  0.3430 0.0739 20000 0.1084 0.1558 0.1956 0.4835 0.5348 0.6000`\
`#> PCTSUPP 0.2385 0.0698 20000 0.0234 0.0654 0.1016 0.3755 0.4220 0.4809`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> SCorMC(object = adf)`\
`#> `\
`#> Semipartial correlations`\
`#> type = "adf"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4312 0.0710 20000 0.1174 0.2102 0.2718 0.5502 0.5927 0.6374`\
`#> PCTGRT  0.3430 0.0705 20000 0.0973 0.1445 0.1937 0.4689 0.5164 0.5698`\
`#> PCTSUPP 0.2385 0.0694 20000 0.0049 0.0514 0.0978 0.3717 0.4200 0.4726`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> SCorMC(object = hc3)`\
`#> `\
`#> Semipartial correlations`\
`#> type = "hc3"`\
`#>            est     se     R   0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4312 0.0861 20000  0.0616 0.1410 0.2239 0.5661 0.6190 0.6736`\
`#> PCTGRT  0.3430 0.0831 20000  0.0453 0.1038 0.1604 0.4890 0.5390 0.5995`\
`#> PCTSUPP 0.2385 0.0782 20000 -0.0368 0.0245 0.0787 0.3865 0.4435 0.5200`

### coef

Return the vector of estimates.

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``mvn``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.4311525 0.3430075 0.2384789`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``adf``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.4311525 0.3430075 0.2384789`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``hc3``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.4311525 0.3430075 0.2384789`

### vcov

Return the sampling covariance matrix.

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``mvn``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   0.0059827434 -0.0012306240 -0.0009153469`\
`#> PCTGRT  -0.0012306240  0.0054625364 -0.0007527484`\
`#> PCTSUPP -0.0009153469 -0.0007527484  0.0048777910`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   0.0050385450  0.0001968828 -0.0004163533`\
`#> PCTGRT   0.0001968828  0.0049680795 -0.0006108069`\
`#> PCTSUPP -0.0004163533 -0.0006108069  0.0048226133`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   7.404850e-03  0.0008304166 -6.755761e-05`\
`#> PCTGRT   8.304166e-04  0.0069036485 -6.191122e-04`\
`#> PCTSUPP -6.755761e-05 -0.0006191122  6.114311e-03`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>             2.5 %    97.5 %`\
`#> NARTIC  0.2729372 0.5744581`\
`#> PCTGRT  0.1956214 0.4835441`\
`#> PCTSUPP 0.1015746 0.3755190`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.27184723 0.5501905`\
`#> PCTGRT  0.19371688 0.4688721`\
`#> PCTSUPP 0.09784973 0.3716747`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.22385744 0.5660760`\
`#> PCTGRT  0.16043967 0.4890493`\
`#> PCTSUPP 0.07867508 0.3865191`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
