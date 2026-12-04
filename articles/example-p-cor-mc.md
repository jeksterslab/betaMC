# betaMC: Example Using the PCorMC Function

Confidence intervals for squared partial correlation coefficients are
generated using the
[`PCorMC()`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md)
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

### Squared Partial Correlation Coefficients

#### Normal-Theory Approach

\
`mvn`` ``<-`` `[`PCorMC`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md)`(``object ``=`` ``mvn``)`

#### Asymptotic distribution-free Approach

\
`adf`` ``<-`` `[`PCorMC`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md)`(``object ``=`` ``adf``)`

#### Heteroskedasticity Consistent Approach (HC3)

\
`hc3`` ``<-`` `[`PCorMC`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md)`(``object ``=`` ``hc3``)`

## Methods

### summary

Summary of the results of
[`PCorMC()`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md).

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``mvn``)`\
`#> Call:`\
`#> PCorMC(object = mvn)`\
`#> `\
`#> Squared partial correlations`\
`#> type = "mvn"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4874 0.1048 20000 0.1207 0.1840 0.2437 0.6541 0.7081 0.7669`\
`#> PCTGRT  0.3757 0.1068 20000 0.0556 0.0967 0.1489 0.5607 0.6262 0.6820`\
`#> PCTSUPP 0.2254 0.0987 20000 0.0056 0.0188 0.0479 0.4253 0.4963 0.5942`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> PCorMC(object = adf)`\
`#> `\
`#> Squared partial correlations`\
`#> type = "adf"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4874 0.1001 20000 0.0479 0.1566 0.2390 0.6333 0.6853 0.7525`\
`#> PCTGRT  0.3757 0.1007 20000 0.0252 0.0886 0.1451 0.5356 0.5902 0.6460`\
`#> PCTSUPP 0.2254 0.1035 20000 0.0002 0.0095 0.0366 0.4341 0.5063 0.5860`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> PCorMC(object = hc3)`\
`#> `\
`#> Squared partial correlations`\
`#> type = "hc3"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4874 0.1187 20000 0.0101 0.0748 0.1815 0.6505 0.7094 0.7840`\
`#> PCTGRT  0.3757 0.1152 20000 0.0074 0.0481 0.1069 0.5536 0.6161 0.6846`\
`#> PCTSUPP 0.2254 0.1137 20000 0.0001 0.0036 0.0254 0.4589 0.5465 0.6468`

### coef

Return the vector of estimates.

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``mvn``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.4874382 0.3757383 0.2253739`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``adf``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.4874382 0.3757383 0.2253739`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``hc3``)`\
`#>    NARTIC    PCTGRT   PCTSUPP `\
`#> 0.4874382 0.3757383 0.2253739`

### vcov

Return the sampling covariance matrix.

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``mvn``)`\
`#>               NARTIC       PCTGRT      PCTSUPP`\
`#> NARTIC  0.0109888451 6.861900e-04 3.785798e-04`\
`#> PCTGRT  0.0006861900 1.140813e-02 2.300793e-05`\
`#> PCTSUPP 0.0003785798 2.300793e-05 9.738782e-03`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>              NARTIC       PCTGRT      PCTSUPP`\
`#> NARTIC  0.010024014 0.0025829171 0.0021818968`\
`#> PCTGRT  0.002582917 0.0101324611 0.0009016375`\
`#> PCTSUPP 0.002181897 0.0009016375 0.0107060598`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>              NARTIC      PCTGRT     PCTSUPP`\
`#> NARTIC  0.014090743 0.003761769 0.002983509`\
`#> PCTGRT  0.003761769 0.013264249 0.001047481`\
`#> PCTSUPP 0.002983509 0.001047481 0.012920123`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.24374113 0.6541145`\
`#> PCTGRT  0.14885109 0.5607096`\
`#> PCTSUPP 0.04794197 0.4252875`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.23902958 0.6332943`\
`#> PCTGRT  0.14513366 0.5355598`\
`#> PCTSUPP 0.03663149 0.4341071`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.18151508 0.6504689`\
`#> PCTGRT  0.10688942 0.5535621`\
`#> PCTSUPP 0.02537608 0.4589093`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
