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
`#> NARTIC  0.4874 0.1033 20000 0.1330 0.1856 0.2471 0.6493 0.7042 0.7491`\
`#> PCTGRT  0.3757 0.1071 20000 0.0591 0.1016 0.1463 0.5618 0.6252 0.6863`\
`#> PCTSUPP 0.2254 0.0991 20000 0.0034 0.0187 0.0455 0.4265 0.5024 0.5790`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> PCorMC(object = adf)`\
`#> `\
`#> Squared partial correlations`\
`#> type = "adf"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4874 0.0985 20000 0.0435 0.1607 0.2432 0.6308 0.6806 0.7291`\
`#> PCTGRT  0.3757 0.1004 20000 0.0354 0.0895 0.1466 0.5367 0.5933 0.6647`\
`#> PCTSUPP 0.2254 0.1035 20000 0.0004 0.0099 0.0349 0.4341 0.5141 0.5971`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> PCorMC(object = hc3)`\
`#> `\
`#> Squared partial correlations`\
`#> type = "hc3"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4874 0.1191 20000 0.0156 0.0762 0.1766 0.6498 0.7054 0.7695`\
`#> PCTGRT  0.3757 0.1158 20000 0.0079 0.0448 0.1081 0.5568 0.6254 0.6871`\
`#> PCTSUPP 0.2254 0.1127 20000 0.0000 0.0033 0.0240 0.4545 0.5338 0.6398`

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
`#> NARTIC  0.0106725423 0.0005304903 0.0002905196`\
`#> PCTGRT  0.0005304903 0.0114617582 0.0001396158`\
`#> PCTSUPP 0.0002905196 0.0001396158 0.0098183499`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>              NARTIC       PCTGRT      PCTSUPP`\
`#> NARTIC  0.009705711 0.0022867419 0.0019843422`\
`#> PCTGRT  0.002286742 0.0100799678 0.0007554746`\
`#> PCTSUPP 0.001984342 0.0007554746 0.0107094620`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>              NARTIC      PCTGRT     PCTSUPP`\
`#> NARTIC  0.014175243 0.003817536 0.003024263`\
`#> PCTGRT  0.003817536 0.013416603 0.001133224`\
`#> PCTSUPP 0.003024263 0.001133224 0.012693275`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.24710819 0.6492717`\
`#> PCTGRT  0.14625056 0.5617643`\
`#> PCTSUPP 0.04553389 0.4265213`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.24323091 0.6308270`\
`#> PCTGRT  0.14656830 0.5367000`\
`#> PCTSUPP 0.03487996 0.4341257`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.17664686 0.6497582`\
`#> PCTGRT  0.10811313 0.5568164`\
`#> PCTSUPP 0.02395427 0.4544967`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
