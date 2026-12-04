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
`#> NARTIC  0.4312 0.0769 20000 0.1681 0.2292 0.2716 0.5708 0.6245 0.6913`\
`#> PCTGRT  0.3430 0.0739 20000 0.1214 0.1569 0.1953 0.4828 0.5361 0.6008`\
`#> PCTSUPP 0.2385 0.0702 20000 0.0279 0.0652 0.1004 0.3783 0.4271 0.4956`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> SCorMC(object = adf)`\
`#> `\
`#> Semipartial correlations`\
`#> type = "adf"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4312 0.0708 20000 0.1152 0.2106 0.2716 0.5488 0.5939 0.6477`\
`#> PCTGRT  0.3430 0.0707 20000 0.0838 0.1499 0.1923 0.4675 0.5164 0.5807`\
`#> PCTSUPP 0.2385 0.0697 20000 0.0021 0.0525 0.0959 0.3696 0.4164 0.4732`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> SCorMC(object = hc3)`\
`#> `\
`#> Semipartial correlations`\
`#> type = "hc3"`\
`#>            est     se     R   0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4312 0.0867 20000  0.0487 0.1407 0.2212 0.5673 0.6168 0.6783`\
`#> PCTGRT  0.3430 0.0830 20000  0.0483 0.1051 0.1601 0.4874 0.5407 0.6071`\
`#> PCTSUPP 0.2385 0.0785 20000 -0.0346 0.0256 0.0779 0.3869 0.4429 0.5182`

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
`#>               NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   0.005911748 -0.0012545662 -0.0008469040`\
`#> PCTGRT  -0.001254566  0.0054578931 -0.0008101681`\
`#> PCTSUPP -0.000846904 -0.0008101681  0.0049212778`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   0.0050145919  0.0002592215 -0.0003968950`\
`#> PCTGRT   0.0002592215  0.0049975601 -0.0006164261`\
`#> PCTSUPP -0.0003968950 -0.0006164261  0.0048570137`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>                NARTIC        PCTGRT       PCTSUPP`\
`#> NARTIC   0.0075156456  0.0008429340 -0.0001369903`\
`#> PCTGRT   0.0008429340  0.0068819512 -0.0006280195`\
`#> PCTSUPP -0.0001369903 -0.0006280195  0.0061672131`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>             2.5 %    97.5 %`\
`#> NARTIC  0.2715760 0.5708173`\
`#> PCTGRT  0.1953060 0.4827571`\
`#> PCTSUPP 0.1003839 0.3782758`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.27160575 0.5488021`\
`#> PCTGRT  0.19230107 0.4674701`\
`#> PCTSUPP 0.09585628 0.3695572`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> NARTIC  0.22118163 0.5672546`\
`#> PCTGRT  0.16008819 0.4874132`\
`#> PCTSUPP 0.07789346 0.3868841`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
