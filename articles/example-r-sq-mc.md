# betaMC: Example Using the RSqMC Function

Confidence intervals for multiple correlation coefficients (R-squared
and adjusted R-squared) are generated using the
[`RSqMC()`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md)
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

### Multiple Correlation Coefficients

#### Normal-Theory Approach

\
`mvn`` ``<-`` `[`RSqMC`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md)`(``object ``=`` ``mvn``)`

#### Asymptotic distribution-free Approach

\
`adf`` ``<-`` `[`RSqMC`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md)`(``object ``=`` ``adf``)`

#### Heteroskedasticity Consistent Approach (HC3)

\
`hc3`` ``<-`` `[`RSqMC`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md)`(``object ``=`` ``hc3``)`

## Methods

### summary

Summary of the results of
[`RSqMC()`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md).

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``mvn``)`\
`#> Call:`\
`#> RSqMC(object = mvn)`\
`#> `\
`#> R-squared and adjusted R-squared`\
`#> type = "mvn"`\
`#>        est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> rsq 0.8045 0.0558 20000 0.5064 0.6053 0.6634 0.8816 0.9033 0.9241`\
`#> adj 0.7906 0.0598 20000 0.4711 0.5771 0.6393 0.8732 0.8964 0.9187`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> RSqMC(object = adf)`\
`#> `\
`#> R-squared and adjusted R-squared`\
`#> type = "adf"`\
`#>        est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> rsq 0.8045 0.0546 20000 0.5483 0.6129 0.6672 0.8803 0.9031 0.9220`\
`#> adj 0.7906 0.0585 20000 0.5160 0.5853 0.6435 0.8718 0.8962 0.9165`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> RSqMC(object = hc3)`\
`#> `\
`#> R-squared and adjusted R-squared`\
`#> type = "hc3"`\
`#>        est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> rsq 0.8045 0.0625 20000 0.4785 0.5805 0.6431 0.8882 0.9115 0.9376`\
`#> adj 0.7906 0.0670 20000 0.4413 0.5505 0.6176 0.8802 0.9052 0.9331`

### coef

Return the vector of estimates.

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``mvn``)`\
`#>       rsq       adj `\
`#> 0.8045263 0.7905638`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``adf``)`\
`#>       rsq       adj `\
`#> 0.8045263 0.7905638`\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``hc3``)`\
`#>       rsq       adj `\
`#> 0.8045263 0.7905638`

### vcov

Return the sampling covariance matrix.

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``mvn``)`\
`#>             rsq         adj`\
`#> rsq 0.003116703 0.003339324`\
`#> adj 0.003339324 0.003577848`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>             rsq         adj`\
`#> rsq 0.002984434 0.003197607`\
`#> adj 0.003197607 0.003426008`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>             rsq         adj`\
`#> rsq 0.003904605 0.004183505`\
`#> adj 0.004183505 0.004482327`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>        2.5 %    97.5 %`\
`#> rsq 0.663370 0.8816173`\
`#> adj 0.639325 0.8731614`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>         2.5 %    97.5 %`\
`#> rsq 0.6672409 0.8803239`\
`#> adj 0.6434724 0.8717756`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>         2.5 %    97.5 %`\
`#> rsq 0.6431374 0.8882146`\
`#> adj 0.6176472 0.8802299`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
