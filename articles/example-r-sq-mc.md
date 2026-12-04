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
`#> rsq 0.8045 0.0564 20000 0.5054 0.6024 0.6598 0.8810 0.9025 0.9283`\
`#> adj 0.7906 0.0604 20000 0.4700 0.5740 0.6356 0.8726 0.8955 0.9232`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``adf``)`\
`#> Call:`\
`#> RSqMC(object = adf)`\
`#> `\
`#> R-squared and adjusted R-squared`\
`#> type = "adf"`\
`#>        est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> rsq 0.8045 0.0548 20000 0.5408 0.6122 0.6661 0.8798 0.9027 0.9231`\
`#> adj 0.7906 0.0587 20000 0.5080 0.5845 0.6423 0.8712 0.8958 0.9177`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> RSqMC(object = hc3)`\
`#> `\
`#> R-squared and adjusted R-squared`\
`#> type = "hc3"`\
`#>        est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> rsq 0.8045 0.0615 20000 0.4709 0.5846 0.6487 0.8874 0.9108 0.9376`\
`#> adj 0.7906 0.0659 20000 0.4331 0.5550 0.6236 0.8794 0.9045 0.9331`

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
`#> rsq 0.003177374 0.003404329`\
`#> adj 0.003404329 0.003647495`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``adf``)`\
`#>             rsq         adj`\
`#> rsq 0.002999405 0.003213649`\
`#> adj 0.003213649 0.003443195`\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``hc3``)`\
`#>             rsq         adj`\
`#> rsq 0.003782554 0.004052736`\
`#> adj 0.004052736 0.004342218`

### confint

Return confidence intervals.

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``mvn``, level ``=`` ``0.95``)`\
`#>         2.5 %    97.5 %`\
`#> rsq 0.6598480 0.8810469`\
`#> adj 0.6355515 0.8725503`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``adf``, level ``=`` ``0.95``)`\
`#>         2.5 %    97.5 %`\
`#> rsq 0.6661226 0.8798135`\
`#> adj 0.6422742 0.8712288`\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``hc3``, level ``=`` ``0.95``)`\
`#>         2.5 %    97.5 %`\
`#> rsq 0.6486841 0.8874298`\
`#> adj 0.6235901 0.8793891`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
