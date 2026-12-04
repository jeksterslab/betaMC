# betaMC: Monte Carlo Method Combined with Multiple Imputation

The Monte Carlo Method combined with multiple imputation described in
Pesigan & Cheung (2024) is implemented using the
[`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
function in the context of linear regression. Multiple imputation is
used to deal with missing values in a data set. The vector of parameter
estimates and the corresponding sampling covariance matrix are estimated
for each of the imputed data sets. Results are combined to arrive at the
pooled vector of parameter estimates and the corresponding sampling
covariance matrix. The pooled estimates are then used to generate the
sampling distribution of regression parameters. The output of the
[`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
function can be passed to the
[`BetaMC()`](https://jeksterslab.github.io/betaMC/reference/BetaMC.md),
[`RSqMC()`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md),
[`DeltaRSqMC()`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md),
[`SCorMC()`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md),
[`PCorMC()`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md),
and
[`DiffBetaMC()`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)
functions to generate confidence intervals for various regression effect
sizes.

In this example, we use the data set and the model used in [betaMC:
Example Using the BetaMC
Function](https://jeksterslab.github.io/betaMC/articles/example-beta-mc.md).
We use the
[`mice::ampute()`](https://amices.org/mice/reference/ampute.html)
function to generate a data set with missing values.

\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``betaMC``)`

\
`df`` ``<-`` ``betaMC``::`[`nas1982`](https://jeksterslab.github.io/betaMC/reference/nas1982.md)

\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``seed ``=`` ``42``)`\
`df`` ``<-`` ``mice``::`[`ampute`](https://amices.org/mice/reference/ampute.html)`(``data ``=`` ``df``)``$``amp`\
`df`\
`#>    QUALITY NFACUL NGRADS PCTSUPP PCTGRT NARTIC PCTPUB`\
`#> 1       12     13     19      16      8     14     39`\
`#> 2       23     29     72      67      3     61     66`\
`#> 3       29     38    111      NA     13     68     68`\
`#> 4       36     16     28      52     63     49     75`\
`#> 5       44     40    104      64     53     NA     83`\
`#> 6       21     14     28      59     29     65     79`\
`#> 7       40     44     16      81     35     79     82`\
`#> 8       42     NA     57      65     40    187     82`\
`#> 9       24     16     18      87     19     NA     75`\
`#> 10      30     37     41      43      8     NA     54`\
`#> 11      20     20     45      26     25     49     50`\
`#> 12       8     11     27       7      0      9     27`\
`#> 13      NA     29    112      64     35     65     69`\
`#> 14      14     14     57      10      0     11     43`\
`#> 15      27     38    167      28     NA    196     84`\
`#> 16      46     27    113      62     52    173     85`\
`#> 17      NA     32    122      51     19     79     69`\
`#> 18      42     NA    116      56     32    208     73`\
`#> 19      33     32     54      49     19    120     69`\
`#> 20      31     42     79      41     NA    114     71`\
`#> 21      23     30     76      22     20     87     67`\
`#> 22      18     NA     62      39      6     10     39`\
`#> 23      29     41     98      41     12    101     66`\
`#> 24      21     23     52      33      4     59     78`\
`#> 25      45     NA    222      64     32    274     70`\
`#> 26      25     26     63      39     NA    160     89`\
`#> 27      18     16     24       4     31     39     63`\
`#> 28      NA     38    154      55     34     84     63`\
`#> 29      21     19     40       7      5     60     84`\
`#> 30      24     16     18      25     63     31     63`\
`#> 31      15     13     29      23     15     62     85`\
`#> 32      15     23     41      51      4     24     NA`\
`#> 33      36     32     69      65     16    122     75`\
`#> 34      38     21     38      28     48     92     91`\
`#> 35      32     28     90      70     36    117     61`\
`#> 36      27     22     52      10     27    114     86`\
`#> 37      16     20     80      46     10     19     40`\
`#> 38      26     32     41      13      6     64     56`\
`#> 39      NA     26     81      70     58    155    100`\
`#> 40      26     40     81      42     10     70     68`\
`#> 41      14     19     87      15      5     72     79`\
`#> 42      12     17     26       9      6     15     59`\
`#> 43      29     29     71      74     17     85     76`\
`#> 44      34     27     20       0     29     79     57`\
`#> 45      28     26     70      68     27     84     73`\
`#> 46      NA     36     59      57     67    172     83`

### Multiple Imputation

\
`mi`` ``<-`` ``mice``::`[`mice`](https://amices.org/mice/reference/mice.html)`(`\
`  data ``=`` ``df``,`\
`  m ``=`` ``100``,`\
`  seed ``=`` ``42``,`\
`  print ``=`` ``FALSE`\
`)`

### Regression

Fit the regression model using the
[`lm()`](https://rdrr.io/r/stats/lm.html) function. Note that this does
not deal with missing values. The fitted model (`object`) is updated
with each imputed data within the
[`MCMI()`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)
function.

\
`object`` ``<-`` ``stats``::`[`lm`](https://rdrr.io/r/stats/lm.html)`(``formula ``=`` ``QUALITY`` ``~`` ``NARTIC`` ``+`` ``PCTGRT`` ``+`` ``PCTSUPP``, data ``=`` ``df``)`

### Monte Carlo Sampling Distribution of Parameters

\
`hc3`` ``<-`` `[`MCMI`](https://jeksterslab.github.io/betaMC/reference/MCMI.md)`(``object ``=`` ``object``, mi ``=`` ``mi``, type ``=`` ``"hc3"``)`

### Standardized Regression Slopes

\
[`BetaMC`](https://jeksterslab.github.io/betaMC/reference/BetaMC.md)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> BetaMC(object = hc3)`\
`#> `\
`#> Standardized regression slopes`\
`#> type = "hc3"`\
`#>            est     se     R   0.05%    0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.5178 0.0799 20000  0.2362  0.2976 0.3457 0.6584 0.7028 0.7516`\
`#> PCTGRT  0.4003 0.0868 20000  0.1019  0.1657 0.2242 0.5639 0.6131 0.6757`\
`#> PCTSUPP 0.2343 0.0906 20000 -0.0866 -0.0137 0.0488 0.4031 0.4550 0.5317`

### Multiple Correlation Coefficients

\
[`RSqMC`](https://jeksterslab.github.io/betaMC/reference/RSqMC.md)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> RSqMC(object = hc3)`\
`#> `\
`#> R-squared and adjusted R-squared`\
`#> type = "hc3"`\
`#>        est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> rsq 0.8130 0.0642 20000 0.4802 0.5844 0.6491 0.9014 0.9280 0.9548`\
`#> adj 0.7997 0.0706 20000 0.4283 0.5428 0.6140 0.8915 0.9209 0.9503`

### Improvement in R-squared

\
[`DeltaRSqMC`](https://jeksterslab.github.io/betaMC/reference/DeltaRSqMC.md)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> DeltaRSqMC(object = hc3)`\
`#> `\
`#> Improvement in R-squared`\
`#> type = "hc3"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.2053 0.0722 20000 0.0031 0.0225 0.0603 0.3451 0.4046 0.4801`\
`#> PCTGRT  0.1257 0.0614 20000 0.0011 0.0104 0.0265 0.2648 0.3244 0.4068`\
`#> PCTSUPP 0.0442 0.0352 20000 0.0000 0.0001 0.0020 0.1330 0.1781 0.2595`

### Semipartial Correlation Coefficients

\
[`SCorMC`](https://jeksterslab.github.io/betaMC/reference/SCorMC.md)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> SCorMC(object = hc3)`\
`#> `\
`#> Semipartial correlations`\
`#> type = "hc3"`\
`#>            est     se     R   0.05%    0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.4531 0.0867 20000  0.0554  0.1501 0.2456 0.5875 0.6361 0.6929`\
`#> PCTGRT  0.3545 0.0894 20000  0.0324  0.1022 0.1629 0.5146 0.5695 0.6378`\
`#> PCTSUPP 0.2103 0.0822 20000 -0.0819 -0.0123 0.0427 0.3647 0.4220 0.5094`

### Squared Partial Correlation Coefficients

\
[`PCorMC`](https://jeksterslab.github.io/betaMC/reference/PCorMC.md)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> PCorMC(object = hc3)`\
`#> `\
`#> Squared partial correlations`\
`#> type = "hc3"`\
`#>            est     se     R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC  0.5242 0.1211 20000 0.0115 0.0958 0.2167 0.6941 0.7556 0.8343`\
`#> PCTGRT  0.4035 0.1268 20000 0.0046 0.0504 0.1161 0.6061 0.6789 0.7641`\
`#> PCTSUPP 0.1927 0.1156 20000 0.0000 0.0005 0.0090 0.4423 0.5341 0.6439`

### Differences of Standardized Regression Slopes

\
[`DiffBetaMC`](https://jeksterslab.github.io/betaMC/reference/DiffBetaMC.md)`(``object ``=`` ``hc3``)`\
`#> Call:`\
`#> DiffBetaMC(object = hc3)`\
`#> `\
`#> Differences of standardized regression slopes`\
`#> type = "hc3"`\
`#>                   est     se     R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%`\
`#> NARTIC-PCTGRT  0.1176 0.1458 20000 -0.3722 -0.2654 -0.1741 0.3939 0.4810 0.5976`\
`#> NARTIC-PCTSUPP 0.2835 0.1386 20000 -0.1702 -0.0804  0.0008 0.5474 0.6344 0.7376`\
`#> PCTGRT-PCTSUPP 0.1660 0.1433 20000 -0.3108 -0.2050 -0.1159 0.4460 0.5364 0.6216`

## References

Dudgeon, P. (2017). Some improvements in confidence intervals for
standardized regression coefficients. *Psychometrika*, *82*(4), 928–951.
<https://doi.org/10.1007/s11336-017-9563-z>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
